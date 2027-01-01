import RustyLR.MergeGraph
import RustyLR.ActionSpec

/-! Check a pure, ordered binary fold at each marked source node. Reject
    individual alternatives before joining and evaluate enclosing actions
    once on merged operands. -/
namespace RustyLR.Merging
open Lean Path ActionSpec

structure Policy where
  actions : Spec
  merges : List Rule
  deriving FromJson, ToJson

structure Plan where
  actions : Program
  operators : Array (Option Expr)

def mayReject : Expr → Bool
  | .reject => true
  | .node _ a b | .add a b | .sub a b | .mul a b => mayReject a || mayReject b
  | .ifEq a b y n => mayReject a || mayReject b || mayReject y || mayReject n
  | _ => false

def prepare (s : Session) (i : Input) (policy : Policy) : Except String Plan := do
  let p ← ActionSpec.compile s i policy.actions
  let mut ops := Array.replicate s.emission.original.ir.nts.size none
  for op in policy.merges do
    unless marked s op.id do throw "operator on a non-merge symbol"
    if ops[op.id]?.join.isSome then throw "duplicate merge operator"
    unless op.expr.valid 2 && !mayReject op.expr do throw "invalid binary merge expression"
    ops := ops.set! op.id (some op.expr)
  for n in [:ops.size] do
    if marked s n && ops[n]?.join.isNone then throw "missing merge operator"
  if policy.merges.isEmpty then throw "expected a grammar with a merge declaration"
  return ⟨p,ops⟩

def join (p : Plan) (lhs : Option Nat) (a b : Frame) : Except String Frame := do
  let some nt := lhs | throw "cannot merge terminals"
  let some expr := p.operators[nt]?.join | throw "undeclared merge"
  match eval ⟨#[a,b],a.span,p.actions.eof⟩ expr with
  | .ok v => return {a with value := v}
  | .error .rejected => throw "a merge operator cannot reject"
  | .error (.invalid why) => throw why

/-- Include the initial accumulator. A singleton does not call join. -/
def accumulate (p : Plan) (lhs : Option Nat) (a : Frame) : List Frame → Except String (List Frame)
  | [] => .ok [a]
  | b::rest => do
    let next ← join p lhs a b
    return a :: (← accumulate p lhs next rest)

def fold (p : Plan) (lhs : Option Nat) : List Frame → Except String (List Frame)
  | [] => .ok []
  | a::rest => accumulate p lhs a rest

inductive Fold (p : Plan) (lhs : Option Nat) : List Frame → List Frame → Prop
  | empty : Fold p lhs [] []
  | one (a) : Fold p lhs [a] [a]
  | more {a b c xs ys} :
    join p lhs a b = .ok c → Fold p lhs (c::xs) ys → Fold p lhs (a::b::xs) (a::ys)

theorem Fold.length {p lhs xs ys} (ok : Fold p lhs xs ys) : xs.length = ys.length := by
  induction ok <;> simp_all

theorem join_sound {p lhs a b c} (ok : join p lhs a b = .ok c) :
    ∃ n e, lhs = some n ∧ p.operators[n]?.join = some e ∧
      eval ⟨#[a,b],a.span,p.actions.eof⟩ e = .ok c.value ∧
      c.span = a.span ∧ c.occupied = a.occupied := by
  cases lhs with
  | none => contradiction
  | some n =>
    cases right : p.operators[n]?.join with
    | none => simp [join,right] at ok
    | some expr =>
      simp only [join,right,pure,Except.pure] at ok
      split at ok <;> try contradiction
      cases ok
      exact ⟨n,expr,rfl,right,by assumption,rfl,rfl⟩

theorem accumulate_sound {p lhs a xs ys} (ok : accumulate p lhs a xs = .ok ys) :
    Fold p lhs (a::xs) ys := by
  induction xs generalizing a ys with
  | nil => cases ok; exact .one _
  | cons b rest ih =>
    simp only [accumulate,bind,Except.bind,pure,Except.pure] at ok
    split at ok <;> try contradiction
    rename_i v first
    split at ok <;> try contradiction
    cases ok
    exact .more first (ih (by assumption))

theorem fold_sound {p lhs xs ys} (ok : fold p lhs xs = .ok ys) :
    Fold p lhs xs ys := by
  cases xs with
  | nil => cases ok; exact .empty
  | cons a rest => exact accumulate_sound ok

structure Group where
  /-- Every path for which this part of the derivation succeeded. -/
  live : List Nat
  /-- One entry per successful production shape, at its first live occurrence. -/
  participants : List (Nat × Frame)
  deriving FromJson, ToJson, DecidableEq, Repr

structure Row where
  id : Nat
  group : Group
  accumulators : List Frame
  deriving FromJson, ToJson, DecidableEq, Repr

def prior (rows : List Row) (id : Nat) := rows.find? (·.id == id)

def deps (n : Node) :=
  n.key.base ++ n.samples.flatMap (·.shape.children)

def ready (rows : List Row) (n : Node) := (deps n).all fun d => (prior rows d).isSome

def value (rows : List Row) (id : Nat) : Except String Frame := do
  let some x := (prior rows id).bind (·.accumulators.getLast?) | throw "missing live dependency"
  return x

def attempt (p : Plan) (rows : List Row) (n : Node) (a : Sample) :
    Except String (Option Frame) := do
  -- A rejection in an earlier sibling also kills the continuation.
  for id in n.key.base ++ a.shape.children do
    let some row := prior rows id | throw "unresolved dependency"
    if !row.group.live.contains a.path then return none
  let tokens := p.actions.initial.remaining
  match a.shape.rule with
  | none =>
    let some x := tokens[n.key.left]? | throw "shift beyond input"
    return some x
  | some rule =>
    let children ← a.shape.children.mapM (value rows)
    let previous := if n.key.right == 0 then 0 else
      (tokens[n.key.right-1]?.map (·.span.stop)).getD 0
    match reduce p.actions ⟨children.reverse,[],previous⟩ rule with
    | .error .rejected => return none
    | .error (.invalid why) => throw why
    | .ok state =>
      let [x] := state.stack | throw "invalid production arity"
      return some x

def candidates (p : Plan) (rows : List Row) (n : Node) : Except String Group := do
  let mut seen := []
  let mut accepted := []
  let mut participants := []
  for a in n.samples do
    if let some x ← attempt p rows n a then
      accepted := a.path :: accepted
      unless seen.contains a.shape do
        seen := a.shape :: seen
        participants := (a.path,x) :: participants
  return ⟨accepted.reverse,participants.reverse⟩

def decideRow (p : Plan) (rows : List Row) (id : Nat) (n : Node) : Except String Row := do
  let g ← candidates p rows n
  let vs ← fold p n.key.lhs (g.participants.map Prod.snd)
  return ⟨id,g,vs⟩

def solve (p : Plan) (g : Graph) : Nat → List Row → Except String (List Row)
  | 0, rows => .ok rows
  | fuel+1, rows => do
    let some (n,id) := g.nodes.toList.zipIdx.find? (fun (n,id) =>
      (prior rows id).isNone && ready rows n) | throw "cyclic merge dependencies"
    let r ← decideRow p rows id n
    solve p g fuel (r::rows)

/-- Each contributor is selected after resolving the entire prefix and
    every child. No evaluation of a parent can observe a partial merge. -/
inductive Schedule (p : Plan) (g : Graph) : Nat → List Row → List Row → Prop
  | done {rows} : Schedule p g 0 rows rows
  | next {rows id n group vs k out} :
    (n,id) ∈ g.nodes.toList.zipIdx → prior rows id = none → ready rows n = true →
    candidates p rows n = .ok group →
    Fold p n.key.lhs (group.participants.map Prod.snd) vs →
    Schedule p g k (⟨id,group,vs⟩::rows) out → Schedule p g (k+1) rows out

theorem solve_sound {p g k rows out} (ok : solve p g k rows = .ok out) :
    Schedule p g k rows out := by
  induction k generalizing rows with
  | zero => cases ok; exact .done
  | succ k ih =>
    simp only [solve,bind,Except.bind,decideRow,pure,Except.pure] at ok
    split at ok <;> try contradiction
    rename_i n id chosen
    have mem := List.mem_of_find?_eq_some chosen
    have pair := List.find?_some chosen
    simp only [Bool.and_eq_true,Option.isNone_iff_eq_none] at pair
    split at ok <;> try contradiction
    rename_i row rowEq
    split at rowEq <;> try contradiction
    rename_i group parts
    split at rowEq <;> try contradiction
    rename_i vs combined
    cases rowEq
    exact .next mem pair.1 pair.2 parts (fold_sound combined) (ih ok)

structure Answer where
  node : Nat
  leader : Nat
  result : Frame
  deriving FromJson, ToJson, DecidableEq, Repr

def answers (g : Graph) (rows : List Row) : Except String (List Answer) := do
  let mut out := []
  for (root,index) in g.roots.zipIdx do
    let some row := prior rows root | throw "unknown root"
    if row.group.live.head? == some index then
      out := Answer.mk root index (← value rows root) :: out
  return out.reverse

structure Report where
  version : Nat
  start : Nat
  paths : List Witness
  graph : Graph
  rows : List Row
  results : List Answer
  deriving FromJson, ToJson, DecidableEq

def output (s : Session) (i : Input) (policy : Policy) (fuel : Nat) : Except String Report := do
  let p ← prepare s i policy
  let xs ← Correspondence.all s i fuel
  let g ← pack s i xs
  unless aligns s i xs g do throw "graph does not reproduce all syntax paths"
  let rows ← solve p g g.nodes.size []
  let results ← answers g rows
  return ⟨1,i.start,xs.map (·.path),g,rows.reverse,results⟩

structure Certified (s : Session) (i : Input) (policy : Policy) (fuel : Nat) (v : Report) : Prop where
  derivations : ∃ xs, Correspondence.Complete s i fuel xs ∧ v.paths = xs.map (·.path) ∧
    pack s i xs = .ok v.graph ∧ xs.length = v.graph.roots.length ∧
    ∀ item ∈ xs.zipIdx, ∃ r, v.graph.roots[item.2]? = some r ∧
      Walk s v.graph item.2 ⟨[],0⟩ (item.1.tree.postorder.map ParseTree.decodeMove) ⟨[r],i.tokens.length⟩
  evaluation : ∃ p, prepare s i policy = .ok p ∧
    Schedule p v.graph v.graph.nodes.size [] v.rows.reverse ∧
    answers v.graph v.rows.reverse = .ok v.results

theorem output_sound {records s i policy fuel v} (loaded : load records i = .ok s)
    (ok : output s i policy fuel = .ok v) : Certified s i policy fuel v := by
  unfold output at ok
  simp only [bind,Except.bind,pure,Except.pure] at ok
  split at ok <;> try contradiction
  rename_i p plan
  split at ok <;> try contradiction
  rename_i xs search
  split at ok <;> try contradiction
  rename_i g built
  split at ok <;> try contradiction
  rename_i aligned
  split at ok <;> try contradiction
  rename_i rows scheduled
  split at ok <;> try contradiction
  rename_i results answer
  cases ok
  refine ⟨⟨xs,Correspondence.all_sound loaded search,rfl,built,aligns_sound ?_⟩,⟨p,plan,?_⟩⟩
  · simpa using aligned
  · simpa using And.intro (solve_sound scheduled) answer

def check (s : Session) (i : Input) (policy : Policy) (fuel : Nat) (v : Report) :
    Except String Unit :=
  match output s i policy fuel with
  | .error why => .error why
  | .ok found => if found = v then .ok () else .error "different graph, participants or values"

theorem check_sound {s i policy fuel v} (ok : check s i policy fuel v = .ok ()) :
    output s i policy fuel = .ok v := by
  unfold check at ok
  split at ok <;> try contradiction
  split at ok <;> try contradiction
  subst v
  assumption

end RustyLR.Merging
