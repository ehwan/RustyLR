import RustyLR.MergeGraph
import RustyLR.ActionSpec

/-! Check a pure, ordered binary fold at each marked source node. Reject
    individual alternatives before joining and evaluate enclosing actions
    only on completed merged operands. -/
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

abbrev Operators := Array (Option Expr)

def compileOperators (a : Generator.Emission) (merges : List Rule) : Except String Operators := do
  let mut ops := Array.replicate a.original.ir.nts.size none
  for op in merges do
    unless markedIn a op.id do throw "operator on a non-merge symbol"
    if ops[op.id]?.join.isSome then throw "duplicate merge operator"
    unless op.expr.valid 2 && !mayReject op.expr do throw "invalid binary merge expression"
    ops := ops.set! op.id (some op.expr)
  for n in [:ops.size] do
    if markedIn a n && ops[n]?.join.isNone then throw "missing merge operator"
  if merges.isEmpty then throw "expected a grammar with a merge declaration"
  return ops

def prepare (s : Session) (i : Input) (policy : Policy) : Except String Plan := do
  let p ← ActionSpec.compile s i policy.actions
  let ops ← compileOperators s.emission policy.merges
  return ⟨p, ops⟩

def join (p : Plan) (lhs : Option Nat) (a b : Frame) : Except String Frame := do
  let some nt := lhs | throw "cannot merge terminals"
  let some expr := p.operators[nt]?.join | throw "undeclared merge"
  match eval ⟨#[a, b], a.span, p.actions.eof⟩ expr with
  | .ok v => return {a with value := v}
  | .error .rejected => throw "a merge operator cannot reject"
  | .error (.invalid why) => throw why

/-- Include the initial accumulator. A singleton does not call join. -/
def accumulate (p : Plan) (lhs : Option Nat) (a : Frame) : List Frame → Except String (List Frame)
  | [] => .ok [a]
  | b :: rest => do
    let next ← join p lhs a b
    return a :: (← accumulate p lhs next rest)

def fold (p : Plan) (lhs : Option Nat) : List Frame → Except String (List Frame)
  | [] => .ok []
  | a :: rest => accumulate p lhs a rest

inductive Fold (p : Plan) (lhs : Option Nat) : List Frame → List Frame → Prop
  | empty : Fold p lhs [] []
  | one (a : Frame) : Fold p lhs [a] [a]
  | more {a b c : Frame} {xs ys : List Frame} :
    join p lhs a b = .ok c → Fold p lhs (c :: xs) ys → Fold p lhs (a :: b :: xs) (a :: ys)

theorem Fold.length {p : Plan} {lhs : Option Nat} {xs ys : List Frame} (ok : Fold p lhs xs ys) :
    xs.length = ys.length := by
  induction ok
  all_goals simp_all

theorem join_sound {p : Plan} {lhs : Option Nat} {a b c : Frame} (ok : join p lhs a b = .ok c) :
    ∃ n e, lhs = some n ∧ p.operators[n]?.join = some e ∧
      eval ⟨#[a, b], a.span, p.actions.eof⟩ e = .ok c.value ∧
      c.span = a.span ∧ c.occupied = a.occupied := by
  cases lhs with
  | none =>
    contradiction
  | some n =>
    cases right : p.operators[n]?.join with
    | none =>
      simp [join, right] at ok
    | some expr =>
      simp only [join, right, pure, Except.pure] at ok
      split at ok
      all_goals try contradiction
      cases ok
      exact ⟨n, expr, rfl, right, by assumption, rfl, rfl⟩

theorem accumulate_sound {p : Plan} {lhs : Option Nat} {a : Frame} {xs ys : List Frame}
    (ok : accumulate p lhs a xs = .ok ys) :
    Fold p lhs (a :: xs) ys := by
  induction xs generalizing a ys with
  | nil =>
    cases ok
    exact .one a
  | cons b rest ih =>
    simp only [accumulate, bind, Except.bind, pure, Except.pure] at ok
    split at ok
    · contradiction
    rename_i v first
    split at ok
    · contradiction
    cases ok
    exact .more first (ih (by assumption))

theorem fold_sound {p : Plan} {lhs : Option Nat} {xs ys : List Frame}
    (ok : fold p lhs xs = .ok ys) :
    Fold p lhs xs ys := by
  cases xs with
  | nil =>
    cases ok
    exact .empty
  | cons a rest =>
    exact accumulate_sound ok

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

/-- The logical schedule uses ordinary list membership. The running
    verifier keeps an incremental index with exactly the same answers. -/
structure View where
  get : Nat → Option Row
  live : Nat → Nat → Bool

def view (rows : List Row) : View :=
  ⟨prior rows, fun id path => (prior rows id).any (·.group.live.contains path)⟩

abbrev Cache := Std.HashMap Nat (Row × Std.HashSet Nat)

def extend (c : Cache) (r : Row) : Cache :=
  c.insert r.id (r, .ofList r.group.live)

def indexed (c : Cache) : View :=
  ⟨fun id => c[id]?.map Prod.fst, fun id path => c[id]?.any (·.2.contains path)⟩

def cache (rows : List Row) : Cache := rows.foldr (fun r c => extend c r) {}

theorem cache_eq (rows : List Row) : indexed (cache rows) = view rows := by
  induction rows with
  | nil =>
    simp only [cache, List.foldr_nil, indexed, view, prior]
    congr 1
    all_goals funext i
    all_goals simp [prior]
  | cons r rs ih =>
    have get := congrArg View.get ih
    have live := congrArg View.live ih
    simp only [indexed, view] at get live
    change indexed (extend (cache rs) r) = _
    simp only [indexed, view]
    congr 1
    · funext i
      have same := congrFun get i
      by_cases eq : r.id = i
      · simp [extend, prior, eq]
      · simpa [extend, prior, Std.HashMap.getElem?_insert, eq] using same
    · funext i p
      have same := congrFun (congrFun live i) p
      by_cases eq : r.id = i
      · simp [extend, prior, eq]
      · simpa [extend, prior, Std.HashMap.getElem?_insert, eq] using same

def deps (n : Node) :=
  n.key.base ++ n.samples.flatMap (·.shape.children)

def ready (rows : View) (n : Node) := (deps n).all fun d => (rows.get d).isSome

def value (rows : View) (id : Nat) : Except String Frame := do
  let some x := (rows.get id).bind (·.accumulators.getLast?) | throw "missing live dependency"
  return x

def attempt (p : Plan) (rows : View) (n : Node) (a : Sample) :
    Except String (Option Frame) := do
  -- A rejection in an earlier sibling also kills the continuation.
  for id in n.key.base ++ a.shape.children do
    let some _ := rows.get id | throw "unresolved dependency"
    if !rows.live id a.path then return none
  let tokens := p.actions.initial.remaining
  match a.shape.rule with
  | none =>
    let some x := tokens[n.key.left]? | throw "shift beyond input"
    return some x
  | some rule =>
    let children ← a.shape.children.mapM (value rows)
    let previous := if n.key.right == 0 then 0 else
      (tokens[n.key.right - 1]?.map (·.span.stop)).getD 0
    match reduce p.actions ⟨children.reverse, [], previous⟩ rule with
    | .error .rejected => return none
    | .error (.invalid why) => throw why
    | .ok state =>
      let [x] := state.stack | throw "invalid production arity"
      return some x

/-- Participants are the first live occurrences of each distinct shape,
    in input path order. Failed candidates do not suppress a later one. -/
inductive Selection (p : Plan) (rows : View) (n : Node) :
    List Shape → List Sample → List Nat → List (Nat × Frame) → Prop where
  | done {seen : List Shape} : Selection p rows n seen [] [] []
  | dead {seen : List Shape} {a : Sample} {xs : List Sample} {ids : List Nat}
      {ps : List (Nat × Frame)} :
    attempt p rows n a = .ok none → Selection p rows n seen xs ids ps →
    Selection p rows n seen (a :: xs) ids ps
  | repeated {seen : List Shape} {a : Sample} {x : Frame} {xs : List Sample} {ids : List Nat}
      {ps : List (Nat × Frame)} :
    attempt p rows n a = .ok (some x) → a.shape ∈ seen →
    Selection p rows n seen xs ids ps →
    Selection p rows n seen (a :: xs) (a.path :: ids) ps
  | first {seen : List Shape} {a : Sample} {x : Frame} {xs : List Sample} {ids : List Nat}
      {ps : List (Nat × Frame)} :
    attempt p rows n a = .ok (some x) → a.shape ∉ seen →
    Selection p rows n (a.shape :: seen) xs ids ps →
    Selection p rows n seen (a :: xs) (a.path :: ids) ((a.path, x) :: ps)

private def selectSamples (p : Plan) (rows : View) (n : Node) :
    List Sample → Std.HashSet Shape → List Nat → List (Nat × Frame) → Except String Group
  | [], _, live, kept => .ok ⟨live.reverse, kept.reverse⟩
  | a :: xs, seen, live, kept =>
    match attempt p rows n a with
    | .error e => .error e
    | .ok none => selectSamples p rows n xs seen live kept
    | .ok (some x) =>
      if seen.contains a.shape then selectSamples p rows n xs seen (a.path :: live) kept
      else selectSamples p rows n xs (seen.insert a.shape) (a.path :: live) ((a.path, x) :: kept)

def candidates (p : Plan) (rows : View) (n : Node) : Except String Group :=
  selectSamples p rows n n.samples {} [] []

private theorem select_sound {p : Plan} {rows : View} {n : Node} {xs : List Sample}
    {seen : Std.HashSet Shape} {tags : List Shape} {live : List Nat}
    {kept : List (Nat × Frame)} {out : Group}
    (same : ∀ a, a ∈ seen ↔ a ∈ (tags : List Shape))
    (ok : selectSamples p rows n xs seen live kept = .ok out) :
    ∃ ids ps, Selection p rows n tags xs ids ps ∧ out.live = live.reverse ++ ids ∧
      out.participants = kept.reverse ++ ps := by
  induction xs generalizing seen tags live kept with
  | nil =>
    cases ok
    exact ⟨[], [], .done, by simp, by simp⟩
  | cons a xs ih =>
    rw [selectSamples] at ok
    split at ok
    all_goals try contradiction
    · rename_i failed
      obtain ⟨ids, ps, rest, eq⟩ := ih same ok
      exact ⟨ids, ps, .dead failed rest, eq⟩
    · rename_i x hit
      split at ok
      · rename_i duplicate
        obtain ⟨ids, ps, rest, l, k⟩ := ih same ok
        exact ⟨(a.path :: ids), ps, .repeated hit ((same a.shape).mp (by simpa using duplicate)) rest,
          by simpa using l, k⟩
      · rename_i unique
        have step : ∀ b, b ∈ seen.insert a.shape ↔ b ∈ a.shape :: tags := by
          intro b
          simp [same]
          rw [eq_comm (a := a.shape) (b := b)]
        obtain ⟨ids, ps, rest, l, k⟩ := ih step ok
        exact ⟨(a.path :: ids), _, .first hit (fun bad => unique (by simpa using (same a.shape).mpr bad)) rest,
          by simpa using l, by simpa using k⟩

theorem candidates_sound {p : Plan} {rows : View} {n : Node} {out : Group}
    (ok : candidates p rows n = .ok out) :
    Selection p rows n [] n.samples out.live out.participants := by
  obtain ⟨ids, ps, order, l, k⟩ := select_sound (tags := []) (fun _ => by simp) ok
  simpa [l, k] using order

def decideRow (p : Plan) (rows : View) (id : Nat) (n : Node) : Except String Row := do
  let g ← candidates p rows n
  let vs ← fold p n.key.lhs (g.participants.map Prod.snd)
  return ⟨id, g, vs⟩

private def solveFrom (p : Plan) (g : Graph) : Nat → List Row → Cache → Except String (List Row)
  | 0, rows, _ => .ok rows
  | fuel + 1, rows, c => do
    let v := indexed c
    let some (n, id) := g.nodes.toList.zipIdx.find? (fun (n, id) =>
      (v.get id).isNone && ready v n) | throw "cyclic merge dependencies"
    let r ← decideRow p v id n
    solveFrom p g fuel (r :: rows) (extend c r)

def solve (p : Plan) (g : Graph) (k : Nat) (rows : List Row) : Except String (List Row) :=
  solveFrom p g k rows (cache rows)

/-- Each contributor is selected after resolving the entire prefix and
    every child. No evaluation of a parent can observe a partial merge. -/
inductive Schedule (p : Plan) (g : Graph) : Nat → List Row → List Row → Prop
  | done {rows : List Row} : Schedule p g 0 rows rows
  | next {rows : List Row} {id : Nat} {n : Node} {group : Group} {vs : List Frame} {k : Nat}
      {out : List Row} :
    (n, id) ∈ g.nodes.toList.zipIdx → prior rows id = none → ready (view rows) n = true →
    Selection p (view rows) n [] n.samples group.live group.participants →
    Fold p n.key.lhs (group.participants.map Prod.snd) vs →
    Schedule p g k (⟨id, group, vs⟩ :: rows) out → Schedule p g (k + 1) rows out

theorem solve_sound {p : Plan} {g : Graph} {k : Nat} {rows out : List Row}
    (ok : solve p g k rows = .ok out) :
    Schedule p g k rows out := by
  induction k generalizing rows with
  | zero =>
    cases ok
    exact .done
  | succ k ih =>
    simp only [solve, solveFrom, cache_eq, bind, Except.bind, decideRow, pure, Except.pure] at ok
    split at ok
    all_goals try contradiction
    rename_i n id chosen
    have mem := List.mem_of_find?_eq_some chosen
    have pair := List.find?_some chosen
    simp only [Bool.and_eq_true, Option.isNone_iff_eq_none] at pair
    split at ok
    · contradiction
    rename_i row rowEq
    split at rowEq
    · contradiction
    rename_i group parts
    split at rowEq
    · contradiction
    rename_i vs combined
    cases rowEq
    exact .next mem pair.1 pair.2 (candidates_sound parts) (fold_sound combined) (ih ok)

structure Answer where
  node : Nat
  leader : Nat
  result : Frame
  deriving FromJson, ToJson, DecidableEq, Repr

def answers (g : Graph) (rows : List Row) : Except String (List Answer) := do
  let rows := indexed (cache rows)
  let mut out := []
  for (root, index) in g.roots.zipIdx do
    let some row := rows.get root | throw "unknown root"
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
  return ⟨1, i.start, xs.map (·.path), g, rows.reverse, results⟩

structure Certified (s : Session) (i : Input) (policy : Policy) (fuel : Nat) (v : Report) : Prop where
  version : v.version = 1
  start : v.start = i.start
  derivations : ∃ xs, Correspondence.Complete s i fuel xs ∧ v.paths = xs.map (·.path) ∧
    pack s i xs = .ok v.graph ∧ Aligned s i xs v.graph
  evaluation : ∃ p, prepare s i policy = .ok p ∧
    Schedule p v.graph v.graph.nodes.size [] v.rows.reverse ∧
    answers v.graph v.rows.reverse = .ok v.results

theorem output_sound {records : Generator.Records} {s : Session} {i : Input} {policy : Policy}
    {fuel : Nat} {v : Report} (loaded : load records i = .ok s)
    (ok : output s i policy fuel = .ok v) : Certified s i policy fuel v := by
  unfold output at ok
  simp only [bind, Except.bind, pure, Except.pure] at ok
  split at ok
  · contradiction
  rename_i p plan
  split at ok
  · contradiction
  rename_i xs search
  split at ok
  · contradiction
  rename_i g built
  split at ok
  case isFalse =>
    contradiction
  rename_i aligned
  split at ok
  · contradiction
  rename_i rows scheduled
  split at ok
  · contradiction
  rename_i results answer
  cases ok
  refine ⟨rfl, rfl, ⟨xs, Correspondence.all_sound loaded search, rfl, built, aligns_sound ?_⟩, ⟨p, plan, ?_⟩⟩
  · simpa using aligned
  · simpa using And.intro (solve_sound scheduled) answer

def check (s : Session) (i : Input) (policy : Policy) (fuel : Nat) (v : Report) :
    Except String Unit :=
  match output s i policy fuel with
  | .error why => .error why
  | .ok found => if found = v then .ok () else .error "different graph, participants or values"

theorem check_sound {s : Session} {i : Input} {policy : Policy} {fuel : Nat} {v : Report}
    (ok : check s i policy fuel v = .ok ()) :
    output s i policy fuel = .ok v := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  subst v
  assumption

end RustyLR.Merging
