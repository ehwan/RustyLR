import RustyLR.RecoverySnapshot
import RustyLR.ActionSpec

/-! Recovery witnesses use the whole frontier, with complete lookahead
    probes on the decoded machine. This is a syntax-only profile. -/
namespace RustyLR.RecoveryPaths
open Lean Recovery

abbrev Span := ActionSpec.Span

structure Locations where
  spans : List Span
  eof : Nat
  deriving FromJson, ToJson

structure Extent where
  span : Span
  occupied : Bool
  deriving FromJson, ToJson, DecidableEq, Repr

def empty (pos : Nat) : Extent := ⟨⟨pos,pos⟩,false⟩

def join (x y : Extent) : Extent :=
  if !x.occupied then y
  else if !y.occupied then x
  else ⟨⟨x.span.start,y.span.stop⟩,true⟩

def cover (topFirst : List Extent) (atPos : Nat) :=
  topFirst.foldl (fun acc x => join x acc) (empty atPos)

structure Token where
  sym : Encoding.Symbol
  extent : Extent

def tokens (s : Path.Session) (i : Path.Input) (loc : Locations) : Except String (List Token) := do
  unless i.tokens.length == loc.spans.length do throw "expected one span per token"
  let mut pos := 0
  for span in loc.spans do
    unless pos ≤ span.start && span.start ≤ span.stop do throw "invalid recovery token location"
    pos := span.stop
  unless pos ≤ loc.eof do throw "invalid recovery EOF location"
  let classes := i.letters.map (Classifier.Input.classOf s.emission.classifier)
  let word := classes.zipWith (fun k x => Token.mk (0,k) ⟨x,true⟩) loc.spans
  return ⟨(3,i.start),empty 0⟩ :: word ++ [⟨eof,empty loc.eof⟩]

structure Repair where
  popped : Nat
  choice : Nat
  reductions : List Nat
  location : Extent
  deriving FromJson, ToJson, DecidableEq, Repr

structure Event where
  repair : Option Repair
  choice : Option Nat
  reductions : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

structure Branch where
  stack : Stack
  spans : List Extent
  history : List Event
  move : Recovery.Move

def Branch.outcome (x : Branch) : Outcome := (x.move,x.stack)
def initial : Branch := ⟨[Storage.pack (0,0)],[empty 0],[],.normal⟩

structure Env where
  t : DFS.Machine
  count : Nat
  depth : Nat

def Env.probe (e : Env) := Table.probe e.t e.count e.depth
def Env.execute (e : Env) := Table.execute e.t e.count (fun _ _ => true)

/-- Build the entire successful reduction prefix before a shift. A folded
    append spans the old list, all separators and the new token. -/
def push (e : Env) (sym : Encoding.Symbol) (loc : Extent) (route : Route)
    (spans : List Extent) : Option (Stack × List Extent) := do
  let after ← e.execute sym route
  let mut places := spans
  for id in route.1 do
    let (_,n) ← e.t.rule id
    let (kids,rest) := places.splitAt n
    guard (kids.length == n && !rest.isEmpty)
    let prev := ((places.head?).getD (empty 0)).span.stop
    places := cover kids prev :: rest
  guard (places.length == route.2.length)
  let q ← route.2.head?
  let cell := e.t.lookup (Storage.unpack q) (Table.terminal e.count sym)
  let edge ← cell.edge
  let shifted := match edge.append with
    | none => loc :: places
    | some n =>
      let (old,rest) := places.splitAt (n+1)
      join (cover old loc.span.start) loc :: rest
  guard (shifted.length == after.length)
  return (after,shifted)

def normal (e : Env) (token : Token) (b : Branch) : Option (List Branch) := do
  let routes ← e.probe token.sym b.stack
  routes.zipIdx.mapM fun (r,j) => do
    let (after,places) ← push e token.sym token.extent r b.spans
    return ⟨after,places,⟨none,some j,r.1⟩ :: b.history,.normal⟩

def resume (e : Env) (token : Token) (b : Branch) (n : Nat) (r : Route) (k : Nat) :
    Option (List Branch) := do
  let (lost,kept) := b.spans.splitAt n
  let previous ← kept.head?
  let location := cover lost previous.span.stop
  let (stack,places) ← push e errorToken location r kept
  let retry ← e.probe token.sym stack
  if retry.isEmpty then
    let first :: rest := places | none
    let absorbed := join first token.extent
    let repair := Repair.mk n k r.1 absorbed
    return [⟨stack,absorbed :: rest,⟨some repair,none,[]⟩ :: b.history,.discard n⟩]
  let repair := Repair.mk n k r.1 location
  retry.zipIdx.mapM fun (next,j) => do
    let (after,spans) ← push e token.sym token.extent next places
    return ⟨after,spans,⟨some repair,some j,next.1⟩ :: b.history,.retry n⟩

def repair (e : Env) (token : Token) (b : Branch) : Option (List Branch) := do
  let cuts ← unwind e.probe b.stack
  return (← cuts.zipIdx.mapM fun ((n,r),k) => resume e token b n r k).flatten

def frontier (e : Env) (token : Token) (xs : List Branch) : Option (List Branch) := do
  let gate ← choose e.probe true token.sym (xs.map Branch.stack)
  match gate with
  | .ordinary _ => return (← xs.mapM (normal e token)).flatten
  | .panic _ => return (← xs.mapM (repair e token)).flatten

/-- Check the full ordered state projection after each real position,
    including duplicates. A cutoff or invalid edge aborts the request. -/
def next (e : Env) (token : Token) (xs : List Branch) : Except String (List Branch) :=
  match frontier e token xs with
  | none => .error "recovery probe limit or invalid transition"
  | some ys =>
    if advance e.probe e.execute true token.sym (xs.map Branch.stack) =
        some (ys.map Branch.outcome) then .ok ys
    else .error "recovery frontier mismatch"

def run (e : Env) : List Token → List Branch → Except String (List Branch)
  | [], xs => .ok xs
  | t :: ts, xs => match next e t xs with
    | .error why => .error why
    | .ok ys => run e ts ys

theorem gate {e : Env} {sym ss candidates}
    (panic : choose e.probe true sym ss = some (.panic candidates)) :
    sym.1 = 0 ∧ ss ≠ [] ∧ candidates = ss ∧
    ∀ stack ∈ ss, let c := Table.request (Table.terminal e.count sym) stack
      DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms := by
  unfold choose at panic
  simp only [bind,Option.bind_eq_some_iff,pure,Option.some.injEq] at panic
  obtain ⟨rs,all,decision⟩ := panic
  obtain ⟨condition,rfl⟩ := Decision.test.mp decision
  simp at condition
  obtain ⟨⟨real,live⟩,rfl⟩ := condition
  exact ⟨real,live,rfl,fun stack mem => Table.query_empty.mp (Table.empty_collect.mp all stack mem)⟩

theorem closest {e : Env} {stack cuts n r} (done : unwind e.probe stack = some cuts)
    (chosen : (n,r) ∈ cuts) :
    (∀ j < n, let c := Table.request e.count (stack.drop j)
      DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms) ∧
    ∃ rs, e.probe errorToken (stack.drop n) = some rs ∧ r ∈ rs := by
  obtain ⟨miss,rs,found,hit,_⟩ := Checkpoint.nearest done chosen
  exact ⟨fun j lt => Table.query_empty.mp (miss j lt),rs,found,hit⟩

theorem next_sound {e t xs ys} (ok : next e t xs = .ok ys) :
    frontier e t xs = some ys ∧
    advance e.probe e.execute true t.sym (xs.map Branch.stack) = some (ys.map Branch.outcome) := by
  unfold next at ok
  split at ok <;> try contradiction
  split at ok <;> try contradiction
  cases ok
  exact ⟨by assumption,by assumption⟩

theorem run_sound {e ts xs ys} (ok : run e ts xs = .ok ys) :
    eager e.probe e.execute true (ts.map Token.sym) (xs.map Branch.outcome) =
      some (ys.map Branch.outcome) := by
  induction ts generalizing xs with
  | nil => cases ok; rfl
  | cons t ts ih =>
    rw [run] at ok
    split at ok <;> try contradiction
    rename_i mid first
    have step := (next_sound first).2
    simp only [List.map_cons,eager,List.map_map]
    change advance _ _ _ _ (xs.map Branch.stack) >>= _ = _
    rw [step]
    exact ih ok

structure Report where
  version : Nat
  start : Nat
  paths : List (List Event)
  deriving FromJson, ToJson, DecidableEq

def report (i : Path.Input) (xs : List Branch) : Report :=
  ⟨1,i.start,xs.map fun x => x.history.reverse⟩

def env (s : Path.Session) (depth : Nat) : Env :=
  ⟨s.table.machine,s.emission.payload.source.terminals,depth⟩

def output (s : Path.Session) (i : Path.Input) (loc : Locations) (depth : Nat) :
    Except String Report := do
  let _ ← Table.load s.emission.payload
  let ts ← tokens s i loc
  let e := env s depth
  if ts.map (fun t => Table.terminal e.count t.sym) = (i.root s.emission).input then
    return report i (← run e ts [initial])
  throw "wrong recovery input framing"

structure Certified (s : Path.Session) (i : Path.Input) (loc : Locations)
    (depth : Nat) (v : Report) : Prop where
  physical : ∃ r, Table.load s.emission.payload = .ok (s.table,r)
  paths : ∃ ts xs, tokens s i loc = .ok ts ∧
    ts.map (fun t => Table.terminal (env s depth).count t.sym) = (i.root s.emission).input ∧
    run (env s depth) ts [initial] = .ok xs ∧ v = report i xs ∧
    (replay (env s depth).probe (env s depth).execute true (ts.map Token.sym)
      (Pending.one initial.outcome)).drain = some (xs.map Branch.outcome)

theorem output_sound {records i s loc depth v} (loaded : Path.load records i = .ok s)
    (ok : output s i loc depth = .ok v) : Certified s i loc depth v := by
  unfold output at ok
  simp only [bind,Except.bind] at ok
  split at ok <;> try contradiction
  rename_i table checked
  obtain ⟨t,r⟩ := table
  obtain ⟨_,⟨m,a,b,eq⟩,_⟩ := Table.load_sound checked
  obtain ⟨_,_,a',b',eq'⟩ := (Path.load_sound loaded).decoded
  rw [a] at a'
  cases a'
  rw [b] at b'
  cases b'
  have same : t = s.table := eq.trans eq'.symm
  rw [same] at checked
  split at ok <;> try contradiction
  rename_i ts request
  split at ok <;> try contradiction
  rename_i framing
  split at ok <;> try contradiction
  rename_i xs executed
  cases ok
  refine ⟨⟨r,checked⟩,ts,xs,request,framing,executed,rfl,?_⟩
  rw [replay_eq]
  exact run_sound executed

def check (s : Path.Session) (i : Path.Input) (loc : Locations) (depth : Nat) (expected : Report) :
    Except String Unit :=
  match output s i loc depth with
  | .error e => .error e
  | .ok got => if got = expected then .ok () else .error "different recovery events, order or spans"

theorem check_sound {s i loc depth v} (ok : check s i loc depth v = .ok ()) :
    output s i loc depth = .ok v := by
  unfold check at ok
  split at ok <;> try contradiction
  split at ok <;> try contradiction
  subst v
  assumption

end RustyLR.RecoveryPaths
