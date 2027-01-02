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

def empty (pos : Nat) : Extent := ⟨⟨pos, pos⟩, false⟩

def join (x y : Extent) : Extent :=
  if !x.occupied then y
  else if !y.occupied then x
  else ⟨⟨x.span.start, y.span.stop⟩, true⟩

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
  let word := classes.zipWith (fun k x => Token.mk (0, k) ⟨x, true⟩) loc.spans
  return ⟨(3, i.start), empty 0⟩ :: word ++ [⟨eof, empty loc.eof⟩]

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

def Branch.outcome (x : Branch) : Outcome := (x.move, x.stack)
def initial : Branch := ⟨[Storage.pack (0, 0)], [empty 0], [], .normal⟩

structure Env where
  t : DFS.Machine
  count : Nat
  depth : Nat

def Env.probe (e : Env) := Table.probe e.t e.count e.depth
def Env.execute (e : Env) := Table.execute e.t e.count (fun _ _ => true)

def appendPlace (loc : Extent) (n : Nat) (places : List Extent) : Option (List Extent) := do
  let (old, rest) := places.splitAt (n + 1)
  guard (old.length == n + 1 && !rest.isEmpty)
  return join (cover old loc.span.start) loc :: rest

/-- Build the entire successful reduction prefix before a shift. A folded
    append spans the old list, all separators and the new token. -/
private def relocate (e : Env) (sym : Encoding.Symbol) (loc : Extent) (route : Route)
    (spans : List Extent) (after : Stack) : Option (List Extent) := do
  let mut places := spans
  for id in route.1 do
    let (_, n) ← e.t.rule id
    let (kids, rest) := places.splitAt n
    guard (kids.length == n && !rest.isEmpty)
    let prev := ((places.head?).getD (empty 0)).span.stop
    places := cover kids prev :: rest
  guard (places.length == route.2.length)
  let q ← route.2.head?
  let cell := e.t.lookup (Storage.unpack q) (Table.terminal e.count sym)
  let edge ← cell.edge
  let shifted ← match edge.append with
    | none => pure (loc :: places)
    | some n => appendPlace loc n places
  guard (shifted.length == after.length)
  return shifted

def push (e : Env) (sym : Encoding.Symbol) (loc : Extent) (route : Route)
    (spans : List Extent) : Option (Stack × List Extent) := do
  let after ← e.execute sym route
  let shifted ← relocate e sym loc route spans after
  return (after, shifted)

theorem push_execute {e : Env} {sym : Encoding.Symbol} {loc : Extent} {r : Route}
    {spans : List Extent} {stack : Stack} {places : List Extent}
    (ok : push e sym loc r spans = some (stack, places)) : e.execute sym r = some stack := by
  unfold push at ok
  simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq, Prod.mk.injEq] at ok
  obtain ⟨after, hit, _, _, rfl, rfl⟩ := ok
  exact hit

private theorem associative (a b c : Extent) : join (join a b) c = join a (join b c) := by
  cases x : a.occupied
  all_goals cases y : b.occupied
  all_goals cases z : c.occupied
  all_goals simp [join, x, y, z]

/-- A folded append of an ordinary input token has the same extent as
    pushing the token and reducing the list with all separators. -/
theorem append_cover (old : List Extent) (t : Extent) (occupied : t.occupied = true)
    (anchor : Nat) :
    join (cover old t.span.start) t = cover (t :: old) anchor := by
  let f := fun acc x => join x acc
  have fold (xs : List Extent) (a : Extent) :
      join (xs.foldl f a) t = xs.foldl f (join a t) := by
    induction xs generalizing a with
    | nil =>
      rfl
    | cons x xs ih =>
      rw [List.foldl_cons, List.foldl_cons, ih]
      simp only [f, associative]
  unfold cover
  rw [fold, List.foldl_cons]
  simp [join, empty, occupied, f]

theorem appendPlace_sound {t : Extent} {n : Nat} {places after : List Extent}
    (occupied : t.occupied = true) (anchor : Nat)
    (ok : appendPlace t n places = some after) :
    n + 1 < places.length ∧
      after = cover (t :: places.take (n + 1)) anchor :: places.drop (n + 1) := by
  unfold appendPlace at ok
  rw [List.splitAt_eq] at ok
  simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq, guard] at ok
  obtain ⟨_, h, eq⟩ := ok
  split at h
  case isFalse =>
    contradiction
  rename_i valid
  simp at valid
  rw [← eq, append_cover (List.take (n + 1) places) t occupied anchor]
  exact ⟨by omega, rfl⟩

def shifts (e : Env) (t : Token) (b : Branch) (places : List Extent)
    (move : Move) (repair : Option Repair) (routes : List Route) :=
  routes.zipIdx.mapM fun (r, j) => do
    let (after, spans) ← push e t.sym t.extent r places
    return Branch.mk after spans (⟨repair, some j, r.1⟩ :: b.history) move

def normal (e : Env) (token : Token) (b : Branch) : Option (List Branch) := do
  let routes ← e.probe token.sym b.stack
  shifts e token b b.spans .normal none routes

def resume (e : Env) (token : Token) (b : Branch) (n : Nat) (r : Route) (k : Nat) :
    Option (List Branch) := do
  let (lost, kept) := b.spans.splitAt n
  let previous ← kept.head?
  let location := cover lost previous.span.stop
  let (stack, places) ← push e errorToken location r kept
  let retry ← e.probe token.sym stack
  if retry.isEmpty then
    let first :: rest := places | none
    let absorbed := join first token.extent
    let repair := Repair.mk n k r.1 (join location token.extent)
    return [⟨stack, absorbed :: rest, ⟨some repair, none, []⟩ :: b.history, .discard n⟩]
  let repair := Repair.mk n k r.1 location
  shifts e token b places (.retry n) (some repair) retry

def repair (e : Env) (token : Token) (b : Branch) : Option (List Branch) := do
  let cuts ← unwind e.probe b.stack
  return (← cuts.zipIdx.mapM fun ((n, r), k) => resume e token b n r k).flatten

/-- Probe each parent once. An incomplete probe or failed shift aborts
    before the empty-frontier test and cannot authorize recovery. -/
def frontier (e : Env) (token : Token) (xs : List Branch) : Option (List Branch) := do
  let ordinary := (← xs.mapM (normal e token)).flatten
  if token.sym.1 == 0 && !xs.isEmpty && ordinary.isEmpty then
    return (← xs.mapM (repair e token)).flatten
  return ordinary

theorem gate {e : Env} {sym : Encoding.Symbol} {ss candidates : List Stack}
    (panic : choose e.probe true sym ss = some (.panic candidates)) :
    sym.1 = 0 ∧ ss ≠ [] ∧ candidates = ss ∧
    ∀ stack ∈ ss, let c := Table.request (Table.terminal e.count sym) stack
      DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms := by
  unfold choose at panic
  simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at panic
  obtain ⟨rs, all, decision⟩ := panic
  obtain ⟨condition, rfl⟩ := Decision.test.mp decision
  simp at condition
  obtain ⟨⟨real, live⟩, rfl⟩ := condition
  exact ⟨real, live, rfl, fun stack mem => Table.query_empty.mp (Table.empty_collect.mp all stack mem)⟩

theorem closest {e : Env} {stack : Stack} {cuts : List (Nat × Route)} {n : Nat} {r : Route}
    (done : unwind e.probe stack = some cuts)
    (chosen : (n, r) ∈ cuts) :
    (∀ j < n, let c := Table.request e.count (stack.drop j)
      DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms) ∧
    ∃ rs, e.probe errorToken (stack.drop n) = some rs ∧ r ∈ rs := by
  obtain ⟨miss, rs, found, hit, _⟩ := Checkpoint.nearest done chosen
  exact ⟨fun j lt => Table.query_empty.mp (miss j lt), rs, found, hit⟩

/-- Unwinding preserves the entire order of routes at the first cut,
    including identical routes appearing at different positions. -/
theorem cut_index {p : Probe} {stack : Stack} {cuts : List (Nat × Route)} {n : Nat}
    {r : Route} {k : Nat} (done : unwind p stack = some cuts)
    (slot : cuts[k]? = some (n, r)) :
    ∃ rs, p errorToken (stack.drop n) = some rs ∧ rs[k]? = some r := by
  induction stack generalizing cuts n with
  | nil =>
    cases done
    simp at slot
  | cons q qs ih =>
    rw [unwind] at done
    simp only [bind, Option.bind_eq_some_iff, pure] at done
    obtain ⟨rs, h, step⟩ := done
    split at step
    · simp only [Option.bind_eq_some_iff, Option.some.injEq] at step
      obtain ⟨lower, more, rfl⟩ := step
      rw [List.getElem?_map] at slot
      cases pos : lower[k]? with
      | none =>
        simp [pos] at slot
      | some v =>
        obtain ⟨j, u⟩ := v
        simp [pos] at slot
        obtain ⟨rfl, rfl⟩ := slot
        exact ih more pos
    · cases step
      rw [List.getElem?_map] at slot
      cases pos : rs[k]? with
      | none =>
        simp [pos] at slot
      | some u =>
        simp [pos] at slot
        obtain ⟨rfl, rfl⟩ := slot
        exact ⟨rs, h, pos⟩

end RustyLR.RecoveryPaths
