import RustyLR.Cycles

/-! Compare two trials along common derivations. Keep callers waiting
    until a child can finish on the required lookahead. Report differences
    in reachable actions and check for reduction cycles. -/
namespace RustyLR.Normalization
open GrammarEvidence
open Encoding (Symbol)

/-- Only the original row identifies an action across multiple trials. -/
inductive Difference where
  | shift (row : Nat) (kind token : Nat)
  | reduce (row : Nat) (kind token : Nat) (rule : Nat)
  | missingGoto (row nonterminal : Nat)
  | missingTake (row nonterminal : Nat)
  | cycle
  deriving BEq, Ord, Inhabited

private structure Call where
  left : Nat
  right : Nat
  nt : Nat
  input : Option Symbol
  follow : Option Symbol
  deriving BEq, Hashable, Inhabited

private structure Cursor where
  call : Call
  id : Nat
  dot : Nat
  left : Nat
  right : Nat
  input : Option Symbol
  deriving BEq, Hashable, Inhabited

private structure Search where
  pending : Array Cursor := #[]
  seen : Std.HashSet Cursor := {}
  waiting : Std.HashMap Call (Array Cursor) := {}
  done : Std.HashSet Call := {}
  changes : Array Difference := #[]

private def Search.add (s : Search) (c : Cursor) : Search :=
  if s.seen.contains c then s
  else {s with pending := s.pending.push c, seen := s.seen.insert c}

private def Search.enter (s : Search) (call : Call) (rules : Array (Array Nat)) : Search :=
  rules[call.nt]!.foldl (fun st id =>
    st.add ⟨call, id, 0, call.left, call.right, call.input⟩) s

private def Search.report (s : Search) (d : Difference) : Search :=
  {s with changes := s.changes.push d}

/-- A call is complete only after some common derivation can reduce on the
    specified lookahead. A recursive call never witnesses its own completion. -/
private def Search.finish (s : Search) (c : Call) : Search := Id.run do
  if s.done.contains c then return s
  let callers := s.waiting.getD c #[]
  let next := {s with done := s.done.insert c, waiting := s.waiting.erase c}
  return callers.foldl Search.add next

private def Search.wait (s : Search) (child : Call) (resume : Cursor)
    (rules : Array (Array Nat)) : Search := Id.run do
  if s.done.contains child then return s.add resume
  let callers := s.waiting.getD child #[]
  let next := if callers.isEmpty then s.enter child rules else s
  return {next with waiting := next.waiting.insert child (callers.push resume)}

/-- Compare the reachable action pairs. Follow an ordinary production in
    lockstep, except for synthetic epsilon decisions in the trial. Both
    tables retain unproductive rules in their actual conflict decisions. -/
def differences (g : Snapshot) (initial : Nat) (plain trial : Contexts) :
    Except String (Array Difference) := do
  let some root := g.nts.findIdx? (·.name == "Augmented") | throw "missing augmented start"
  let rs := productions g
  let nullable := derivable g false
  let productive := derivable g true
  let live := fun (p : Nat × Production) => p.2.rhs.all (fun x => derives productive true x.sym)
  let fs := firsts g.nts.size (rs.filter live) nullable
  let mut rules : Array (Array Nat) := Array.replicate g.nts.size #[]
  for r in rs, id in [:rs.size] do
    if live r then rules := rules.modify r.1 (·.push id)
  let mut s := Search.enter {} ⟨0, 0, root, none, none⟩ rules
  -- Every cursor is scheduled once. Bound the number of pairs of rows,
  -- nonterminals, token constraints and dotted productions explicitly.
  let dots := rs.foldl (fun n p => n + p.2.rhs.size + 1) 0
  let tokens := dots + 1
  let pairs := plain.cells.size * trial.cells.size
  let bound := pairs ^ 2 * g.nts.size * tokens ^ 3 * dots
  for _ in [:bound] do
    let some c := s.pending.back? | break
    s := {s with pending := s.pending.pop}
    let a := plain.cells[c.left]!
    let b := trial.cells[c.right]!
    let rhs := rs[c.id]!.2.rhs
    let accepts := fun t => c.input.isNone || c.input == some t
    let some x := rhs[c.dot]? | do
      let some t := c.call.follow | continue
      if !accepts t then continue
      if a.reduces t c.id != b.reduces t c.id then
        s := s.report (.reduce c.left t.1 t.2 c.id)
      else if a.reduces t c.id then
        s := s.finish c.call
      continue
    let next := {c with dot := c.dot + 1}
    if x.sym % 4 != 0 then
      let t := tagged x.sym
      if !accepts t then continue
      match a.shift t, b.shift t with
      | some l, some r => s := s.add {next with left := l, right := r, input := none}
      | none, none => pure ()
      | _, _ => s := s.report (.shift c.left t.1 t.2)
      continue
    let n := x.sym / 4
    let some r := b.goto n | do
      s := s.report (.missingGoto c.left n)
      continue
    let look := following fs nullable rhs next.dot c.call.follow
    if n >= initial then
      let required := look.filter accepts
      if required.isEmpty then continue
      let #[take] := rules[n]! | throw "invalid take definition"
      if required.all (b.reduces · take) then
        s := s.add {next with right := r}
      else
        s := s.report (.missingTake c.left n)
      continue
    let some l := a.goto n | do
      s := s.report (.missingGoto c.left n)
      continue
    for t in look do
      if let some input := c.input then
        unless fs[n]!.contains input || (nullable[n]! && input == t) do continue
      let child : Call := ⟨c.left, c.right, n, c.input, some t⟩
      s := s.wait child {next with left := l, right := r, input := some t} rules
  unless s.pending.isEmpty do throw "incomplete context walk"
  if hasCycle g trial then s := s.report .cycle
  return s.changes.qsort (fun x y => compare x y == .lt)

end RustyLR.Normalization
