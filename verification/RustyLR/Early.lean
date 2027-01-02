import RustyLR.Shortcuts
import RustyLR.Normalization

/-! Check transitions before pruning. Derive a path of single reductions
   from the original row, never from a destination already rewritten by
   the Rust optimizer. Tables after these steps retain the same row IDs. -/
namespace RustyLR.Early
open Lean GrammarEvidence Normalization
open Encoding (State Shift Goto Reduction Words Symbol)

structure Raw where
  rules : Array BuilderRule
  states : Array State
  items : Array Items
  resolved : Resolved
  deriving FromJson, ToJson

structure Evidence where
  raw : Raw
  bypassed : Array State
  deriving FromJson, ToJson

def contexts (raw : Raw) : Contexts :=
  ⟨raw.states.zipWith (fun s items =>
     ⟨items, s.shifts.map fun a => (a.term, a.dst), s.gotos.map fun a => (a.nt, a.dst),
       s.reductions.map fun r => (r.term, r.rules.qsort (· < ·))⟩) raw.items,
   raw.resolved⟩

abbrev Key := String × Bool

def storage (g : Values.Snapshot) (sym : Symbol) : Option Key := do
  let (ty, boxed) ← match sym with
    | (0, i) => do
      guard (g.terminals[i]? == some true)
      pure (g.tokenType, g.tokenBoxed)
    | (4, i) => do
      let n ← g.ir.nts[i]?
      pure (← n.ty, n.boxed)
    | _ => none
  let key := if ty.contains '"' || ty.contains '!' then ty else ty.replace "> ," ">,"
  return (key, boxed)

def keys (s : State) : Array Symbol :=
  s.shifts.map (·.term) ++ s.reductions.map (·.term)

/-- Check the entire forced row AND coverage in the reverse direction.
    This includes error and EOF. Missing lookaheads must stay misses. -/
def permits (fromRow next : State) (id : Nat) : Bool :=
  fromRow.shifts.isEmpty && fromRow.gotos.isEmpty && !fromRow.reductions.isEmpty &&
  fromRow.reductions.all (·.rules == #[id]) &&
  (keys next).all (fun t => fromRow.reductions.any (·.term == t))

theorem permits_sound {r next : State} {id : Nat} (ok : permits r next id = true)
    {t : Symbol} (enabled : t ∈ keys next) :
    r.shifts.isEmpty = true ∧
    (∃ a ∈ r.reductions, a.term = t) ∧ (∀ a ∈ r.reductions, a.rules = #[id]) := by
  simp only [permits, Bool.and_eq_true, Array.all_eq_true, Array.any_eq_true, beq_iff_eq] at ok
  obtain ⟨i, hi, rfl⟩ := Array.mem_iff_getElem.mp enabled
  obtain ⟨j, hj, eq⟩ := ok.2 i hi
  refine ⟨ok.1.1.1.1, ⟨_, Array.getElem_mem hj, eq⟩, ?_⟩
  intro a ha
  obtain ⟨k, hk, rfl⟩ := Array.mem_iff_getElem.mp ha
  exact ok.1.2 k hk

def forced (r next : State) : Except String Nat := do
  let some id := r.reductions[0]?.bind (·.rules[0]?) | throw "expected reduction"
  unless permits r next id do throw s!"uncovered or competing reduction {id}"
  return id

/-- On a miss the original may stop before the reduction or immediately
    after it. On a hit it has to perform exactly this reduction. -/
theorem continuation_sound {r next : State} {id : Nat} (ok : permits r next id = true)
    (t : Symbol) :
    ((r.reductions.any (fun a => a.term == t && a.rules == #[id])) &&
      (keys next).contains t) = (keys next).contains t := by
  cases h : (keys next).contains t with
  | false =>
    simp
  | true =>
    obtain ⟨_, ⟨a, ha, eq⟩, all⟩ := permits_sound ok (Array.contains_iff_mem.mp h)
    have witnessed := all a ha
    obtain ⟨i, hi, rfl⟩ := Array.mem_iff_getElem.mp ha
    simp only [Bool.and_true, Array.any_eq_true, Bool.and_eq_true, beq_iff_eq]
    exact ⟨i, hi, eq, witnessed⟩

private def reads (g : Values.Snapshot) (p : Production) (i : Nat) (x : Item) : Bool :=
  match x.steps[0]? with
  | some j => g.ir.helpers[j]!.input.isSome
  -- Custom action summaries already account for named and positional
  -- captures separately. Only synthesized actions derive reads by alias.
  | none => p.inputs.contains i || (!p.action.startsWith "custom:" && x.binding.isSome &&
      p.inputs.any fun k => (p.rhs[k]?.bind (·.binding)) == x.binding)

def shiftPush (g : Values.Snapshot) (opt : Bool) (rs : Rules) (items : Items) (t : Symbol) : Bool :=
  t.1 != 0 || (g.terminals[t.2]? == some true && (!opt || items.any fun (r, i) =>
    let p := rs[r]!.2
    match p.rhs[i]? with
    | some x => tagged x.sym == t && reads g p i x
    | none => false))

def noFold : Words := #[0, 0, 0]

def merges (g : Values.Snapshot) (symbol : Symbol) : Bool :=
  symbol.1 == 4 && (g.ir.nts[symbol.2]?.bind (·.merge)).isSome

def bypass (g : Values.Snapshot) (rs : Rules) (rows : Array State) (opt : Bool)
    (src : State) (symbol : Symbol) (dst : Nat) (push : Bool)
    (target : Nat) (keep : Bool) : Check := do
  let some next := rows[target]? | throw "invalid bypass destination"
  let mut atRow := dst
  let mut value := push
  let mut x := symbol
  for _ in [:rows.size + 1] do
    if atRow == target then
      unless keep == value do throw s!"push mismatch at {symbol} to {target}, expected {value}"
      return
    unless opt && symbol != (1, 0) do throw "disabled or recovery bypass"
    let some r := rows[atRow]? | throw "invalid bypass source"
    let id ← forced r next
    let some (lhs, p) := rs[id]? | throw "bypass production"
    let #[child] := p.rhs | throw "non-unit bypass"
    let n := g.ir.nts[lhs]!
    unless plain p && p.order.isNone && tagged child.sym == x && !merges g x && n.merge.isNone do
      throw s!"observable bypass at {id}"
    let some step := src.gotos.find? (·.nt == lhs) | throw "missing parent goto"
    let some forward := Shortcuts.unitPush p.action | throw "observable unit action"
    if !forward then
      unless n.ty.isNone && n.pattern != some "PlusLeft" do throw "lost base or value"
      value := false
    else
      let key := storage g (4, lhs)
      unless value && key.isSome && key == storage g x do
        throw s!"invalid identity bypass at {id}"
      value := step.push
    atRow := step.dst
    x := (4, lhs)
  throw "bypass cycle"

def checkBypass (g : Values.Snapshot) (rs : Rules) (opt : Bool) (e : Evidence) : Check := do
  let rows := e.raw.states
  unless rows.size == e.bypassed.size do throw "bypass row count"
  for old in rows, new in e.bypassed, items in e.raw.items, i in [:rows.size] do
    unless old.chain.isNone && {old with shifts := new.shifts, gotos := new.gotos} == new &&
        old.shifts.size == new.shifts.size && old.gotos.size == new.gotos.size do
      throw s!"bypass changed a row {i}"
    for a in old.shifts, b in new.shifts do
      unless a.term == b.term && a.fold == noFold && b.fold == noFold && a.push do
        throw "invalid input shift"
      let push := shiftPush g opt rs items a.term
      bypass g rs rows opt old a.term a.dst push b.dst b.push
    for a in old.gotos, b in new.gotos do
      unless a.nt == b.nt && a.fold == noFold && b.fold == noFold && a.push do
        throw "invalid input goto"
      bypass g rs rows opt old (4, a.nt) a.dst a.push b.dst b.push

structure Incoming where
  src : Nat
  sym : Symbol
  push : Bool
  deriving Inhabited

/-- Before folding, every transition creates a stack frame. The push bit
    describes the payload only. Count predecessors on this immutable graph. -/
def incoming (rows : Array State) : Array (Array Incoming) := Id.run do
  let mut pred := Array.replicate rows.size #[]
  for r in rows, i in [:rows.size] do
    for a in r.shifts do
      pred := pred.modify a.dst (·.push ⟨i, a.term, a.push⟩)
    for a in r.gotos do
      pred := pred.modify a.dst (·.push ⟨i, (4, a.nt), a.push⟩)
  return pred

/-- From the shifted element, walk back over the separators to the
    list frame. Every possible parent must return to this same frame. -/
private def appendLoop (g : Values.Snapshot) (rows : Array State)
    (pred : Array (Array Incoming)) (src lhs : Nat) (p : Production)
    (a b : Shift) (valued : Bool) : Check := do
  let count := p.rhs.size - 2
  unless count ≤ 255 && p.rhs[0]!.sym == 4 * lhs && b.dst != 0 && b.dst != a.dst do
    throw "invalid repetition loop"
  let mut cur := src
  let mut visited := #[]
  let loop := rows[b.dst]!
  for i in [:count] do
    if cur == 0 || cur == b.dst || visited.contains cur then throw "loop in separator"
    visited := visited.push cur
    let s := rows[cur]!
    if (keys s).contains (1, 0) && !loop.shifts.any (·.term == (1, 0)) then
      throw "separator recovery point"
    let some edge := pred[cur]![0]? | throw "missing predecessor"
    unless pred[cur]!.all (fun e => e.src == edge.src &&
        e.sym == tagged p.rhs[count - i]!.sym) do throw "ambiguous separator predecessor"
    cur := edge.src
  unless cur == b.dst && !pred[cur]!.isEmpty do throw "wrong list destination"
  for e in pred[cur]! do
    let some target := rows[e.src]!.gotos.find? (·.nt == lhs) | throw "missing list goto"
    unless target.dst == cur && (!valued || target.push) do throw "wrong list goto"
    if valued then
      unless e.push && storage g e.sym == storage g (4, lhs) do throw "wrong list storage"
    else
      if e.push && (storage g e.sym).isSome then throw "unexpected list storage"

private def foldEdge (g : Values.Snapshot) (rs : Rules) (blocked : Array Bool)
    (rows : Array State) (pred : Array (Array Incoming)) (src : Nat) (a b : Shift) : Check := do
  let some target := rows[b.dst]? | throw "unknown fold target"
  let id ← forced rows[a.dst]! target
  let (lhs, p) := rs[id]!
  let n := g.ir.nts[lhs]!
  let valued := n.ty.isSome
  let some x := p.rhs.back? | throw "empty fold"
  unless a.term == b.term && a.term.1 == 0 && a.term == tagged x.sym &&
      !blocked[lhs]! && !n.root && n.merge.isNone && plain p && p.order.isNone &&
      (n.pattern == some "PlusLeft" || n.pattern == some "Optional") &&
      n.rules.all (fun r => r.rhs.all fun y => y.sym % 4 == 1 || y.sym == 4 * lhs) &&
      id < 65536 && b.push == valued && (!valued || (a.push && (storage g a.term).isSome)) do
    throw s!"unsafe fold of {id} in row {src}"
  if p.rhs.size == 1 then
    let some go := rows[src]!.gotos.find? (·.nt == lhs) | throw "missing fold goto"
    let op := if !valued then Shortcuts.Op.emptyInit
      else if n.pattern == some "Optional" then .optional else .init
    unless (valued || n.pattern == some "PlusLeft") && go.dst == b.dst && go.dst != a.dst &&
        (!valued || go.push) && Shortcuts.matchesFold op p.action id 0 b.fold do
      throw "wrong initializer"
  else
    let op := if valued then Shortcuts.Op.append else .emptyAppend
    unless n.pattern == some "PlusLeft" &&
        Shortcuts.matchesFold op p.action id (p.rhs.size - 2) b.fold do throw "wrong append"
    appendLoop g rows pred src lhs p a b valued

def checkFolds (g : Values.Snapshot) (rs : Rules) (blocked : Array Bool)
    (opt : Bool) (rows folded : Array State) : Check := do
  unless rows.size == folded.size do throw "fold row count"
  let pred := incoming rows
  for r in rows, t in folded, i in [:rows.size] do
    unless {r with shifts := t.shifts} == t && r.shifts.size == t.shifts.size do
      throw s!"changed non-fold action at row {i}"
    for a in r.shifts, b in t.shifts do
      if a != b then
        unless opt do throw "fold with optimization disabled"
        foldEdge g rs blocked rows pred i a b

/-- Production IDs are stable even when pruning removes all uses. -/
def usage (count : Nat) (rows : Array State) : Except String (Array Bool) := do
  let mut used := Array.replicate count false
  for s in rows do
    for r in s.reductions do
      for i in r.rules do
        if i ≥ count then throw "unknown emitted reduction"
        used := used.set! i true
  return used

/-- Late helper pruning happens after marking reductions in the pruned
    graph. Dead productions are not emitted and retain their old indices. -/
def finish (g final : Values.Snapshot) (optimized : Bool)
    (marked : Array Bool) (pruned : Array State) : Check := do
  let rs := productions g.ir
  let used ← usage rs.size pruned
  unless used == marked do throw "changed production usage"
  let mut keep := Array.replicate g.ir.helpers.size (!optimized)
  for (_, p) in rs, live in used do
    if live then
      for x in p.rhs do
        for h in x.steps do keep := keep.set! h true
  let mut helpers := #[]
  let mut image := #[]
  for h in g.ir.helpers, live in keep do
    image := image.push helpers.size
    if live then helpers := helpers.push h
  let mut nts := #[]
  let mut i := 0
  for n in g.ir.nts do
    let mut rules := #[]
    for p in n.rules do
      let q := if !used[i]! then p else
        {p with rhs := p.rhs.map fun x => {x with steps := x.steps.map (image[·]!)}}
      rules := rules.push q
      i := i + 1
    nts := nts.push {n with rules}
  unless {g with ir := {g.ir with helpers, nts}} == final do
    throw "emitted grammar or helper remap mismatch"

/-- An explicit native preference wins. A reduction wins when both
    preferences occur in the selected group. -/
def shiftFirst (ordinary takes : Array String) : Bool :=
  let prefs := if ordinary.isEmpty then takes else ordinary
  prefs.contains "ShiftFirst" && !prefs.contains "ReduceFirst"

theorem native_preference {ordinary : Array String} (specified : ordinary.isEmpty = false)
    (a b : Array String) : shiftFirst ordinary a = shiftFirst ordinary b := by
  simp [shiftFirst, specified]

def samePriority (priorities : Array Nat) : Bool :=
  priorities.all fun p => priorities[0]?.getD p == p

theorem priority_agreement {ps : Array Nat} (ok : samePriority ps = true)
    {x y : Nat} (hx : x ∈ ps) (hy : y ∈ ps) : x = y := by
  obtain ⟨i, hi, rfl⟩ := Array.mem_iff_getElem.mp hx
  obtain ⟨j, hj, rfl⟩ := Array.mem_iff_getElem.mp hy
  have h : 0 < ps.size := by
    omega
  simp only [samePriority, Array.all_eq_true, getElem?_pos ps 0 h,
    Option.getD_some, beq_iff_eq] at ok
  exact (ok i hi).symm.trans (ok j hj)

/-- Only reconstructed trailing definitions can be markers. In cells with
    none, retain production order even for explicit native preferences. -/
def checkOrder (rs : Rules) (initial : Nat) (ids : Words) : Except String Bool := do
  if ids.isEmpty || !ids.all (· < rs.size) then throw "invalid reduction"
  let ordinary := ids.filter fun i => rs[i]!.1 < initial
  let takes := ids.filter fun i => rs[i]!.1 >= initial
  let priorities := ordinary.map fun i => rs[i]!.2.dprec.getD 0
  let order := fun i : Nat => rs[i]!.2.order
  let rank := fun i : Nat =>
    if takes.isEmpty then 0
    else if rs[i]!.1 >= initial then
      if order i == some "ReduceFirst" then 1 else 3
    else if order i == some "ReduceFirst" then 0 else 2
  unless samePriority priorities && ids.toList.Pairwise
      (fun i j => rank i < rank j ∨ (rank i = rank j ∧ i < j)) do
    throw "inconsistent reduction order or priority"
  let native := ordinary.filterMap order
  let markers := takes.filterMap order
  unless (native ++ markers).all (fun p => p == "ReduceFirst" || p == "ShiftFirst") do
    throw "unknown preference"
  return shiftFirst native markers

def check (opt : Bool) (t : Normalization.Trace) (e : Evidence) (folded : Array State) :
    Except String Normalization.Stages := do
  let g := t.target
  let rs := productions g.ir
  unless rs.map builderRule == e.raw.rules do throw "LR builder received a different grammar"
  unless e.raw.states.size == e.raw.items.size do throw "missing item sets"
  let stages ← Normalization.check opt t (contexts e.raw)
  for row in e.raw.states do
    let mut first := #[]
    for r in row.reductions do
      let preference ← checkOrder rs t.source.ir.nts.size r.rules
      let shift := row.shifts.any (·.term == r.term) && preference
      if shift != r.first then throw "shift preference mismatch"
      if shift then first := first.push r.term
    unless row.preferences == first do throw "inconsistent preference list"
  checkBypass g rs opt e
  checkFolds g rs stages.blocked opt e.bypassed folded
  return stages

end RustyLR.Early
