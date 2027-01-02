import RustyLR.Choices

/-! Replay mandatory optional expansion, then the optional rotation of
   nonempty repetitions. LR construction is an input here. We independently
   derive the conflict and recovery barriers from the two sets of LR items. -/
namespace RustyLR.Normalization
open GrammarEvidence Lean

structure Trace where
  source : Values.Snapshot
  expanded : Array Trial
  choices : Option Selection
  prior : Option Trial
  target : Values.Snapshot
  lr : LR.Policy
  deriving FromJson, ToJson

def plain (p : Production) : Bool :=
  p.prec.isNone && p.dprec.isNone && !p.required && p.rhs.all (·.steps.isEmpty)

def maySplit (p : Production) (opt : Nat) : Bool := Id.run do
  if p.action != "None" && !p.action.startsWith "custom:" then return false
  -- Removing a sibling shifts all subsequent positional names.
  for i in [:p.rhs.size] do
    if p.reads.contains s!"__rustylr_data_{i}" || p.reads.contains s!"__rustylr_location_{i}" then
      return false
    let x := p.rhs[i]!
    if x.sym == opt then
      if !x.steps.isEmpty || p.inputs.contains i then return false
      if let some name := x.binding then
        let key := if name.startsWith "r#" then (name.drop 2).toString else name
        if p.reads.contains name || p.reads.contains ("__rustylr_location_" ++ key) then return false
  return true

/-- Count an optional's alternatives before allocating any of them.
    Nested occurrences inside an optional remain intact during this pass. -/
def expansionSize (s : Snapshot) (idx : Nat) : Nat :=
  s.nts.foldl (fun total n => total + if n.pattern == some "Optional" then n.rules.size
    else n.rules.foldl (fun count p =>
      let uses := p.rhs.countP (·.sym == 4 * idx)
      count + if uses > 0 && maySplit p (4 * idx) then 2^uses else 1) 0) 0

/-- Expand each occurrence independently, including equal alternatives.
    Reindex named dependencies at the new positions. Bound the size by the
    submitted target since only the helper definitions can later disappear. -/
private def variants (p : Production) (opt : Nat) (item : Item) (marker : Option Item)
    (limit : Nat) :
    Except String (Array Production) := do
  unless p.rhs.any (·.sym == opt) && maySplit p opt do return #[p]
  let mut ps := #[{p with rhs := #[], inputs := #[]}]
  for x in p.rhs, i in [:p.rhs.size] do
    if x.sym == opt then
      if ps.size * 2 > limit then throw "optional expansion exceeds target"
      ps := ps ++ ps.map fun q =>
        let rhs := if let some m := marker then q.rhs.push m else q.rhs
        {q with rhs := rhs.push {item with binding := none}}
    else
      ps := ps.map fun q =>
        {q with rhs := q.rhs.push x
                inputs := if p.inputs.contains i then q.inputs.push q.rhs.size else q.inputs}
  return ps

def optionalCycle (plain : Snapshot) (rows : Contexts) : Option Nat := Id.run do
  let rs := productions plain
  for c in rows.cells, row in [:rows.cells.size] do
    for (_, ids) in c.reductions do
      for id in ids do
        let (i, p) := rs[id]!
        let n := plain.nts[i]!
        if p.rhs.isEmpty && n.pattern == some "Optional" && !n.root && c.goto i == some row then
          return some i
  return none

/-- While expansion is still in progress the builder strips every earlier
    marker occurrence but keeps its definition, so rule IDs remain aligned. -/
private def trigger (s : Snapshot) (initial : Nat) (trial : Trial) : Except String Nat := do
  let plain := filterTakes s initial false (fun _ _ _ => false)
  let _ ← validateTrial plain trial
  let some i := optionalCycle plain trial.rows | throw "missing optional cycle"
  return i

/-- Originally the empty reduction chooses absence. After expansion
    the marker reduction chooses presence, reversing the local decision. -/
def markerOrder : Option String → Option String
  | some "ShiftFirst" => some "ReduceFirst"
  | some "ReduceFirst" => some "ShiftFirst"
  | _ => none

theorem marker_choice {order flipped : String}
    (ok : markerOrder (some order) = some flipped) :
    (order = "ShiftFirst" ∧ flipped = "ReduceFirst") ∨
    (order = "ReduceFirst" ∧ flipped = "ShiftFirst") := by
  unfold markerOrder at ok
  split at ok
  all_goals simp_all

def expandOptional (s : Snapshot) (idx limit : Nat) : Except String Snapshot := do
  let some n := s.nts[idx]? | throw "unknown optional"
  let #[present, absent] := n.rules | throw "optional alternatives"
  let #[item] := present.rhs | throw "optional child"
  unless n.pattern == some "Optional" && !n.root && n.merge.isNone &&
      absent.rhs.isEmpty && absent.prec.isNone && absent.dprec.isNone &&
      present.prec.isNone && present.dprec.isNone && present.order.isNone &&
      !present.required && !absent.required &&
      (if n.ty.isSome then present.action == "OptionSome(0)" && absent.action == "OptionNone"
       else present.action == "None" && absent.action == "None") do
    throw "unsafe optional"
  unless item.steps.isEmpty do throw "delayed helper in optional"
  let some order := markerOrder absent.order | throw "missing optional preference"
  let marker : Option Item := if canTake s idx item.sym then
      some ⟨4 * s.nts.size, none, #[]⟩ else none
  let mut name := s!"__RustyLRTake{s.nts.size}"
  for _ in [:s.nts.size] do
    if !s.nts.any (·.name == name) then break
    name := name ++ "_"
  let gate : Production := ⟨#[], "None", #[], #[], false, none, none, none, some order⟩
  let mut nts := s.nts
  if marker.isSome then
    nts := nts.push ⟨name, some "Group", false, none, none, false, #[gate]⟩
  let mut changed := false
  for m in s.nts, i in [:s.nts.size] do
    -- A shared inner optional can appear again when its enclosing
    -- optional is expanded. Preserve both choices until that point.
    if m.pattern == some "Optional" then continue
    let mut rules := #[]
    for p in m.rules do
      let out ← variants p (4 * idx) item marker limit
      if out.size > 1 then changed := true
      rules := rules ++ out
    nts := nts.set! i {m with rules}
  if !changed then throw "no optional occurrence expanded"
  unless nts.any (fun m => m.rules.any fun p => p.rhs.any (·.sym == 4 * idx)) do
    nts := nts.set! idx {n with rules := #[]}
  return {s with nts}

private def rotate (s : Values.Snapshot) (i : Nat) (nullable : Array Bool) :
    Except String Nonterminal := do
  let n := s.ir.nts[i]!
  let #[base, step] := n.rules | throw "repetition alternatives"
  let #[x] := base.rhs | throw "repetition base"
  unless n.pattern == some "PlusRight" && !n.root && n.merge.isNone && n.ty.isNone &&
      plain base && plain step && base.action == "None" && step.action == "None" &&
      (step.rhs.size == 2 || (step.rhs.size == 3 && step.rhs[1]!.sym % 4 == 1)) &&
      step.rhs[0]!.sym == x.sym && step.rhs.back!.sym == 4 * i do
    throw s!"invalid rotation of {n.name}"
  if x.sym % 4 != 1 then
    let j := x.sym / 4
    let some child := s.ir.nts[j]? | throw "unknown repetition child"
    unless x.sym % 4 == 0 && !nullable[j]! &&
        (child.ty.isNone || s.localMerge[j]? == some true) do
      throw "nullable or retained item in rotation"
  return {n with pattern := some "PlusLeft"
                 rules := #[{base with order := none}, {step with rhs := step.rhs.reverse}]}

/-- Share the already reconstructed grammar boundaries with the language
    proof. They carry no authority to waive any of its checks. -/
structure Stages where
  blocked : Array Bool
  expansions : Array (Nat × Snapshot)
  selected : Snapshot

/-- Return barriers that also constrain folding in the resulting automaton. -/
def check (optimized : Bool) (t : Trace) (after : Contexts) : Except String Stages := do
  let mut s := t.source
  let target := t.target
  let initial := s.ir.nts.size
  let count := target.ir.nts.size
  unless initial ≤ count && count ≤ initial + t.expanded.size && s.localMerge.size == initial &&
      s.terminals.size == s.ir.classes.size && !s.starts.isEmpty &&
      s.starts.all (· < initial) do throw "normalization domain"
  for n in s.ir.nts do
    for p in n.rules do
      for x in p.rhs do
        unless validItem s.ir n x do throw "bad normalization input"
  let optionals := (s.ir.nts.filter (·.pattern == some "Optional")).size
  if t.expanded.size > optionals ^ 2 then throw "too many optional expansions"
  let limit := (productions target.ir).size + 2 * t.expanded.size
  let mut expansions := #[]
  for trial in t.expanded do
    let idx ← trigger s.ir initial trial
    s := {s with ir := ← expandOptional s.ir idx limit}
    expansions := expansions.push (idx, s.ir)
  let ir ← selectTakes s.ir initial t.choices ((t.prior.map (·.rows)).getD after)
  unless ir.nts.size == count do throw "normalization domain"
  s := {s with ir, localMerge := s.localMerge ++ Array.replicate (count - initial) false}
  let mut blocked ← barriers (productions target.ir) count after
  let changed := (Array.range count).filter fun i => s.ir.nts[i]!.pattern != target.ir.nts[i]!.pattern
  if changed.isEmpty then
    if t.prior.isSome then throw "unexpected rotation evidence"
  else
    if !optimized then throw "rotation with optimizations disabled"
    let some prior := t.prior | throw "missing original LR contexts"
    let before ← validateTrial s.ir prior
    if hasCycle s.ir prior.rows then throw "reduction cycle before rotation"
    blocked := blocked.zipWith (· || ·) before
    let nullable := derivable s.ir false
    let mut nts := s.ir.nts
    for i in changed do
      if blocked[i]! then throw "rotation across conflict or recovery boundary"
      nts := nts.set! i (← rotate s i nullable)
    s := {s with ir := {s.ir with nts}}
  unless s == target do throw "normalization result mismatch"
  if hasCycle target.ir after then throw "reduction cycle"
  return ⟨blocked, expansions, ir⟩

end RustyLR.Normalization
