import RustyLR.Values
import RustyLR.Encoding

/- Replay mandatory optional expansion, then the optional rotation of
   nonempty repetitions. LR construction is an input here. We independently
   derive the conflict and recovery barriers from the two sets of LR items. -/
namespace RustyLR.Normalization
open GrammarEvidence Lean

abbrev Items := Array (Nat × Nat)
abbrev Resolved := Array (Array Nat × Array Nat)
abbrev Rules := Array (Nat × Production)

def productions (s : Snapshot) : Rules :=
  (s.nts.mapIdx fun i n => n.rules.map (i, ·)).flatten

structure Cell where
  items : Items
  shifts : Array Encoding.Symbol
  reductions : Array (Encoding.Symbol × Array Nat)
  deriving FromJson, ToJson

structure Contexts where
  cells : Array Cell
  resolved : Resolved
  deriving FromJson, ToJson

structure Trace where
  source : Values.Snapshot
  expanded : Array (Array (Array Nat × Array Nat))
  prior : Option Contexts
  target : Values.Snapshot
  deriving FromJson, ToJson

/-- IDs in resolved conflicts can disappear from the final item set. -/
def barriers (rules : Rules) (count : Nat) (ctx : Contexts) : Except String (Array Bool) := do
  if ctx.cells.isEmpty then throw "missing LR contexts"
  let mut blocked := Array.replicate count false
  for (as, bs) in ctx.resolved do
    for id in as ++ bs do
      let some (n,_) := rules[id]? | throw "invalid resolution"
      blocked := blocked.set! n true
  for c in ctx.cells do
    let conflict := c.reductions.any fun (t,rs) => rs.size > 1 || c.shifts.contains t
    let recovery := c.shifts.contains (1,0) || c.reductions.any (·.1 == (1,0))
    for (id,dot) in c.items do
      let some (n,p) := rules[id]? | throw "unknown LR item"
      if dot > p.rhs.size then throw "invalid dot"
      if conflict || (recovery && dot > 0) then blocked := blocked.set! n true
    for (_, rs) in c.reductions do
      if rs.isEmpty then throw "empty LR action"
      for id in rs do
        let some (_,p) := rules[id]? | throw "unknown reduction"
        unless c.items.contains (id,p.rhs.size) do throw "missing completed item"
  return blocked

def plain (p : Production) : Bool :=
  p.prec.isNone && p.dprec.isNone && !p.required && p.rhs.all (·.steps.isEmpty)

private def maySplit (p : Production) (opt : Nat) : Bool := Id.run do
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

/-- Expand each occurrence independently, including equal alternatives.
    Reindex named dependencies at the new positions. Bound the size by the
    submitted target since only the helper definitions can later disappear. -/
private def variants (p : Production) (opt : Nat) (item marker : Item) (limit : Nat) :
    Except String (Array Production) := do
  unless p.rhs.any (·.sym == opt) && maySplit p opt do return #[p]
  let mut ps := #[{p with rhs := #[], inputs := #[]}]
  for x in p.rhs, i in [:p.rhs.size] do
    if x.sym == opt then
      if ps.size * 2 > limit then throw "optional expansion exceeds target"
      ps := ps ++ ps.map fun q => {q with rhs := (q.rhs.push marker).push {item with binding := none}}
    else
      ps := ps.map fun q =>
        {q with rhs := q.rhs.push x
                inputs := if p.inputs.contains i then q.inputs.push q.rhs.size else q.inputs}
  return ps

private def trigger (s : Snapshot) (cells : Array (Array Nat × Array Nat)) : Except String Nat := do
  let rs := productions s
  for (loops,reductions) in cells do
    for id in reductions do
      let some (i,p) := rs[id]? | throw "unknown optional reduction"
      let n := s.nts[i]!
      if p.rhs.isEmpty && n.pattern == some "Optional" && !n.root && loops.contains i then
        return i
  throw "missing optional cycle"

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
  split at ok <;> simp_all

def expandOptional (s : Snapshot) (idx limit : Nat) : Except String Snapshot := do
  let some n := s.nts[idx]? | throw "unknown optional"
  let #[present,absent] := n.rules | throw "optional alternatives"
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
  let marker : Item := ⟨4*s.nts.size, none, #[]⟩
  let mut name := s!"__RustyLRTake{s.nts.size}"
  for _ in [:s.nts.size] do
    if !s.nts.any (·.name == name) then break
    name := name ++ "_"
  let gate : Production := ⟨#[], "None", #[], #[], false, none, none, none, some order⟩
  let mut nts := s.nts.push ⟨name, some "Group", false, none, none, false, #[gate]⟩
  let mut changed := false
  for m in s.nts, i in [:s.nts.size] do
    if i == idx then continue
    let mut rules := #[]
    for p in m.rules do
      let out ← variants p (4*idx) item marker limit
      if out.size > 1 then changed := true
      rules := rules ++ out
    nts := nts.set! i {m with rules}
  if !changed then throw "no optional occurrence expanded"
  unless nts.any (fun m => m.rules.any fun p => p.rhs.any (·.sym == 4*idx)) do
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
      step.rhs[0]!.sym == x.sym && step.rhs.back!.sym == 4*i do
    throw s!"invalid rotation of {n.name}"
  if x.sym % 4 != 1 then
    let j := x.sym / 4
    let some child := s.ir.nts[j]? | throw "unknown repetition child"
    unless x.sym % 4 == 0 && !nullable[j]! &&
        (child.ty.isNone || s.localMerge[j]? == some true) do
      throw "nullable or retained item in rotation"
  return {n with pattern := some "PlusLeft"
                 rules := #[{base with order := none}, {step with rhs := step.rhs.reverse}]}

/-- Return barriers that also constrain folding in the resulting automaton. -/
def check (optimized : Bool) (t : Trace) (after : Contexts) : Except String (Array Bool) := do
  let mut s := t.source
  let target := t.target
  let initial := s.ir.nts.size
  let count := target.ir.nts.size
  unless initial + t.expanded.size == count && s.localMerge.size == initial &&
      s.terminals.size == s.ir.classes.size && !s.starts.isEmpty &&
      s.starts.all (· < initial) do throw "normalization domain"
  for n in s.ir.nts do
    for p in n.rules do
      for x in p.rhs do
        if (x.sym % 4 == 0 && x.sym / 4 >= initial) ||
            (x.sym % 4 == 1 && x.sym / 4 >= s.ir.classes.size) ||
            x.steps.any (· >= s.ir.helpers.size) then throw "bad normalization input"
  let limit := (productions target.ir).size + 2 * t.expanded.size
  for cells in t.expanded do
    let idx ← trigger s.ir cells
    s := {s with ir := ← expandOptional s.ir idx limit, localMerge := s.localMerge.push false}
  let mut blocked ← barriers (productions target.ir) count after
  let changed := (Array.range count).filter fun i => s.ir.nts[i]!.pattern != target.ir.nts[i]!.pattern
  if changed.isEmpty then
    if t.prior.isSome then throw "unexpected rotation evidence"
  else
    if !optimized then throw "rotation with optimizations disabled"
    let some prior := t.prior | throw "missing original LR contexts"
    let before ← barriers (productions s.ir) count prior
    blocked := blocked.zipWith (· || ·) before
    let nullable := derivable s.ir false
    let mut nts := s.ir.nts
    for i in changed do
      if blocked[i]! then throw "rotation across conflict or recovery boundary"
      nts := nts.set! i (← rotate s i nullable)
    s := {s with ir := {s.ir with nts}}
  unless s == target do throw "normalization result mismatch"
  return blocked

end RustyLR.Normalization
