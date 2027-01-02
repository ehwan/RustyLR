import RustyLR.Stack
import Lean.Util.CollectAxioms
import Lean.Elab.Command

/-! Audit reduction soundness before decoding the stack plan. Replay a
    reduction with incoming unit edges and check that changing which
    arguments push values invalidates the evidence. -/
open Lean RustyLR SemanticStack GrammarEvidence

run_cmd do
  for ax in ← collectAxioms ``SemanticStack.reduction_sound do
    unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
      throwError "unexpected axiom {ax}"

structure Evidence where
  source : Values.Snapshot
  terminals : Array Bool
  reference : Array Encoding.State
  table : Array Encoding.State
  location : String
  used : Array Bool
  plans : Array Entry
  unguarded : Plan
  swapped : Plan
  misplaced : Plan
  deriving FromJson

abbrev Result := Except String

def shift (row : Encoding.State) (t : Encoding.Symbol) : Result Encoding.Shift := do
  let some edge := row.shifts.find? (·.term == t) | throw "missing shift"
  unless row.chain.isNone && edge.fold == #[0, 0, 0] do throw "unsupported shift"
  return edge

def row (states : Array Encoding.State) (i : Nat) : Result Encoding.State := do
  let some s := states[i]? | throw "missing state"
  return s

def reduction (s : Encoding.State) (rule : Nat) (look : Encoding.Symbol) : Result Unit := do
  unless s.chain.isNone && s.shifts.isEmpty &&
      s.reductions.any (fun r => r.term == look && r.rules == #[rule]) do
    throw s!"expected reduction {rule}"

/-- Start with the completed Digit. Every following unit pops one
    symbol, so all the gotos use the same unoptimized caller. -/
def units (e : Evidence) (caller : Encoding.State) (digit target : Nat)
    (look : List Encoding.Symbol) : Result (List Step × Nat) := do
  let rules := Normalization.productions e.source.ir
  let mut symbol := digit
  let mut steps := #[]
  for _ in [:e.reference.size + 1] do
    let some edge := caller.gotos.find? (·.nt == symbol) | throw "missing reference goto"
    unless edge.push && edge.fold == #[0, 0, 0] do throw "unexpected reference shortcut"
    if 4 * symbol == target then return (steps.toList, edge.dst)
    let s ← row e.reference edge.dst
    let some id := s.reductions[0]?.bind (·.rules[0]?) | throw "missing unit"
    for t in look do reduction s id t
    let some (lhs, p) := rules[id]? | throw "missing production"
    let #[x] := p.rhs | throw "non-unit alternative"
    let nt := e.source.ir.nts[lhs]!
    unless x.sym == 4 * symbol && x.steps.isEmpty && !p.required && nt.merge.isNone do
      throw "unsupported unit"
    steps := steps.push (p.action, nt.ty.map (·, nt.boxed))
    symbol := lhs
  throw "reference unit cycle"

-- Only named bindings with one location read per occurrence. Never
-- inspect a Rust expression to decide whether a name is needed.
def argument (g : Values.Snapshot) (p : Production) (i : Nat) (steps : List Step)
    (push : Bool) : Result Arg := do
  let some x := p.rhs[i]? | throw "missing child"
  let some name := x.binding | throw "unnamed child"
  let pos := "__rustylr_location_" ++ name
  unless x.steps.isEmpty && p.action.startsWith "custom:" && p.reads.contains pos &&
      p.reads.contains name == p.inputs.contains i && p.reads.contains "__rustylr_location0" &&
      p.reads.size == p.rhs.size + p.inputs.size + 1 &&
      (p.rhs.filter (·.binding == some name)).size == 1 do throw "unsupported binding"
  return ⟨(g.tokenType, g.tokenBoxed), steps, push, if p.inputs.contains i then some name else none,
    some pos⟩

structure Site where
  state : Nat
  term : Encoding.Symbol
  letter : Encoding.Symbol
  digit : Nat

structure Sample where
  sites : Array Site
  args : List Arg

/-- This fixture has no helpers to prune. Reuse the generator check for
    production usage, then require exactly one plan for every live custom
    action in production order. An unsupported additional action must fail. -/
def selected (e : Evidence) (pair digit : Nat) : Result (Plan × Plan) := do
  let g := {e.source with terminals := e.terminals}
  unless g.ir.helpers.isEmpty do throw "unexpected action helper"
  Early.finish g g true e.used e.table
  let rules := Normalization.productions g.ir
  let mut expected := #[]
  for (_, p) in rules, live in e.used, i in [:rules.size] do
    if live && p.action.startsWith "custom:" then expected := expected.push i
  unless expected == #[pair, digit] && e.plans.map (·.rule) == expected do
    throw "custom plan coverage"
  for entry in e.plans do
    let some (_, p) := rules[entry.rule]? | throw "unknown rule"
    unless entry.inOrder p.rhs.size do throw "occurrence order"
  let #[a, b] := e.plans | throw "expected two plans"
  return (a.plan, b.plan)

/-- Trace the three incoming edges from the virtual start. For 'z',
    Digit's opaque action runs first and its goto carries the push bit.
    For a numeral, two or three units collapse into the shift itself. -/
def replay (e : Evidence) : Result Sample := do
  let g := e.source
  let k := (e.location, false)
  let #[start] := g.starts | throw "expected one start"
  let some nt := g.ir.nts[start]? | throw "missing start"
  let some ty := nt.ty | throw "missing Pair type"
  let #[pair] := nt.rules | throw "expected Pair"
  let some digit := g.ir.nts.findIdx? (·.name == "Digit") | throw "missing Digit"
  let #[numberRule, custom] := g.ir.nts[digit]!.rules | throw "expected two Digit rules"
  let #[num] := numberRule.rhs | throw "expected numeric unit"
  let #[ch] := custom.rhs | throw "expected custom unit"
  let t := Normalization.tagged num.sym
  let z := Normalization.tagged ch.sym
  let rule := fun n i => (g.ir.nts.extract 0 n).foldl (fun r a => r + a.rules.size) i
  unless nt.name == "Pair" && pair.rhs.size == 3 && t.1 == 0 && z.1 == 0 &&
      num.steps.isEmpty && numberRule.action == "Identity(0)" &&
      g.ir.nts[digit]!.ty == some g.tokenType && !g.tokenBoxed && !g.ir.nts[digit]!.boxed do
    throw "unsupported fixture"
  let (pairPlan, digitPlan) ← selected e (rule start 0) (rule digit 1)
  let mut before := (← shift (← row e.reference 0) (3, 0)).dst
  let mut atState := (← shift (← row e.table 0) (3, 0)).dst
  let initial ← row e.table atState
  let some result := initial.gotos.find? (·.nt == start) | throw "missing Pair goto"
  unless result.push && stores pairPlan (ty, nt.boxed) result.push do throw "Pair store"
  let _ ← shift (← row e.table result.dst) (2, 0)
  let mut sites := #[]
  let mut args := []
  let mut letters := []
  for x in pair.rhs, i in [:pair.rhs.size] do
    let s ← row e.table atState
    let original ← row e.reference before
    let looks := if i + 1 == pair.rhs.size then [(2, 0)] else [t, z]
    let (steps, next) ← units e original digit x.sym looks
    let number ← shift s t
    let letter ← shift s z
    for look in looks do
      reduction (← row e.reference (← shift original t).dst) (rule digit 0) look
      reduction (← row e.reference (← shift original z).dst) (rule digit 1) look
      reduction (← row e.table letter.dst) (rule digit 1) look
    let some after := s.gotos.find? (·.nt == digit) | throw "missing Digit goto"
    unless after.dst == number.dst && after.fold == #[0, 0, 0] do throw "wrong destination"
    unless stores digitPlan (g.tokenType, false) after.push do throw "Digit store"
    validate k [← argument g custom 0 [] letter.push] digitPlan
    let all := (numberRule.action, some (g.tokenType, false)) :: steps
    args := (← argument g pair i all number.push) :: args
    letters := (← argument g pair i steps after.push) :: letters
    before := next
    sites := sites.push ⟨atState, t, z, digit⟩
    atState := number.dst
  reduction (← row e.reference before) (rule start 0) (2, 0)
  reduction (← row e.table atState) (rule start 0) (2, 0)
  validate k args pairPlan
  validate k letters pairPlan
  return ⟨sites, args⟩

def flipPush (e : Evidence) (site : Site) (onGoto : Bool) : Evidence :=
  let states := e.table.modify site.state fun s =>
    if onGoto then {s with gotos := s.gotos.map fun a =>
      if a.nt == site.digit then {a with push := !a.push} else a}
    else {s with shifts := s.shifts.map fun a =>
      if a.term == site.term then {a with push := !a.push} else a}
  {e with table := states}

def reject (label expected : String) (r : Result α) : IO Unit :=
  match r with
  | .ok _ => throw (IO.userError s!"accepted mutation: {label}")
  | .error why => do
    unless why == expected do throw (IO.userError s!"{label}: unexpected rejection: {why}")
    IO.println s!"Rejected {label} ({why})"

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  let e : Evidence ← IO.ofExcept (Json.parse input >>= fromJson?)
  IO.ofExcept (Values.check e.source {e.source with terminals := e.terminals})
  let sample ← IO.ofExcept (replay e)
  let args := sample.args.reverse
  IO.println s!"Accepted unit counts {args.map (·.steps.length)} with push bits {args.map (·.push)}"
  let #[a, b] := e.plans | throw (IO.userError "expected two plans")
  let pairPlan := a.plan
  let digitPlan := b.plan
  let pair := fun p => replay {e with plans := #[{a with plan := p}, b]}
  let digit := fun p => replay {e with plans := #[a, {b with plan := p}]}
  reject "lhs/rhs swap" "value extraction" (pair e.swapped)
  reject "location swap" "location extraction" (pair e.misplaced)
  for site in sample.sites do
    reject s!"shift push at {site.state}" "unit payload" (replay (flipPush e site false))
    reject s!"goto push at {site.state}" "unit payload" (replay (flipPush e site true))
  let some middle := sample.sites[1]? | throw (IO.userError "no middle digit")
  reject "missing input to discarded Digit" "unit payload"
    (replay (flipPush e {middle with term := middle.letter} false))
  let rhs :: rest := sample.args | throw (IO.userError "no RHS")
  let lost := {rhs with steps := rhs.steps ++ [("None", none)], push := false}
  let verify := fun a => validate (e.location, false) (a :: rest) pairPlan
  reject "missing rhs after consistent discard" "value extraction" (verify lost)
  reject "resurrected rhs" "unit payload"
    (verify {rhs with steps := lost.steps ++ [("Identity(0)", some rhs.input)]})
  reject "boxed rhs" "unit payload"
    (verify {rhs with input := (rhs.input.1, true)})
  reject "wrong unit location source" "unit location"
    (digit {digitPlan with moved := false})
  reject "unconditional Digit store" "Digit store" (digit e.unguarded)
  reject "wrong result type" "Pair store"
    (pair {pairPlan with result := digitPlan.result})
  let wrong := pairPlan.data.modify 0 fun op =>
    {op with bind := op.bind.map fun b => (b.1, pairPlan.result)}
  reject "wrong accessor type" "value extraction"
    (pair {pairPlan with data := wrong})
  reject "missing reserved slot" "value extraction"
    (pair {pairPlan with data := pairPlan.data.map fun op => {op with keep := false}})
  reject "omitted Empty cell" "value extraction"
    (pair {pairPlan with data := pairPlan.data.eraseIdx 1})
  reject "missing separator span" "location extraction"
    (pair {pairPlan with locations := pairPlan.locations.eraseIdx 1})

  -- Changes to the emitter/Lean interface, separate from the 19 semantic cases.
  reject "missing custom plan" "custom plan coverage" (replay {e with plans := #[a]})
  reject "duplicate custom plan" "custom plan coverage" (replay {e with plans := #[a, a, b]})
  reject "wrong production" "custom plan coverage"
    (replay {e with plans := #[a, {b with rule := b.rule - 1}]})
  reject "swapped occurrence IDs" "occurrence order"
    (replay {e with plans := #[{a with origins := a.origins.reverse}, b]})
  reject "missing occurrence ID" "occurrence order"
    (replay {e with plans := #[a, {b with origins := []}]})
  reject "hidden used production" "changed production usage"
    (replay {e with used := e.used.modify b.rule (!·)})
