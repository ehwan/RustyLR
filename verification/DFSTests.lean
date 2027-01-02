import RustyLR.Policy
import RustyLR.RecoveryDFS
import RustyLR.StackDepth

/-! Exercise the syntax model on actual generated tables, independently
    of the user action dispatcher. See the fixtures in verify.py. -/
open Lean RustyLR RustyLR.DFS

-- Directly exercise the independent progress verifier on cases the
-- source grammar checks would reject before a certificate was emitted.
private def push (src term dst : Nat) : Entry :=
  ⟨(src, 0), term, ⟨{shift := true}, some ⟨(dst, 0), none⟩⟩⟩

private def reduce (src term id : Nat) : Entry :=
  ⟨(src, 0), term, ⟨{rules := [id]}, none⟩⟩

/- Expose the independent recognition obligations directly. Both rules
   reduce a single symbol to S, but their terminal identities differ. -/
namespace RecognitionCases
open RustyLR.Language RustyLR.Completeness

private def one : Table := {
  entries := #[push 0 4 1, push 1 0 2, reduce 2 3 0, push 3 3 4, push 1 1 5, reduce 5 3 1]
  rule := fun i => if i < 2 then some (0, 1) else none
  goto := fun q i => if q == 1 && i == 0 then some 3 else none }

private def a := Atom.tokens [1]
private def b := Atom.tokens [5]
private def marker := Atom.tokens [Handles.Model.entry 0]
private def model : Handles.Model := {
  parser := one.machine
  body := #[[[a], [b]]]
  starts := #[0]
  productions := #[(0, [a]), (0, [b])]
  tokens := fun t => if t == 4 then [Handles.Model.entry 0] else [4 * t + 1]
  eof := 3
  columns := 5
  required := #[[none], [some marker, none], [some a],
    [some (.nt 0), some marker, none], [], [some b]] }

private def chart : Chart := {
  code := (· / 4)
  first := #[⟨[0, 1], false⟩]
  callers := #[[(1, [3])]] }

private def coversAll (t : Table) (c : Chart) : Bool :=
  complete t.machine c model.body && entry t.machine c 3 4 0

private def wrong := {one with entries := one.entries.set! 2 (reduce 2 3 1)}
#guard model.check && coversAll one chart
#guard !{model with parser := wrong.machine}.check
#guard !coversAll wrong chart
#guard !{model with required := model.required.set! 3 [some (.nt 0), some marker]}.check
#guard !{model with parser := {one with goto := fun _ _ => some 3}.machine}.check
#guard !coversAll {one with goto := fun _ _ => none} chart
#guard !coversAll one {chart with first := #[⟨[0], false⟩]}
#guard !coversAll one {chart with callers := #[[(1, [1])]]}
#guard !coversAll one {chart with callers := #[]}

private def noShift := {one with entries := one.entries.eraseIdx! 1}
private def noReduce := {one with entries := one.entries.eraseIdx! 2}
private def missing (t : Table) (vs : List LR.Veto) :
    Bool := coversAll t {chart with vetoes := .ofList vs}
#guard !missing noShift [] && !missing noReduce []
#guard missing noShift [⟨1, 0, none⟩]
#guard !missing noShift [⟨1, 0, some 0⟩]
#guard !missing noShift [⟨1, 1, none⟩]
#guard missing noReduce [⟨2, 3, some 0⟩]
#guard !missing noReduce [⟨2, 3, some 1⟩]
#guard !missing noReduce [⟨5, 3, some 0⟩]
#guard !missing noReduce [⟨2, 1, some 0⟩]
#guard !missing {noReduce with entries := noReduce.entries.pop} [⟨2, 3, some 0⟩]

end RecognitionCases

private def passes (t : Table) (count : Nat) := (Ranking.synthesize t count).checks t

private def progressCases : Except String Unit := do
  let unit : Table := {
    entries := #[push 0 0 1, push 1 1 2, reduce 2 3 0, reduce 3 3 1]
    rule := fun id => some (id, 1)
    goto := fun b n => if b == 1 then some (3 - n) else none }
  if passes unit 2 then throw "accepted unit cycle"
  let split := {unit with entries := unit.entries.set! 3 (reduce 3 4 1)}
  unless passes split 2 do throw "mixed different lookaheads in one cycle"
  let missing := {split with goto := fun _ _ => none}
  if passes missing 0 then throw "accepted missing goto"
  let growing := {unit with rule := fun _ => some (0, 0), goto := fun q _ => some q}
  if passes growing 1 then throw "accepted nullable stack growth"
  let hidden : Table := {
    entries := #[push 0 0 1, push 1 1 2, reduce 2 3 0, reduce 3 3 1]
    rule := fun id => some (id, 2 * id)
    goto := fun _ n => some (3 - n) }
  if passes hidden 2 then throw "accepted a cycle across epsilon and binary reductions"
  -- A dead goto cannot justify any frame. Conversely, an omitted live
  -- predecessor in the candidate must fail even if it would hide a cycle.
  unless passes {unit with entries := unit.entries.eraseIdx! 1} 2 do
    throw "rejected unreachable unit cycle"
  let forged : Ranking := {pred := fun _ => [], top := fun _ _ => 0, edge := fun _ _ _ => 0}
  if forged.checks unit then throw "accepted omitted stack edge"
  let zero := {Ranking.synthesize split 2 with top := fun _ _ => 0, edge := fun _ _ _ => 0}
  if zero.checks split then throw "accepted non-decreasing measure"
  -- Forty binary layers expose two bases along more than a trillion paths.
  let mut edges := #[push 0 0 1, push 0 1 2]
  for i in [:40] do
    for j in [1, 2] do
      let src := 2 * i + j
      edges := (edges.push (push src 0 (2 * i + 3))).push (push src 1 (2 * i + 4))
  let layered : Table := {
    entries := (edges.push (reduce 81 2 0)).push (reduce 82 2 0)
    rule := fun _ => some (0, 40)
    goto := fun b _ => if b == 1 || b == 2 then some 83 else none }
  unless passes layered 2 do throw "rejected layered stack"
  if passes {layered with goto := fun b _ => if b == 1 then some 83 else none} 1 then
    throw "missed one incoming stack"
  if passes {layered with rule := fun _ => some (0, 42)} 2 then throw "popped the root"

private def depthCases : Except String Unit := do
  -- Classes 0 and 1 are ordinary, 2 is error, 3 EOF and 4 virtual.
  -- Two possible sources at the same rank count once. The longer chain
  -- on the error class cannot be triggered by an ordinary input.
  let t : Table := {
    entries := #[push 0 4 1, push 1 0 2, push 1 1 3,
      reduce 2 0 0, reduce 3 0 0, reduce 2 1 0, reduce 2 3 0,
      reduce 2 2 0, reduce 4 2 0, reduce 80 0 0]
    rule := fun _ => some (0, 0)
    goto := fun q _ => some (q + 2) }
  let r := Ranking.synthesize t 4
  -- Even a checked witness may assign an arbitrary rank off the graph.
  let extra := {r with top := fun a q => if q.1 == 80 then 999 else r.top a q}
  unless extra.checks t && !extra.active (80, 0) do throw "unexpected active predecessor"
  let d := extra.stackDepth t 2
  unless d.fixed == 4 && d.perToken == 2 && d.fits 10 24 && !d.fits 10 23 do
    throw "incorrect logical stack bound"
  let live := {t with entries := t.entries.push (push 3 1 80)}
  if extra.checks live then throw "ignored an unverified edge into a dead row"
  let cycle := {t with goto := fun q _ => some (if q == 80 then q else q + 2)}
  unless passes cycle 4 do throw "unreachable empty cycle changed progress"
  if passes {cycle with entries := live.entries} 4 then throw "reachable empty cycle"
  -- Two empty pushes with a unit replacement between them. All three
  -- sources have distinct positive ranks, but only two add frames.
  let replacement : Table := {
    entries := #[push 0 3 1, reduce 1 0 0, reduce 2 0 1, reduce 3 0 2]
    rule := fun id => some (id, if id == 1 then 1 else 0)
    goto := fun _ lhs => some (lhs + 2) }
  let high := {Ranking.reachability replacement 3 with top := fun _ q => 1000 * (4 - q.1)}
  unless high.checks replacement && (high.stackDepth replacement 1).perToken == 3 do
    throw "counted a unit replacement or a rank gap as extra stack frames"

/-- Probe the stack simulation directly, without any of the structural
    builder or fold checks. A forced unit is safe to skip on a miss only
    when the destination cannot act either. -/
private def stackCases : Except String Unit := do
  let row : Encoding.State := default
  let shift := fun a k => Encoding.Shift.mk (0, a) k false #[0, 0, 0]
  let go := fun k => Encoding.Goto.mk 0 k true #[0, 0, 0]
  let forced := {row with reductions := #[⟨(0, 1), #[0], false⟩]}
  let src : Encoding.Source := ⟨2, 1, 1, #[], #[(0, 1)]⟩
  let original := #[{row with shifts := #[shift 0 1], gotos := #[go 2]}, forced,
    {row with shifts := #[shift 1 3]}, row]
  let next := original.modify 0 fun r => {r with shifts := #[shift 0 2]}
  unless (shortcut src original next).check do throw "rejected a forced unit"
  for broken in [row, {forced with shifts := #[shift 1 3]},
      {forced with reductions := #[⟨(0, 1), #[0, 0], false⟩]}] do
    if (shortcut src (original.set! 1 broken) next).check then
      throw "bypassed a missing or competing reduction"
  -- The first explicit reduction can land on a redirected goto.
  let unit := {src with rules := #[(0, 1), (1, 1)]}
  let start := {row with shifts := #[shift 0 1], gotos := #[go 2, ⟨1, 3, true, #[0, 0, 0]⟩]}
  let units := #[start, forced, {row with reductions := #[⟨(0, 1), #[1], false⟩]},
    {row with shifts := #[shift 1 4]}, row]
  let redirect := units.set! 0 {start with gotos := start.gotos.set! 0 (go 3)}
  unless (shortcut unit units redirect).check do throw "rejected redirected goto"
  let broken := units.set! 0 {start with gotos := #[go 2]}
  if (shortcut unit broken redirect).check then throw "missing caller after redirected goto"
  let list := {src with rules := #[(0, 3)]}
  let plain := #[{row with shifts := #[shift 0 1], gotos := #[go 1]},
    {row with shifts := #[shift 1 2]}, {row with shifts := #[shift 0 3]}, forced]
  let folded := fun k => plain.set! 2 {row with shifts := #[⟨(0, 0), 1, false, #[3, 0, k]⟩]}
  unless (shortcut list plain (folded 1)).check do throw "rejecting a separated append"
  for pop in [0, 2] do
    if (shortcut list plain (folded pop)).check then throw "wrong separator pop"
  -- Keep arity and width valid but expose a second possible list frame.
  let extra := fun (rs : Array Encoding.State) =>
    (rs.modify 0 fun r => {r with shifts := r.shifts.push (shift 1 4)}).push
      {row with shifts := #[shift 1 2]}
  if (shortcut list (extra plain) (extra (folded 1))).check then throw "ambiguous append base"
  let badGoto := plain.modify 0 fun r => {r with gotos := #[go 2]}
  if (shortcut list badGoto (folded 1)).check then throw "wrong exposed list caller"
  -- At state 2 a width of 0 exposes state 2, not state 1. Even if two
  -- states get identical images, test the original stack first.
  let bad := control list (folded 0)
  let collision : Alignment := ⟨domain list (folded 0) bad, bad,
    {bad with lookup := fun _ _ => bad.lookup (2, 0) 0}, fun _ => (1, 0)⟩
  if collision.effect (2, 0) 0 .shift then throw "append through a coincident image"
  let good := control list (folded 1)
  let accepted := {collision with src := good, dst := {good with lookup := fun _ _ => good.lookup (2, 0) 0}}
  unless accepted.effect (2, 0) 0 .shift do throw "bad collision control"

-- Goldens pin which paths a grammar should have. The progress and prefix
-- theorems already quantify over all inputs, preview windows and limits.
private def runCase (p : Encoding.Payload) (t : Machine)
    (start : Nat) (input : List Nat) (count : Nat) : Except String (List Trace) := do
  let some c := initial p.source start input | throw "invalid framing"
  let some result := observe t (fun _ => 8) c 512 (count + 1) | throw "inconclusive golden"
  let all := result.getD []
  unless all.length == count && result.isSome == (count != 0) do
    throw s!"wrong path count at {start}/{input}: {repr all}"
  return all

private def ids (trace : Trace) := trace.filterMap fun
  | .reduce id => some id
  | .shift => none

private def choices (p : Encoding.Payload) (t : Machine) (depth : StackDepth) :
    Except String Unit := do
  -- Classes in literal order: a f p x y z. The second start consumes
  -- two ambiguous bits, or reduces Fail before trying x y y.
  unless (initial p.source 2 []).isNone do throw "accepted missing start"
  for offset in [:3] do
    unless (initial p.source 0 [p.source.terminals + offset]).isNone do
      throw "accepted error, EOF or virtual start as ordinary input"
  let px ← runCase p t 0 [2, 3] 4
  unless px.map ids == [[14, 1], [15, 2], [16, 3], [0]] do throw "delayed shift order"
  let eof ← runCase p t 0 [1] 3
  unless eof.map ids == [[6], [7], [8]] do throw "lost duplicate EOF derivation"
  let xx ← runCase p t 1 [3, 3] 4
  unless xx.map ids == [[11, 11, 9], [11, 12, 9], [12, 11, 9], [12, 12, 9]] do
    throw "nested checkpoints lost a sibling"
  let some c := initial p.source 1 [3, 3] | throw "bad nested start"
  let preview : Window := fun _ => 8
  -- Enough steps to find one result, too few to exhaust the tree.
  unless observe t preview c 20 0 == some (some []) &&
      observe t preview c 20 1 == some (some (xx.take 1)) &&
      (observe t preview c 20 5).isNone do throw "unexpected early stop"
  let fork := child t c .shift
  let fail := child t fork (.reduce 13)
  unless (order (moves t fork)).contains (.reduce 13) &&
      viable t 8 {fail with input := fail.input.take 1} &&
      !viable t 8 fail do throw "preview did not prune the dead alternative"
  let xyy ← runCase p t 1 [3, 4, 4] 1
  unless xyy.map ids == [[13, 10]] do throw "empty rule or preview"
  let some late := initial p.source 1 [3, 4, 4] | throw "bad late failure start"
  -- Pause immediately after the first x. The same suspended jobs must
  -- work for a different next class, a late failure and an immediate EOF.
  let before := [[], c.input.take 1, [], [3], []]
  let some short := initial p.source 1 [3] | throw "bad short input"
  let some (_, jobs) := Chunks.suspend t preview 64 [.visit {c with input := []}] before
    | throw "inconclusive suspension"
  let .visit active :: saved := jobs | throw "lost active branch at boundary"
  unless jobs.all (fun j => j.config.stack.length ≤ depth.bound 1) do
    throw "a suspended job exceeded the bound for one ordinary token"
  unless active.input.isEmpty && saved.any (fun j => match j with
      | .choose _ (some _) => true
      | _ => false) do throw "missing pending alternative"
  for (input, expected) in [(c, some xx), (late, some xyy), (short, none)] do
    let rest := input.input.drop 2 |>.map (fun a => [a])
    unless (before ++ rest).flatten == input.input &&
        Chunks.finish t preview jobs rest 512 5 == some expected &&
        Chunks.observe t (fun _ => 0) input (before ++ rest) 512 5 == some expected &&
        Chunks.observe t (fun _ => 1) input (before ++ rest) 512 5 == some expected do
      throw "resuming the common prefix lost an answer"
    let mut current := jobs
    for part in rest.dropLast do
      let some (_, next) := Chunks.suspend t preview 64 current [[], part, []]
        | throw "inconclusive second suspension"
      current := next
    unless Chunks.finish t preview current [rest.getLast?.getD []] 512 5 == some expected do
      throw "repeated suspension changed the EOF results"
  let _ ← runCase p t 0 [] 0
  for (token, rule, want) in [(5, 19, [2, 1]), (0, 22, [1, 2])] do
    let paths ← runCase p t 0 [token, token, token] 2
    let lengths := paths.map fun xs =>
      ((xs.takeWhile (· != .reduce rule)).filter (· == .shift)).length - 1
    unless lengths == want do throw s!"wrong run preference {repr paths}"

private def compact (p : Encoding.Payload) (rows : Program) : Except String Unit := do
  let t := machine p.source rows
  unless !p.steps.isEmpty && p.source.states.any (fun r =>
      r.shifts.any (fun s => s.fold == #[3, 2, 1])) do throw "expected chain and list append"
  -- A special symbol may have the same numeric payload as class zero.
  let changed := p.source.states.map fun state => {state with chain := state.chain.map fun c =>
    {c with steps := c.steps.modify 0 fun (_, push) => ((1, 0), push)}}
  match Encoding.logical {p with source := {p.source with states := changed}} with
  | .error "invalid chain terminal" => pure ()
  | _ => throw "accepted a chain containing error"
  -- Class zero is the comma. The first five letters cross a chain.
  let input := [1, 2, 3, 4, 5, 6, 0, 6, 7]
  let _ ← runCase p t 0 input 1
  let broken := rows.map fun row => row.map fun (a, cell) =>
    (a, {cell with edge := cell.edge.map fun e => {e with append := e.append.map fun _ => 0}})
  if let .ok () := checkProgress p.source broken then throw "wrong separator count"
  let _ ← runCase p t 0 [1, 2, 3, 4, 5, 6, 0, 7] 0
  let _ ← runCase p t 0 [1, 2, 4] 0

-- Isolate the new decoder from the preceding physical layout check.
private def expectMismatch (p : Encoding.Payload) (m : Encoding.Logical) : Except String Unit :=
  match DFS.check p m with
  | .error "DFS choices differ from logical actions" => pure ()
  | _ => throw "missed change to decoded DFS action"

private def corruptPacked (p : Encoding.Payload) (m : Encoding.Logical) : Except String Unit := do
  let some d := p.direct | throw "missing packed rows"
  let some i := d.folds.findIdx? (· == Encoding.packFold 3 2 1) | throw "missing packed append"
  for fold in [Encoding.packFold 3 2 0, Encoding.packFold 4 2 0] do
    let folds := d.folds.set! i fold
    expectMismatch {p with direct := some {d with folds}} m
  let some r := d.actions.findIdx? (·.2 >= 2147483648) | throw "missing packed reduction"
  for j in [0, r] do
    let (key, word) := d.actions[j]!
    let actions := d.actions.set! j (key, word + 1)
    expectMismatch {p with direct := some {d with actions}} m

private def corruptFolded (p : Encoding.Payload) (m : Encoding.Logical) : Except String Unit := do
  let some f := p.flat | throw "missing flat rows"
  let some i := f.folds.findIdx? (fun e => e[2]? == some (Encoding.packFold 3 2 1))
    | throw "missing flat append"
  let folds := f.folds.set! i (f.folds[i]!.set! 2 (Encoding.packFold 3 2 0))
  expectMismatch {p with flat := some {f with folds}} m
  let some j := f.terms.cells.findIdx? (fun a => a[1]? == some 2 && a[2]? == some i)
    | throw "missing flat append index"
  let some init := f.folds.findIdx? (fun e => e[2]? == some (Encoding.packFold 4 1 0))
    | throw "missing flat list initialization"
  let cells := f.terms.cells.set! j (f.terms.cells[j]!.set! 2 init)
  expectMismatch {p with flat := some {f with terms := {f.terms with cells}}} m

private def corrupt (p : Encoding.Payload) (m : Encoding.Logical) : Except String Unit := do
  let some flat := p.flat | throw "missing DFS rows"
  let cells := flat.terms.cells
  let some i := cells.findIdx? (fun a => a[1]? == some 5 && a.size == 7)
    | throw "missing multi-reduction conflict"
  let original := cells[i]!
  -- One end-to-end negative control per layout. EncodingTests mutates
  -- every reduction slot and preference through both local decoders.
  let terms := {flat.terms with cells := cells.set! i (original.swapIfInBounds 4 5)}
  expectMismatch {p with flat := some {flat with terms}} m
  let rows := p.source.states
  let root := rows[0]!
  for term in [root.shifts[0]!.term, (3, p.source.starts)] do
    let shifts := root.shifts.set! 1 {root.shifts[1]! with term}
    let states := rows.set! 0 {root with shifts}
    if validRoot {p.source with states} then throw "accepted invalid virtual start"
  let mutations : List (Encoding.Shift → Encoding.Shift) := [
    fun e => {e with dst := 0},
    fun e => {e with dst := rows.size},
    fun e => {e with fold := #[1, 0, 0]}]
  for mutate in mutations do
    let broken := rows.map fun r => {r with shifts := r.shifts.map fun e =>
      if e.term == (2, 0) then (mutate e) else e}
    if eofTargets broken then throw "accepted invalid EOF transition"

/-- Pin the graph projection across widening, quotienting and encoding.
    Mutate the image independently of the structural table checks. -/
private def sharing (doc : Array Json) (p : Encoding.Payload) (t : Machine) (planned : Bool) :
    Except String Unit := do
  let mut merge := none
  let mut compress := none
  for r in doc do
    if (← r.getArrVal? 0) == .str "table" then
      let w : Tables.Witness ← fromJson? (← r.getArrVal? 1)
      if w.pass == "Merge" then merge := some w
      if w.pass == "Compress" then compress := some w
  let some last := compress | throw "missing compression"
  let some w := merge | throw "missing merge"
  let m ← Lookahead.prepare p.source.rules w
  let changes := Lookahead.changes m
  unless !changes.isEmpty && changes.any (·.term.1 == 0) == planned do
    throw "unexpected widened lookaheads"
  let route := fun (c : Tables.Witness) =>
    Route.mk #[] w.input [] (some ⟨w, c, ⟨planned, #[], #[]⟩⟩)
  let logical ← Encoding.logical p
  let target := table p.source (reference logical)
  unless (route last).check p.source target do throw "broken stack simulation"
  let bad := {last with image := last.image.map fun _ => some (0, 0)}
  if (route bad).check p.source target then throw "accepted a collapsed state map"
  -- Real-token widening uses classes a b c d e x y z. Only the 'a'
  -- caller has three answers. The EOF fixture uses ! a b d x y z.
  let cases := if planned then
      [([0, 5, 7, 6, 3], 3), ([0, 5, 7, 6, 4], 0), ([1, 5], 1), ([2, 6, 4], 1), ([2, 6, 3], 0)]
    else [([0], 2), ([1, 4], 0), ([1, 4, 3], 1), ([2, 4], 1)]
  for (tokens, count) in cases do
    let observed ← runCase p t 0 tokens count
    if count == 3 then
      unless observed.map (fun path => (ids path).getLast?) == [some 0, some 4, some 5] do
        throw "reordered tied reductions across sharing"

-- The two callers reduce R on disjoint lookaheads. Their common core
-- after x carries the same veto on the merged s/t class. A swap changes both
-- the missing decision and the accepted language.
private def priority (doc : Array Json) (p : Encoding.Payload) (t : Machine)
    (reduceWins : Bool) : Except String Unit := do
  let get := fun (name : String) => do
    let some record := doc.find? (fun r => (r.getArrVal? 0).toOption == some (.str name))
      | throw s!"missing {name}"
    record.getArrVal? 1
  let header ← get "generator"
  let g : Values.Snapshot ← fromJson? (← header.getObjVal? "final")
  let policy : LR.Policy ← fromJson? (← header.getObjVal? "lr")
  let stages : Normalization.Trace ← fromJson? (← get "normalization")
  let early : Early.Evidence ← fromJson? (← get "early")
  let raw := early.raw
  let builder : LR.Builder := ⟨true, policy, stages, raw⟩
  let vs ← LR.assess builder
  let expected : LR.Veto := ⟨3, 9, if reduceWins then none else some 5⟩
  unless vs.eraseDups == [expected] do throw s!"wrong policy sites: {repr vs}"
  let check := fun cuts => Completeness.check g p.source raw (Completeness.synthesize g p.source raw cuts)
  unless check vs do throw "failed to account for the losing choice"
  if check [] || check [{expected with row := 2}] || check [{expected with column := 3}] then
    throw "unchecked winner"
  -- Original identities are a b p s t u v x y z. Do not use a
  -- representative class as the reference input for both operators.
  let first : Values.Snapshot ← fromJson? (← (← get "values").getArrVal? 0)
  let original ← Marked.reference first policy
  let control₀ := control original.s original.raw.states
  unless g.ir.owners[3]? == some 9 && g.ir.owners[4]? == some 9 &&
      first.ir.owners[3]? != first.ir.owners[4]? do throw "expected a merged operator class"
  let both : Nat → List Nat → Nat → Except String Unit := fun i word n => do
    let _ ← runCase p t i (Handles.ordinary g word) n
    let _ ← runCase {p with source := original.s} control₀ i (Handles.ordinary first word) n
    pure ()
  for (a, z) in [(0, 8), (1, 9)] do
    for op in [3, 4] do
      both 0 [a, 7, op, 5, z] reduceWins.toNat
      both 0 [a, 7, op, 6, z] (!reduceWins).toNat
  both 1 [2] 1
  both 1 [0, 7, 4, 5, 8] 0

  let act : Marked.Instance := ⟨g, p.source, raw, vs⟩
  let view := act.marked act.model
  unless act.verify view do throw "incorrect caller equations"
  if act.verify {view with starts := []} then throw "unchecked marked root"
  if !reduceWins then
    let empty := {act with vetoes := []}
    if act.verify (empty.marked empty.model) then throw "missing lookahead test"

  -- Erase just the precedence of A. The very same unfiltered grammar
  -- now has a valid, complete raw program which accepts both suffixes.
  -- Comparing only if the *target* resolved a conflict would miss it.
  let nts := g.ir.nts.map fun n =>
    if n.name == "A" then {n with rules := n.rules.map fun r => {r with prec := none}} else n
  let relaxed := {g with ir := {g.ir with nts}}
  unless Language.view g == Language.view relaxed do throw "changed the underlying grammar"
  unless Marked.compareInstances original act first.ir.nts.size stages.source.ir.nts.size == some true do
    throw "rejected the original conflict policy"
  let plain ← Marked.reference relaxed policy
  for endToken in [5, 6] do
    let word := Handles.ordinary relaxed [0, 7, 3, endToken, 8]
    let _ ← runCase p (control plain.s plain.raw.states) 0 word 1
  unless plain.raw.resolved.isEmpty && Handles.verify plain.g plain.s plain.raw do
    throw "expected both branches in the relaxed program"
  let b : LR.Builder := ⟨true, policy, ⟨relaxed, #[], none, none, relaxed, policy⟩, plain.raw⟩
  Marked.verify relaxed plain.g plain.s b
  match Marked.verify g plain.g plain.s b with
  | .error "unproven recognition after conflict resolution" => pure ()
  | _ => throw "accepted a lost priority decision"
  match Marked.verify relaxed g p.source builder with
  | .error "unproven recognition after conflict resolution" => pure ()
  | _ => throw "accepted a new priority decision"

-- No choices or target rows are supplied to the independent builder.
-- A too-small guard must fail before materializing the alternatives.
private def baseline (text : String) : Except String Unit := do
  let doc : Array (String × Json) ← fromJson? (← Json.parse text)
  let get := fun key => do
    let some (_, v) := doc.find? (·.1 == key) | throw s!"missing {key}"
    pure v
  let stages : Normalization.Trace ← fromJson? (← get "normalization")
  let early : Early.Evidence ← fromJson? (← get "early")
  let a := stages.source
  let #[trial] := stages.expanded | throw "expected one mandatory expansion"
  let some idx := Normalization.optionalCycle a.ir trial.rows | throw "missing optional cycle"
  let n := Normalization.expansionSize a.ir idx
  match Marked.reconstruct a stages.lr (some (n - 1)) with
  | .error msg =>
    unless msg.startsWith "reference optional expansion needs" do throw msg
  | _ => throw "size check skipped a required variant"
  let r ← Marked.reconstruct a stages.lr (some n)
  let ref := r.ref
  let some choices := stages.choices | throw "missing marker trials"
  let (_, vs) ← LR.build stages.lr a choices.plain.rules
  -- Contexts include all item sets, shifts, gotos, canonicalized
  -- reductions and resolved conflicts. Also compare exact veto addresses.
  unless ref.raw.rules == choices.plain.rules && Early.contexts ref.raw == choices.plain.rows &&
      vs == ref.vetoes do
    throw "reference disagrees with the pre-selection LR trial"
  if ref.raw.rules == early.raw.rules then throw "expected final markers to change the LR rules"
  let payload : Encoding.Payload ← fromJson? (← get "encoding")
  let _ ← Recovery.Table.load payload
  Marked.verify a stages.target payload.source ⟨false, stages.lr, stages, early.raw⟩

-- Every string of operators has a parse. Check the reduction order as
-- well as acceptance, choosing the last lowest-precedence operator as
-- the root under left associativity. Both levels merge two raw tokens.
private def operators (doc : Array Json) (p : Encoding.Payload) (t : Machine) :
    Except String Unit := do
  let some header := doc[1]? | throw "missing operator grammar"
  let some record := doc.find? (fun r => (r.getArrVal? 0).toOption == some (.str "early"))
    | throw "missing raw operator rows"
  let early : Early.Evidence ← fromJson? (← record.getArrVal? 1)
  let raw := control p.source early.raw.states
  let g : Values.Snapshot ← fromJson? (← (← header.getArrVal? 1).getObjVal? "final")
  unless g.ir.owners == #[0, 0, 1, 1, 2, 3] do throw "unexpected operator quotient"
  let pair := fun (a b : Nat) =>
    if a < b then [2, 2, 2, b, a] else [2, 2, a, 2, b]
  for i in [:4] do
    for j in [:4] do
      for k in [:4] do
        let a := i / 2
        let b := j / 2
        let c := k / 2
        let answer := if c ≤ a && c ≤ b then pair a b ++ [2, c]
          else if b ≤ a then [2, 2, a, 2, 2, c, b] else [2] ++ pair b c ++ [a]
        let word := Handles.ordinary g [4, i, 4, j, 4, k, 4]
        let original ← runCase p raw 0 word 1
        let traces ← runCase p t 0 word 1
        -- The forced S -> x reduction (2) is bypassed in the compact table.
        unless original.map ids == [answer] && traces.map ids == [answer.filter (· != 2)] do
          throw s!"wrong operator grouping at {i}/{j}/{k}: {repr (traces.map ids)}"

private inductive Fixture where
  | operators
  | priority (reduceWins : Bool)
  | conflicts (sparse : Bool)
  | lists (shared : Bool)
  | merge (planned : Bool)

private def test (text : String) (fixture : Fixture) : Except String Unit := do
  let doc ← (← Json.parse text).getArr?
  let some last := doc.back? | throw "empty certificate"
  let p : Encoding.Payload ← fromJson? (← last.getArrVal? 1)
  -- Check chain cursors and logical depth on the same decoded table.
  let (compiled, ranking) ← Recovery.Table.load p
  let depth := depthReport p.source compiled ranking
  let m ← Encoding.logical p
  let t := compiled.machine
  match fixture with
  | .operators => operators doc p t
  | .priority win => priority doc p t win
  | .conflicts sparse =>
    unless p.flat.map (·.sparse) == some sparse do throw "unexpected conflict layout"
    choices p t depth
    corrupt p m
  | .merge planned => sharing doc p t planned
  | .lists shared =>
    compact p (← decodeProgram p m)
    if shared then
      unless p.packing == "shared" do throw "expected shared packed rows"
      corruptPacked p m
    else corruptFolded p m

def main (args : List String) : IO Unit := do
  if let .error e := stackCases then throw (IO.userError e)
  if let .error e := progressCases then throw (IO.userError e)
  if let .error e := depthCases then throw (IO.userError e)
  let [dense, sparse, packed, folded, real, eof, shift, reduce, optional, ops] := args
    | throw (IO.userError "expected dense, sparse, packed, folded, merged, priority, optional and operator fixtures")
  if let .error e := baseline (← IO.FS.readFile optional) then throw (IO.userError e)
  let fixtures : List (String × Fixture) := [(dense, .conflicts false), (sparse, .conflicts true),
    (packed, .lists true), (folded, .lists false), (real, .merge true), (eof, .merge false),
    (shift, .priority false), (reduce, .priority true), (ops, .operators)]
  for (file, fixture) in fixtures do
    if let .error e := test (← IO.FS.readFile file) fixture then
      throw (IO.userError s!"{file}: {e}")
  IO.println "Checked ordered syntax paths, priorities and optional reconstruction on ten tables"
