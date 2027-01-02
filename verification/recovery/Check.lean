import Lean
import RustyLR.RecoverySnapshot

/-! Replay Rust recovery fixtures in the Lean model. Compare stack
    boundaries, buffered alternatives and recovery gates, then check
    that corrupted fixtures and unsafe merges are rejected. -/
open Lean RustyLR RustyLR.Lookahead RustyLR.Recovery

structure Case where
  input : String
  word : List Nat
  recovered : List Bool
  stacks : Array Stack
  gates : List Checkpoint.Gate
  steps : List Checkpoint.Step
  deriving FromJson

structure Fixture where
  name : String
  payload : Encoding.Payload
  bad : Option Nat
  enabled : Bool
  merge : Option Tables.Witness
  cases : Array Case
  samples : Array (List Nat × Checkpoint.Snapshot)
  deriving FromJson

def Fixture.source (f : Fixture) := f.payload.source

def model (src : Encoding.Source) : Except String Model := do
  let _ ← Tables.expand src.states false
  for row in src.states do
    unless row.gotos.all (·.fold == #[0, 0, 0]) &&
        row.reductions.all (fun d => d.rules.all (· < src.rules.size)) do
      throw "unsupported fold or invalid production"
  return Lookahead.ordinary src.rules src.states

abbrev Boundary := Encoding.Symbol → List Stack → Option (List Outcome)
abbrev Trace := Array (List Outcome)

def symbols (word : List Nat) := (3, 0) :: (word.map (0, ·) ++ [eof])

/-- Materialize all surviving occurrences to compare token boundaries.
    Each iteration advances through one input symbol, including a single EOF. -/
def walk (step : Boundary) (word : List Nat) : Option Trace := do
  let mut stacks := [[0]]
  let mut trace := #[]
  for t in symbols word do
    let out ← step t stacks
    trace := trace.push out
    stacks := out.map Prod.snd
  return trace

def actions (m : Model) (f : Fixture) : Execute :=
  execute m fun _ r => !r.1.any (fun i => some (m.meta i).1 == f.bad)

def run (m : Model) (wide : Bool) (f : Fixture) : Boundary :=
  advance (plans m wide 32) (actions m f) f.enabled

/-- Feed the pending alternatives into the next step, even though for the
    test we also observe their full denotation at each boundary. -/
def lazyWalk (p : Probe) (act : Execute) (enabled : Bool) (word : List Nat) : Option Trace := do
  let mut pending := Pending.one (Move.normal, [0])
  let mut trace := #[]
  for t in symbols word do
    pending := replay p act enabled [t] pending
    trace := trace.push (← pending.drain)
  return trace

def count (trace : Trace) := (trace.back?.getD []).length

-- An ordinary shift suppresses recovery for the entire frontier. After
-- a recovery boundary all remaining occurrences descend from that boundary.
-- These fixtures expose the recovery in the start result whenever it occurs.
def recovered (trace : Trace) : List Bool :=
  let used := trace.any (fun xs => xs.any (·.1 != .normal))
  List.replicate (count trace) used

/-- Give the added reduction on 'e' a live continuation in both tables.
    The state map still works, so the rejection must come after prepare. -/
def unsafeMerge (m : Model) (w : Tables.Witness) (f : Fixture) (path : Trace)
    (word : List Nat) : Except String Unit := do
  let some [(_, q :: _)] := path[1]? | throw "missing stack after a"
  let some nt := f.bad | throw "missing Bad"
  let some i := m.go q nt | throw "missing goto on Bad"
  let some (j, 0) := w.image[i]?.join | throw "missing caller map"
  let some t := word.getLast? | throw "missing lookahead"
  let widen := fun (row : Encoding.State) =>
    { row with shifts := row.shifts.push { row.shifts[0]! with term := (0, t) } }
  let forged := { w with input := w.input.modify i widen, output := w.output.modify j widen }
  let changed ← Lookahead.prepare m.rules forged
  let some before := walk (run changed false f) word | throw "incomplete control"
  let some after := walk (run changed true f) word | throw "incomplete mutation"
  unless count before == 1 && count after == 0 do
    throw "unsafe merge was not distinguished"
  let .error "unproven lookahead merge" := Lookahead.check m.rules forged
    | throw "expected the closure check to reject the new shift"

/-- This fixture has no compressed chains after the quotient. Compare the
    entire trace with the emitted rows after translating every stack frame. -/
def translate (w : Tables.Witness) (trace : Trace) : Option Trace :=
  trace.mapM fun outcomes => outcomes.mapM fun (move, s) => do
    let next ← s.mapM fun q => do
      let (dst, 0) ← w.image[q]?.join | none
      return dst
    return (move, next)

def compareMerge (f : Fixture) (w : Tables.Witness) (m : Model)
    (input : String) (word : List Nat) (emitted : Trace) : Except String Unit := do
  let some a := walk (run m false f) word | throw s!"incomplete original walk on {input}"
  let some b := lazyWalk (plans m true 32) (actions m f) f.enabled word
    | throw s!"incomplete extended walk on {input}"
  unless a == b && translate w b == some emitted do throw s!"changed path on {input}"
  if input == "axxxe" then
    unless (b[5]?.getD []).map Prod.fst == [.retry 3] do throw "lost original stack"
    -- With one level of search, only the original row gives an answer.
    let ss := (a[4]?.getD []).map Prod.snd
    let some t := word.getLast? | throw "missing e"
    let some (.panic _) := choose (plans m false 1) true (0, t) ss | throw "expected original miss"
    let none := choose (plans m true 1) true (0, t) ss | throw "cutoff mistaken for a decision"
    unsafeMerge m w f a word

-- A wrong policy must give a concrete different answer, not time out.
def wrong (step : Boundary) (word : List Nat) (expected : Nat) : Except String Unit := do
  let some path := walk step word | throw "incomplete counterexample"
  unless count path == expected do throw s!"expected counterexample with {expected} results"

inductive Expected where
  | viable
  | blocked
  | panic (count : Nat)
  deriving BEq, Repr

-- An empty result can hide a wrong decision. Inspect the gate itself at
-- these zero-based input positions, before attempting the error actions.
def gates (f : Fixture) (p : Probe) (act : Execute) : Except String Unit := do
  let tests : List (String × Nat × Expected) := match f.name with
    | "widened" => [("axxxe", 4, .panic 1), ("axxxd", 4, .viable)]
    | "survivor" => [("aby", 2, .viable), ("ab?y", 2, .panic 2), ("abxy", 3, .panic 1)]
    | "mixed" => [("aby", 2, .viable), ("abxy", 3, .panic 1)]
    | "nearest" => [("pq!", 2, .panic 1)]
    | "reject" => [("p;", 1, .panic 1), ("q;x", 1, .panic 1)]
    | "nested" => [("ab?;", 2, .panic 2), ("ab?xyx", 4, .panic 2)]
    | "selective" => [("ab?;", 2, .panic 3)]
    | "end" => [("a", 1, .blocked)]
    | "optional" => [("!;", 1, .panic 1)]
    | "split" => [("!;", 1, .panic 2)]
    | "late" => [("ab;", 2, .panic 4)]
    | "chain" => [("pxxx?;;;", 4, .panic 2), ("pxxxxxy", 5, .viable)]
    | "fold" => [("px,x,x,x,x,x,x,x?;", 16, .panic 2)]
    | _ => []
  for (input, i, expected) in tests do
    let some c := f.cases.find? (·.input == input) | throw s!"missing {f.name}/{input}"
    let ts := symbols c.word
    let some t := ts[i + 1]? | throw "missing lookahead"
    let jobs := replay p act f.enabled (ts.take (i + 1)) (.one (.normal, [0]))
    let some d := observe (inspect p f.enabled t [] (jobs.map Prod.snd))
      | throw s!"unfinished decision on {f.name}/{input}"
    let got : Expected ← match d with
      | .ordinary rs => pure (if rs.isEmpty then .blocked else .viable)
      | .panic ss => do
        unless (jobs.map Prod.snd).drain == some ss do throw "changed candidates"
        pure (.panic ss.length)
    unless got == expected do throw s!"{f.name}/{input} at {i}: {repr got}, expected {repr expected}"

def counterexamples (f : Fixture) (m : Model) (input : String)
    (word : List Nat) (path : Trace) : Except String Unit := do
  let p := plans m false 32
  let act := actions m f
  let step := run m false f
  match f.name, input with
  | "survivor", "aby" =>
    wrong (fun t ss => collect (fun s => step t [s]) ss) word 2
    -- Make the suffix inconclusive. The first result must still be
    -- available immediately, and draining the rest must report the cutoff.
    let some [(_, a), (_, b)] := path[2]? | throw "missing competing branches"
    let some y := word.getLast? | throw "missing y"
    let jobs := Pending.next a (fun _ => .next b (fun _ => .cutoff))
    let .next first more := scan p act true (0, y) jobs | throw "forced unvisited suffix"
    unless path[3]? == some [first] do throw "wrong first shift"
    let .cutoff := more () | throw "lost incomplete suffix"
  | "survivor", "ab?y" =>
    wrong (fun t ss => step t ss.eraseDups) word 1
    wrong (advance p act false) word 0
  | "survivor", "abxy" | "mixed", "abxy" =>
    let some [_, (_, old)] := path[2]? | throw "missing split"
    let some [(_, now)] := path[3]? | throw "missing survivor"
    let some x := word[2]? | throw "missing x"
    let some oldPlans := p (0, x) old | throw "incomplete replay of x"
    unless oldPlans.isEmpty == (f.name == "survivor") && (oldPlans.filterMap (act (0, x))).isEmpty do
      throw "expected a buffered syntax miss in survivor and an action rejection in mixed"
    let some y := word.getLast? | throw "missing y"
    let some (.ordinary []) := choose p true (0, y) []
      | throw "a frontier with no current attempts cannot panic"
    let some good := step (0, y) [now] | throw "incomplete replay"
    let stale := [now, old]
    let some bad := step (0, y) stale | throw "incomplete replay mutation"
    let some extra := collect (recover p act (0, y)) stale | throw "incomplete candidate mutation"
    -- Stale B can process y normally in survivor. In mixed it has a
    -- rejecting plan on y that would suppress the only valid recovery.
    let some badEnd := step eof (bad.map Prod.snd) | throw "incomplete stale EOF"
    let some extraEnd := step eof (extra.map Prod.snd) | throw "incomplete duplicate EOF"
    let staleMoves := if f.name == "survivor" then [Move.normal] else []
    unless good.map Prod.fst == [.retry 3] && bad.map Prod.fst == staleMoves &&
        badEnd.length == staleMoves.length && extraEnd.length == 2 do
      throw s!"stale stack was not distinguished: {repr (good, bad, extra)}"
  | "mixed", "aby" | "reject", "p;" | "reject", "q;x" =>
    -- Incorrectly discard rejecting plans before deciding syntactic viability.
    let filtered := fun t s => (p t s).map (·.filter fun r => (act t r).isSome)
    wrong (advance filtered act true) word (if f.name == "mixed" then 2 else 1)
  | "nearest", "pq!" =>
    -- Incorrectly consider only direct shifts, missing the empty Gap reduction.
    let direct := fun t s => if t == errorToken then (p t s).map (·.filter (·.1.isEmpty))
                            else p t s
    wrong (advance direct act true) word 1
  | "end", "a" =>
    wrong (fun t ss => if t == eof then do
      let inserted ← step errorToken ss
      step eof (inserted.map Prod.snd)
      else step t ss) word 1
  | _, _ => pure ()

abbrev Samples := Std.HashMap (List Nat) Checkpoint.Snapshot

-- Drive the comparison from the actual stored alternatives, including
-- a last failed feed or EOF. The prefix trace is a separate cross-check.
def checkGates (f : Fixture) (e : Checkpoint.Env) (samples : Samples) (c : Case)
    (path : Trace) : Except String Unit := do
  let mut log := []
  for i in [:c.stacks.size] do
    let some s := samples[c.word.take i]? | throw s!"missing snapshot on {f.name}/{c.input} at {i}"
    let some before := path[i]? | throw "missing pre-token boundary"
    let observed := s.observed e
    unless observed == before.map Prod.snd do throw s!"wrong frontier on {f.name}/{c.input} at {i}"
    let sym := DFS.symbol f.source (c.word[i]?.getD (f.source.terminals + 1))
    let some events := Checkpoint.gate e f.enabled s.next sym observed
      | throw "incomplete recovery gate"
    log := log ++ events
  unless log == c.gates do
    throw s!"gate mismatch on {c.input}, expected {repr log}, got {repr c.gates}"

private def mustReject (label : String) (test : Except String Unit) : Except String Unit :=
  match test with
  | .error _ => .ok ()
  | .ok _ => .error s!"accepted corrupted {label}"

-- Change one field of an already accepted observation in memory. These
-- cases also fail if a future optimization removes the relevant conflict,
-- shared split, covered error span or intermediate chain position.
def corruptions (f : Fixture) (e : Checkpoint.Env) (g : DFS.Ranking) (samples : Samples) :
    Except String Unit := do
  let input := match f.name with
    | "late" => "ab" | "chain" => "pxxx?;;;" | "split" => "t&!"
    | "survivor" => "ab?y" | "nested" => "ab?x" | "reject" => "p;" | "selective" => "ab?;"
    | _ => ""
  if input.isEmpty then return
  let some c := f.cases.find? (·.input == input) | throw s!"missing {f.name}/{input}"
  let atPrefix := fun n => samples[c.word.take n]?
  let test := fun n => Checkpoint.checkBoundary f.source e g f.enabled (c.word.take n)
  match f.name with
  | "late" =>
    let [first, second, third, lastShift] := c.steps | throw "missing live conflict or delayed shift"
    unless first.position == 1 && first.event.index == 1 && !first.after.isEmpty do
      throw "missing remaining siblings after rejection"
    -- Each pop remains valid in isolation. The complete log must also
    -- account for the work left behind by every earlier pop.
    let scheduled := Checkpoint.schedule e 0 []
    if scheduled [first, third, lastShift] then throw "accepted skipped live sibling"
    if scheduled [first, second, third] then throw "accepted truncated live log"
    let back := {third with position := 1}
    unless Checkpoint.checkStep f.source e g c.word back do throw "missing legal isolated pop"
    if scheduled [first, second, back, lastShift] then throw "accepted backward driver position"
    if Checkpoint.checkStep f.source e g c.word {first with after := []} then
      throw "accepted lost siblings"
    let some a := f.cases.find? (·.input == "a") | throw "missing EOF case"
    let [last] := a.steps | throw "missing EOF resume"
    unless last.position == 1 && last.event.index == 1 do throw "wrong EOF index"
    let [saved] := last.before | throw "missing EOF checkpoint"
    let top :: parent :: rest := saved.path | throw "missing buried segment"
    let damaged := {saved with path := top :: {parent with offset := parent.offset + 1} :: rest}
    if Checkpoint.checkStep f.source e g a.word {last with before := [damaged]} then
      throw "accepted invalid buried cursor"
    if Checkpoint.checkStep f.source e g a.word {last with event := {last.event with last := false}} then
      throw "accepted retained EOF checkpoint"
    -- The pop itself is coherent, but its reductions belong to 'b', not EOF.
    if Checkpoint.checkStep f.source e g a.word first then throw "accepted wrong lookahead"
    let flip := fun x : Checkpoint.Saved =>
      {x with shift := x.shift.map fun v => (v.1, !v.2)}
    let changed := {first with before := first.before.map flip, after := first.after.map flip}
    unless changed.matchesPop do throw "missing coherent shift mutation"
    if Checkpoint.checkStep f.source e g c.word changed then throw "accepted wrong shift storage"
    let some s := atPrefix 2 | throw "missing delayed shift"
    let [cp] := s.saved | throw "expected one conflict"
    let a :: b :: [shift] := s.resumed | throw "expected two reductions and a shift"
    unless cp.rules.length == 2 && shift.shift.isSome do throw "missing delayed shift"
    mustReject "reverse storage" (test 2 {s with saved := [{cp with rules := cp.rules.reverse}]})
    mustReject "resume order" (test 2 {s with resumed := [b, a, shift]})
    mustReject "early reuse" (test 2 {s with resumed := [a, {b with last := true}, shift]})
    mustReject "leaked pin" (test 2 {s with resumed := [a, b, {shift with pins := 1}]})
    mustReject "buffer index" (test 2 {s with start := s.start + 1})
    mustReject "replay order" (test 2 {s with alternatives := s.alternatives.reverse})
  | "chain" =>
    let some s := atPrefix 4 | throw "missing chain"
    let a :: tail := s.active | throw "missing active segment"
    let some cut := s.cut | throw "missing chain unwind"
    unless a.offset > 0 && cut.routes.length > 1 do throw "missing chain conflict"
    mustReject "chain cursor" (test 4 {s with active := {a with offset := 0} :: tail})
    mustReject "unwind distance" (test 4 {s with cut := some {cut with popped := cut.popped - 1}})
    mustReject "error routes" (test 4 {s with cut := some {cut with routes := cut.routes.reverse}})
    let some u := atPrefix 5 | throw "missing covered error"
    let err :: rs := u.resumed | throw "missing error action"
    unless err.kind == .error && err.span == some ⟨some (0, 4)⟩ do throw "missing saved error span"
    mustReject "error span" (test 5 {u with resumed := {err with span := none} :: rs})
    let some live := c.steps.find? (·.event.kind == .error) | throw "missing live error"
    unless live.event.span == some ⟨none⟩ do throw "missing live coverage"
    let insertion := {live with event := {live.event with span := none}}
    if Checkpoint.checkStep f.source e g c.word insertion then throw "accepted lost coverage"
    mustReject "duplicate alternative" (test 5 {u with alternatives := u.alternatives.eraseDups})
  | "split" =>
    let some s := atPrefix 3 | throw "missing shared prefix"
    let some cut := s.cut | throw "missing shared unwind"
    let (node :: parent :: rest) :: ps := cut.saved | throw "missing split"
    unless node.id == cut.node && !node.states.isEmpty && parent.states.length == cut.keep do
      throw "expected a retained prefix and a nonempty suffix"
    let lost := {cut with saved := ({node with states := []} :: parent :: rest) :: ps}
    mustReject "shared suffix" (test 3 {s with cut := some lost})
    -- Same raw frames and cursor, but the old node never acquired the new parent.
    let stale := {cut with saved := s.saved.map Checkpoint.Saved.path}
    mustReject "unsplit alias" (test 3 {s with cut := some stale})
  | "nested" =>
    let some s := atPrefix 4 | throw "missing nested replay"
    mustReject "cross-kind ordering" (test 4 {s with saved := s.saved.reverse})
    let some pair := c.steps.find? (·.before.length == 2) | throw "missing sibling paths"
    let [left, right] := pair.before | throw "missing nested checkpoint"
    let top :: parent :: rest := right.path | throw "missing shared parent"
    let a :: b :: rs := top.states | throw "missing local frames"
    -- Move a frame across one parent link only. Both flat stacks, live
    -- offsets, reference counts and the returned action remain unchanged.
    let changed := {right with path := {top with states := b :: rs} ::
      {parent with states := parent.states ++ [a]} :: rest}
    let forged := {pair with before := [left, changed]}
    unless forged.matchesPop && Checkpoint.physical right.path == Checkpoint.physical changed.path do
      throw "missing coherent alias mutation"
    if Checkpoint.checkStep f.source e g c.word forged then throw "accepted inconsistent alias"
  | "selective" =>
    let current := c.steps.filter (fun s => s.position == s.event.index)
    unless current.map (·.event.kind) == [.panic, .error] do throw "missing same-token recovery"
  | _ =>
    let some path := walk (advance e.probe e.act f.enabled) c.word | throw "missing gate trace"
    let [(i, ss)] := c.gates | throw "expected a single panic"
    let changed := if f.name == "reject" then [] else [(i, ss.tail)]
    mustReject "gate candidates" (checkGates f e samples {c with gates := changed} path)

structure Counts where
  inputs : Nat := 0
  splits : Nat := 0
  stacks : Nat := 0
  entries : Nat := 0
  boundaries : Nat := 0
  resumes : Nat := 0
  alternatives : Nat := 0
  live : Nat := 0

def check (fixtures : Array Fixture) : Except String Counts := do
  let names := #["chain", "end", "fold", "late", "mixed", "nearest", "nested", "optional", "reject",
    "selective", "split", "survivor", "widened"]
  unless (fixtures.map Fixture.name).qsort (· < ·) == names do throw "missing or duplicate fixture"
  let mut totals : Counts := {}
  for f in fixtures do
    unless f.source.starts == 1 && f.merge.isSome == (f.name == "widened") &&
        f.source.states.any (fun row => row.shifts.any (·.append == some 1)) == (f.name == "fold") &&
        (f.name != "fold" || f.payload.flat.any (·.sparse)) &&
        f.source.states.any (·.chain.isSome) == (f.name == "chain") do
      throw s!"unexpected starts, layout, compression or merge evidence for {f.name}"
    let (table, ranking) ← Recovery.Table.load f.payload
    let g := Recovery.Table.graph f.source ranking
    let allow : Permit := fun _ r => !r.1.any (fun i => (f.source.rules[i]?).map Prod.fst == f.bad)
    let e := Checkpoint.environment f.source table 31 allow
    gates f e.probe e.act
    let ordinary ← if f.name == "chain" then pure none else some <$> model f.source
    let merged ← f.merge.mapM fun w => do
      unless w.output == f.source.states do throw "expected the uncompressed quotient"
      Lookahead.check f.source.rules w
      return (w, ← Lookahead.prepare f.source.rules w)
    let mut seen : Std.HashSet (List Nat) := {}
    let mut required : Std.HashSet (List Nat) := {}
    let samples : Samples := .ofList f.samples.toList
    for c in f.cases do
      let ⟨input, word, want, active, events, steps⟩ := c
      unless word.all (· < f.source.terminals) && input.length == word.length do
        throw s!"invalid class sequence on {f.name}/{input}"
      if word.length <= 4 then seen := seen.insert word
      let some path := walk (advance e.probe e.act f.enabled) word
        | throw s!"incomplete DFS walk on {f.name}/{input}"
      let some delayed := lazyWalk e.probe e.act f.enabled word
        | throw s!"incomplete replay on {f.name}/{input}"
      unless path == delayed do throw s!"different checkpoint results on {f.name}/{input}"
      checkGates f e samples c path
      for step in steps do
        unless Checkpoint.checkStep f.source e g word step do
          throw s!"bad resume on {f.name}/{input} at {step.position} for {repr step.event}"
      unless Checkpoint.schedule e 0 [] steps do
        throw s!"lost or reordered suspended work on {f.name}/{input}"
      -- The logical DFS stack retains the source of the virtual shift.
      let actual := path.pop.filterMap fun xs => xs.head?.map fun x => (Checkpoint.frames x.2).1
      unless actual == active do
        throw s!"active stack mismatch on {f.name}/{input}: {repr (actual, active)}"
      for i in [:active.size] do required := required.insert (word.take i)
      unless recovered path == want do
        throw s!"{f.name}/{input} expected {want}, got {recovered path} in {repr path}"
      if let some m := ordinary then
        let some plain := walk (run m false f) word | throw s!"incomplete walk on {f.name}/{input}"
        let mapped := plain.map fun xs => xs.map fun (move, s) => (move, s.map fun q => Storage.pack (q, 0))
        unless mapped == path do throw s!"logical plan/decoded DFS mismatch on {f.name}/{input}"
        if let some (w, original) := merged then compareMerge f w original input word plain
        counterexamples f m input word plain
      totals := {totals with
        inputs := totals.inputs + 1
        splits := totals.splits + word.length + 1
        stacks := totals.stacks + active.size
        entries := totals.entries + events.length
        live := totals.live + steps.length}
    unless seen.size == ((List.range 5).map (f.source.terminals ^ ·)).sum do
      throw s!"incomplete short-word coverage for {f.name}"
    for (word, s) in f.samples do
      unless required.contains word do throw s!"unexpected or duplicate sample on {f.name}/{word}"
      required := required.erase word
      if let .error err := Checkpoint.checkBoundary f.source e g f.enabled word s then
        throw s!"{f.name}/{word}: {err}"
      totals := {totals with
        boundaries := totals.boundaries + 1
        resumes := totals.resumes + s.resumed.length
        alternatives := totals.alternatives + s.alternatives.length}
    unless required.isEmpty do throw s!"missing Rust checkpoints for {f.name}"
    corruptions f e g samples
  return totals

def main (args : List String) : IO UInt32 := do
  let [file] := args | throw (IO.userError "expected a fixture file")
  let text ← IO.FS.readFile file
  match (do check (← fromJson? (← Json.parse text))) with
  | .ok ⟨n, cuts, stacks, entries, boundaries, resumes, alternatives, live⟩ =>
    IO.println s!"Compared {n} inputs across {cuts} Rust splits, {stacks} active stacks and {entries} recovery gates"
    IO.println s!"Checked {boundaries} distinct boundaries, {resumes} resumes and {alternatives} buffered alternatives"
    IO.println s!"Checked {live} live resumes on unsplit inputs including EOF"
    return 0
  | .error e =>
    IO.eprintln e
    return 1
