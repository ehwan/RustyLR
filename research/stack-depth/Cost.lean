import RustyLR.StackDepth

/-! Cost of deriving a bound after DFS checking. The input is the encoding
    from a separately verified file. Never use this benchmark as a verifier. -/
open Lean RustyLR RustyLR.DFS

private structure Sample where
  source : Encoding.Source
  t : Table
  r : Ranking
  gotos : Nat

private def readSample (data : String) : Except String Sample := do
  let records : Array (String × Json) ← fromJson? (← Json.parse data)
  let some ("encoding", raw) := records.back? | throw "missing encoding"
  let p : Encoding.Payload ← fromJson? raw
  let m ← Encoding.logical p
  Encoding.verifyLayout p m
  let rows ← DFS.check p m
  let t := table p.source rows
  let n := p.source.states.foldl (fun k row => k + row.gotos.size) 0
  let r := Ranking.synthesize t n
  unless r.checks t do throw "invalid ranking"
  return ⟨p.source, t, r, n⟩

-- Experimental alternative. Recompute just the predecessor relation
-- without the error class. Recheck the modified witness on those entries.
private def restrict (x : Sample) : StackDepth :=
  let a := x.source.terminals
  let t := {x.t with entries := x.t.entries.filter (·.term != a)}
  let r := {x.r with pred := (Ranking.reachability t x.gotos).pred}
  if r.checks t then r.stackDepth t a else ⟨0, 0⟩

private inductive Mode where
  | report
  | restricted
  | progress

-- Keep calls in the timed loop and use their answers.
@[noinline] private def sampleCost (mode : Mode) (x : Sample) (n : Nat) : Nat :=
  match mode with
  | .report => (depthReport x.source x.t x.r).bound n
  | .restricted => (restrict x).bound n
  | .progress => if (Ranking.synthesize x.t x.gotos).checks x.t then n + 1 else 0

private def median (mode : Mode) (x : Sample) (batch : Nat) : IO Nat := do
  let mut samples := #[]
  let mut total := 0
  for i in [:35] do
    let start ← IO.monoNanosNow
    for j in [:batch] do
      total := total + sampleCost mode x (i + j)
    let elapsed := (← IO.monoNanosNow) - start
    if i ≥ 5 then samples := samples.push elapsed
  if total == 0 then throw (IO.userError "no successful measurements")
  let times := samples.qsort (· < ·)
  return (times[14]! + times[15]!) / (2 * batch)

-- Stress many distinct marks on a single lookahead, without timing the
-- solver for a deliberately long chain. Both rankings are checked.
private def chain (n : Nat) (live : Bool) : IO Sample := do
  let t : Table := {
    entries := (Array.range n).map fun i =>
      ⟨(if live then i else i + 1, 0), 0, ⟨{rules := [0]}, none⟩⟩
    rule := fun _ => some (0, 0)
    goto := fun q _ => some (q + 1) }
  let r : Ranking := {
    pred := fun q => if live && q.1 > 0 then [(q.1 - 1, 0)] else []
    top := fun _ q => n + 1 - q.1
    edge := fun _ _ _ => 0 }
  unless r.checks t do throw (IO.userError "invalid synthetic ranking")
  return ⟨⟨1, 1, 1, #[], #[]⟩, t, r, n⟩

def main (paths : List String) : IO Unit := do
  IO.println "synthetic entries inactive_ns live_ns"
  for n in [64, 256, 1024, 4096] do
    let inactive ← median .report (← chain n false) (4096 / n)
    let live ← median .report (← chain n true) (4096 / n)
    IO.println s!"chain {n} {inactive} {live}"
  IO.println "file entries inactive maxRank fixed perToken restrictedRate report_ns restrict_ns progress_ns"
  for path in paths do
    let x ← IO.ofExcept (readSample (← IO.FS.readFile path))
    let m := x.t.entries.size
    let inactive := x.t.entries.filter fun e => !x.r.active e.src
    let high := x.t.entries.foldl (fun v e => max v (x.r.top e.term e.src)) 0
    let d := depthReport x.source x.t x.r
    let fast ← median .report x (max 1 (40000 / m))
    let slow ← median .restricted x (max 1 (1000 / m))
    let prog ← median .progress x (max 1 (500 / m))
    IO.println s!"{path} {m} {inactive.size} {high} {d.fixed} {d.perToken} {(restrict x).perToken} {fast} {slow} {prog}"
