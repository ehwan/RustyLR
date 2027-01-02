import RustyLR.CountedPaths

open Lean RustyLR RustyLR.Path RustyLR.CountedPaths

/-- Exercise the internal boundaries with a retained two-digit field.
    A forged report alone would only test the final comparison. -/
def exercise (records : Generator.Records) : Except String Unit := do
  let i : Input := ⟨0, "u8", [49, 50, 59]⟩
  let s ← Path.load records i
  let some p := s.emission.counted | throw "expected counted plan"
  let tr ← Path.check s i ⟨1, 0, []⟩ 10000
  let root := i.root s.emission
  let outside ← next s p root 0 tr
  let c := outside.state
  let x ← next s p c outside.pos outside.rest
  let some v := x.segment.visit | throw "expected a field"
  let some f := p.fields[v.field]? | throw "missing field"
  let d := x.state
  let width := s.emission.payload.width
  let exit ← Counted.live p f.exit
  let word := fun row k => row * width + k
  let change := fun row k => {p with actions := p.actions.modify (word row k) (· + 1)}
  unless v.kept == some [0, 1] && v.rows == [f.early, f.openRow] && f.min == 2 &&
      f.key != v.look && Counted.verifyRows p width f do throw "wrong retained field"
  for (row, k) in [(x.segment.row, f.key), (f.early, f.key), (f.openRow, f.key),
      (exit, f.key), (f.early, v.look), (f.openRow, v.look), (exit, v.look)] do
    if Counted.verifyRows (change row k) width f then throw "accepted a damaged phase row"
  if Counted.verifyRows p width {f with min := 1} then
    throw "accepted distinct early and open rows for a minimum of one"
  if Counted.verifyRows p width {f with failedReturns := #[v.look]} then
    throw "accepted a failed return with a live exit action"
  let bad := {p with actions := p.actions.set! (word exit v.look) 0}
  for test in [field s p v.field 0 f c d, field s p v.field 1 f c {d with input := d.input.tail},
      field s p v.field 1 f c {d with stack := d.stack.tail}, field s bad v.field 1 f c d,
      field s p v.field 1 f {c with input := c.input.tail} d] do
    if test.toOption.isSome then throw "accepted a different handoff"
  if (ordinary s p root outside.state .shift 0).toOption.isSome then
    throw "accepted a missing exterior shift"
  unless x.segment.trace ++ x.rest == outside.rest && x.pos == 3 do throw "wrong expansion"

def main (files : List String) : IO Unit := do
  let [path] := files | throw (IO.userError "expected a counted certificate")
  let json ← IO.ofExcept (Json.parse (← IO.FS.readFile path))
  IO.ofExcept (exercise (← IO.ofExcept (Generator.decode json)))
