import RustyLR.DFSTables

/-! Mutation tests over real emitted certificates. A missing optional section
    skips only its own mutations. Each file must have one valid encoding. -/

open Lean RustyLR

/-- Change a single existing scalar while keeping the JSON type intact.
    A star selects the first row with the remaining path. -/
private def mutate (value : Json) (path : List String) : Option Json := do
  match path with
  | ["clear"] => if value != .null then some .null else none
  | [] =>
    match value with
    | .bool b => return .bool (!b)
    | .num _ => return toJson ((← value.getNat?.toOption) + 1)
    | _ => none
  | key :: rest =>
    match value with
    | .obj obj =>
      let changed ← mutate (← obj.get? key) rest
      return .obj (obj.insert key changed)
    | .arr arr =>
      if key == "*" then
        for i in [:arr.size] do
          if let some item := mutate arr[i]! rest then return .arr (arr.set! i item)
        none
      else
        let i ← key.toNat?
        let item ← mutate (← arr[i]?) rest
        return .arr (arr.set! i item)
    | _ => none

private def paths := [
  "names.0", "lengths.0", "width", "ntWidth", "chains.0", "steps.0",
  "source.states.*.shifts.0.push", "source.states.*.reductions.0.rules.0",
  "direct.actions.0.1", "direct.gotos.0.1", "direct.folds.1",
  "flat.terms.cells.0.0", "flat.terms.cells.0.1", "flat.gotos.cells.0.0",
  "flat.terms.spans.0.2", "flat.terms.keys.0", "flat.ranks.1.0",
  "flat.folds.0.2", "defaults.0.0", "defaults.1.0",
  "flat.ranks.clear", "defaults.clear",
"flat.clear", "direct.clear", "continuation.clear", "continuation.count",
  "hasShiftBlock", "shiftBlock.clear", "shiftBlock.1", "shiftBlock.2"
]

/-- Exercise every occupied terminal cell without rerunning the entire
    verifier per scalar. Keep full-file mutations below for wiring and
    metadata. Flip the order and change each reduction independently. -/
private def mutations (cell : Encoding.Words) : Array Encoding.Words := Id.run do
  let mut changes := #[]
  let tag := cell[1]!
  if tag == 2 then return #[cell.set! 2 (cell[2]! + 65536)]
  if tag != 3 then changes := changes.push (cell.set! 2 (cell[2]! + 1))
  if tag == 4 || tag == 5 then changes := changes.push (cell.set! 1 (9 - tag))
  if tag >= 3 then
    let start := if tag == 3 then 2 else 4
    for i in [start:cell.size] do
      changes := changes.push (cell.set! i (cell[i]! + 1))
      changes := changes.push (cell.eraseIdx! i)
      if start < i && cell[i - 1]! != cell[i]! then
        changes := changes.push (cell.swapIfInBounds (i - 1) i)
        changes := changes.push (cell.set! i cell[i - 1]!)
  return changes

private def flatMutations (m : Encoding.Logical) (f : Encoding.Flat) : Except String Nat := do
  let mut count := 0
  let mut index := 0
  for row in m.terms do
    for (_, action) in row do
      let cell := f.terms.cells[index]!
      for bad in mutations cell do
        if Encoding.flatCell f.folds f.cap cell[0]! action bad ||
            DFS.flatPlan f.folds bad == some (DFS.referenceCell action) then
          throw s!"missed flat cell mutation {index}: {cell} to {bad}"
        count := count + 1
      index := index + 1
  index := 0
  for row in m.gotos do
    for (_, action) in row do
      let cell := f.gotos.cells[index]!
      -- Every goto has a slot, a destination and an independent push bit.
      for i in [0, 2, 3] do
        let bad := cell.set! i (cell[i]! ^^^ 1)
        if Encoding.flatCell f.folds f.cap cell[0]! action bad then
          throw s!"missed flat goto mutation {index}/{i}"
        count := count + 1
      index := index + 1
  return count

private def corruptPackedCell (slot word : Nat) (push : Bool) : Except String Nat := do
  -- The same verifier consumes action and goto pairs. Exercise omission,
  -- an incorrect slot, a destination or rule change and the push flag.
  let mut corrupt := [some (slot, word ^^^ 1)]
  if push then corrupt := some (slot, word ^^^ 32768) :: corrupt
  if word != 0 then corrupt := none :: some (slot + 1, word) :: corrupt
  else corrupt := some (slot, 0) :: corrupt
  for changed in corrupt do
    if Encoding.packedCell slot word changed then throw s!"missed packed change at {slot}"
  return corrupt.length

/-- Exercise the whole cursor and its final count, including empty streams
    and a spurious pair inserted in order at a real hole. -/
private def streamMutations (pairs : Array (Nat × Nat)) (width : Nat) :
    Array (Array (Nat × Nat)) := Id.run do
  let mut changes := #[pairs.push (width, 1)]
  if let some head := pairs[0]? then
    changes := (changes.push pairs.pop).push (#[head] ++ pairs)
  if pairs.size > 1 then changes := changes.push (pairs.swapIfInBounds 0 1)
  let mut hole := 0
  for (slot, _) in pairs do
    if slot != hole then break
    hole := hole + 1
  if hole < width then
    changes := changes.push (pairs.extract 0 hole ++ #[(hole, 1)] ++ pairs.extract hole pairs.size)
  return changes

/-- Separate packed tables route conflicts back to DFS with a zero word.
    Shared tables have only deterministic actions. Check both layouts. -/
private def directMutations (p : Encoding.Payload) (m : Encoding.Logical) (d : Encoding.Direct) :
    Except String Nat := do
  let mut count := 0
  for actions in streamMutations d.actions (m.terms.size * p.width) do
    if let .ok () := Encoding.checkDirect p m {d with actions} then
      throw "accepted malformed packed action stream"
    count := count + 1
  for gotos in streamMutations d.gotos (m.gotos.size * p.ntWidth) do
    if let .ok () := Encoding.checkDirect p m {d with gotos} then
      throw "accepted malformed packed goto stream"
    count := count + 1
  for row in m.terms, i in [:m.terms.size] do
    for (key, action) in row do
      let word ← Encoding.directWord p.source p.flat.isNone action
      let expected := match action with
        | .shift _ | .reduce #[_] => some (DFS.referenceCell action)
        | _ => none
      let slot := i * p.width + key
      let shift := match action with | .shift _ => true | _ => false
      count := count + (← corruptPackedCell slot word shift)
      let bad := if word == 0 then Encoding.reduceWord 0 0 0 else word ^^^ 1
      if DFS.directPlan d.folds word != expected || DFS.directPlan d.folds bad == expected then
        throw s!"invalid packed action or missed decoder mutation at {i}/{key}"
      if word == 0 then
        if Encoding.packedCell slot word (some (slot, bad)) then throw "missed packed fallback"
        count := count + 1
  for row in m.gotos, i in [:m.gotos.size] do
    for (key, action) in row do
      let .goto e := action | throw "unexpected nonterminal action"
      let word := Encoding.target e.dst e.push
      count := count + (← corruptPackedCell (i * p.ntWidth + key) word true)
  return count

private def testRecord (p : Json) : Except String Nat := do
  let payload : Encoding.Payload ← fromJson? p
  let m ← Encoding.logical payload
  Encoding.verifyLayout payload m
  let mut count := 0
  if let some f := payload.flat then count := count + (← flatMutations m f)
  if let some d := payload.direct then count := count + (← directMutations payload m d)
  for key in paths do
    if let some changed := mutate p (key.splitOn ".") then
      if let .ok () := checkEncoding changed then throw s!"accepted mutation of {key}"
      count := count + 1
  return count

private def testFile (text : String) : Except String Nat := do
  let records ← (← Json.parse text).getArr?
  let encodings := records.filter (fun recd => (recd.getArrVal? 0).toOption == some (.str "encoding"))
  let #[record] := encodings | throw "expected exactly one encoding record"
  testRecord (← record.getArrVal? 1)

def main (files : List String) : IO Unit := do
  if files.isEmpty then throw (IO.userError "provide at least one certificate")
  let mut count := 0
  for path in files do
    match testFile (← IO.FS.readFile path) with
    | .ok n => count := count + n
    | .error err => throw (IO.userError s!"{path}: {err}")
  IO.println s!"Checked {files.length} encodings and rejected {count} mutations"
