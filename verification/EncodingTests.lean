import RustyLR.Encoding

/-! Mutation tests over real emitted certificates. A missing optional section
    skips only its own mutations. Each file must have one valid encoding. -/

open Lean RustyLR

/-- Change a single existing scalar while keeping the JSON type intact.
    A star selects the first row with the remaining path. -/
private def mutate (value : Json) (path : List String) : Option Json := do
  match path with
  | ["clear"] => if value != .null then some .null else none
  | ["swap"] =>
    match value.getNat? with
    | .ok 4 => some (toJson 5)
    | .ok 5 => some (toJson 4)
    | _ => none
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
  "flat.terms.cells.0.0", "flat.terms.cells.0.1", "flat.gotos.cells.0.3",
  "flat.terms.spans.0.2", "flat.terms.keys.0", "flat.ranks.1.0",
  "flat.folds.0.2", "defaults.0.0", "defaults.1.0",
  "flat.terms.cells.*.1.swap", "flat.ranks.clear", "defaults.clear",
  "flat.clear", "direct.clear", "continuation.clear", "continuation.count",
  "hasShiftBlock", "shiftBlock.clear", "shiftBlock.1", "shiftBlock.2"
]

private def testRecord (p : Json) : Except String Nat := do
  checkEncoding p
  let mut count := 0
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
