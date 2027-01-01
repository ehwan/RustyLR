import RustyLR.Stack

/- Run the same plan checker as the generator tests against each grammar
   and optimization mode. Replay.lean also exercises incoming unit edges. -/
open Lean RustyLR

structure Header where
  optimized : Bool
  final : Values.Snapshot
  used : Array Bool
  lr : LR.Policy
  deriving FromJson, ToJson

structure Case where
  path : String
  mode : String
  header : Header
  table : Array Encoding.State
  stack : SemanticStack.Report
  deriving FromJson, ToJson

def main : IO Unit := do
  let stdin ← IO.getStdin
  let mut cases := 0
  let mut entries := 0
  repeat
    let line ← stdin.getLine
    if line.isEmpty then break
    let raw ← IO.ofExcept (Json.parse line)
    let e : Case ← IO.ofExcept (fromJson? raw)
    unless toJson e == raw do throw (IO.userError s!"{e.path}: invalid evidence fields")
    let h := e.header
    unless h.optimized == (e.mode != "none") do throw (IO.userError s!"{e.path}: wrong mode")
    if let .error why := SemanticStack.verify h.final h.optimized h.used e.table e.stack then
      throw (IO.userError s!"{e.path} at {e.mode}: {why}")
    -- In particular, losing a list consumer used to leave every remaining
    -- read well typed and the corpus check still accepted the document.
    for entry in e.stack.entries, i in [:e.stack.entries.length] do
      let missing := {e.stack with entries := e.stack.entries.eraseIdx i}
      let .error why := SemanticStack.verify h.final h.optimized h.used e.table missing
        | throw (IO.userError s!"{e.path} at {e.mode}: accepted missing plan {entry.rule}")
      unless why == s!"missing stack plan {entry.rule}" ||
          why.startsWith s!"expected stack plan {entry.rule}, got " do
        throw (IO.userError s!"{e.path} at {e.mode}: unexpected rejection: {why}")
    entries := entries + e.stack.entries.length
    cases := cases + 1
  if entries == 0 then throw (IO.userError "no plans checked")
  IO.println s!"Checked {entries} plans in {cases} emissions and rejected every single omission"
