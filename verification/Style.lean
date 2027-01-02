import Lean

/-! Check the syntax rules in STYLE.md using Lean's parser. Reading the
    unexpanded syntax keeps comments, quoted strings and generated tactics
    out of the check. The source files are never evaluated here. -/
open Lean

-- The third child of a bracketed binder holds the optional type. A default
-- value or a type annotation nested inside it cannot supply that type.
private def untyped (binder : Syntax) : Bool :=
  if binder.isIdent || binder.isOfKind ``Parser.Term.hole then true
  else if binder.isOfKind `Lean.Parser.Term.explicitBinder ||
      binder.isOfKind `Lean.Parser.Term.implicitBinder ||
      binder.isOfKind `Lean.Parser.Term.strictImplicitBinder then
    binder[2].getArgs.isEmpty
  else false

private def violation (map : FileMap) (parent : SyntaxNodeKind) (node : Syntax) :
    Option String := do
  if node.isOfKind ``Parser.Command.declSig || node.isOfKind ``Parser.Command.optDeclSig then
    if node[0].getArgs.any untyped then
      return "Give each declaration parameter a type."
  if node.isOfKind `Lean.Parser.Tactic.«tactic_<;>_» || node.isToken ";" then
    return "Put each proof step or do statement on its own line."
  if node.isOfKind `Lean.Parser.Tactic.first then
    return "Use explicit cases instead of choosing the first tactic that succeeds."
  if node.isOfKind ``Parser.Term.byTactic &&
      (parent == ``Parser.Command.declValSimple || parent == ``Parser.Term.letIdDecl) then
    let start := map.toPosition (← node.getPos?)
    let step := map.toPosition (← node[1].getPos?)
    if start.line == step.line then
      return "Start the proof on the line after 'by'."
  if node.isOfKind `Lean.Parser.Tactic.inductionAlt then
    let arrow := map.toPosition (← node[1][0].getPos?)
    let step := map.toPosition (← node[1][1].getPos?)
    if arrow.line == step.line then
      return "Start the case proof on the line after '=>'."
  none

private partial def inspect (map : FileMap) (parent : SyntaxNodeKind) (node : Syntax) :
    Array String := Id.run do
  let mut errors := #[]
  if let some reason := violation map parent node then
    let pos := map.toPosition (node.getPos?.getD 0)
    errors := errors.push s!"{pos.line}:{pos.column + 1}: {reason}"
  for child in node.getArgs do
    errors := errors ++ inspect map node.getKind child
  return errors

private def checkSource (env : Environment) (file text : String) : IO (Array String) := do
  let input := Parser.mkInputContext text file
  let (_, state, messages) ← Parser.parseHeader input
  let mut cursor := state
  let mut log := messages
  let mut errors := #[]
  repeat
    let (cmd, next, reports) := Parser.parseCommand input { env, options := {} } cursor log
    cursor := next
    log := reports
    if Parser.isTerminalCommand cmd then break
    errors := errors ++ inspect input.fileMap nullKind cmd
  for msg in log.toList do
    if msg.severity == .error then
      throw (IO.userError (← msg.toString))
  return errors

-- Exercise each rule separately, including lookalikes in data and comments.
run_cmd do
  let env ← getEnv
  let samples := #[
    "theorem a {x} : x = 1 := by\n  rfl",
    "def idNat n : Nat := n",
    "def b (x := 1) := x",
    "example : True := by\n  skip; trivial",
    "example : True := by\n  constructor <;> trivial",
    "def demo : IO Unit := do\n  IO.println 1; return ()",
    "example : True := by\n  first | trivial | assumption",
    "example : True := by trivial",
    "example : True := by\n  have h : True := by trivial\n  exact h",
    "example (n : Nat) : True := by\n  cases n with\n  | _ => trivial"]
  for sample in samples do
    let errors ← checkSource env "sample" sample
    unless errors.size == 1 do
      throwError "Expected one style error in {sample}, got {errors}"
  let valid := "def label (n : Nat := 0) := \"first | a; b\" -- by f <;> g\n" ++
    "example {a b : Nat} (h : a = b) : b = a := by\n  exact h.symm"
  let errors ← checkSource env "sample" valid
  unless errors.isEmpty do
    throwError "Unexpected style errors in {valid}, got {errors}"

run_cmd do
  let env ← getEnv
  let verification := System.FilePath.mk "."
  let generated := verification / "RustyLR" / "FrontendData.lean"
  for root in [verification, System.FilePath.mk "../research"] do
    let files ← root.walkDir fun dir => pure (dir.fileName != some ".lake" &&
      dir.fileName != some "target")
    for file in files do
      if file.extension != some "lean" then continue
      if file == generated then continue
      let errors ← checkSource env file.toString (← IO.FS.readFile file)
      for msg in errors do
        logError m!"{file}:{msg}"
