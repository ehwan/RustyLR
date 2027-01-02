import RustyLR.Uniqueness
import RustyLR.Enumeration
import RustyLR.ActionTotality
import RustyLR.OrderedComparison
import RustyLR.Correspondence
import RustyLR.RecoveryEvents
import RustyLR.MergeContract
import RustyLR.CountedPaths
import RustyLR.Generation

/-! Command-line entry point for rustylr-check. Each mode decodes its
    own evidence and reports the claims it checked. The final dispatcher
    handles generation, certificate replay and stack depth requests. -/
open Lean RustyLR RustyLR.Generator

private def document {α : Type} [FromJson α] [ToJson α] (file : String) : IO α := do
  let json ← IO.ofExcept (Json.parse (← IO.FS.readFile file))
  IO.ofExcept (decode json)

private def stepLimit : List String → Option Nat
  | [] => some 1000000
  | ["--steps", n] => n.toNat?
  | _ => none

private def pathUsage := "--check-path CERT INPUT WITNESS [--steps N]"

private def pathCheck (files : List String) : IO UInt32 := do
  let cert :: input :: proof :: flags := files | do
    IO.eprintln pathUsage
    return 2
  let some fuel := stepLimit flags | do
    IO.eprintln pathUsage
    return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document cert) i)
    let _ ← IO.ofExcept (Path.check s i (← document proof) fuel)
    IO.println "Certified syntax path"
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify syntax path: {e}"
    return 1

private def treeUsage := "  --emit-tree CERT INPUT WITNESS [--steps N]\n" ++
  "  --check-tree CERT INPUT WITNESS TREE [--steps N]\n" ++
  "  --emit-source-tree CERT INPUT WITNESS [--steps N]\n" ++
  "  --check-source-tree CERT INPUT WITNESS TREE [--steps N]"

private def treeCheck (source verify : Bool) (files : List String) : IO UInt32 := do
  let cert :: input :: proof :: rest := files | do
    IO.eprintln treeUsage
    return 2
  let some fuel := stepLimit (if verify then rest.drop 1 else rest)
    | do
      IO.eprintln treeUsage
      return 2
  if verify && rest.isEmpty then
    IO.eprintln treeUsage
    return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document cert) i)
    let w ← document proof
    if verify then
      let check := if source then SourceTree.check else ParseTree.check
      IO.ofExcept (check s i w fuel (← document (rest.headD "")))
      IO.println (if source then "Certified original production tree" else "Certified production tree")
    else
      let output := if source then SourceTree.output else ParseTree.output
      IO.println (toJson (← IO.ofExcept (output s i w fuel))).compress
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify production tree: {e}"
    return 1

private def orderUsage := "  --enumerate-paths CERT INPUT [--steps N]\n" ++
  "  --check-first | --check-single CERT INPUT WITNESS [--steps N]\n" ++
  "  --check-prefix K | --check-all | --check-ambiguity CERT INPUT LIST [--steps N]"

private inductive OrderMode where
  | emit
  | pair
  | compare (req : Enumeration.Request) (one : Bool)

private def orderCheck (mode : OrderMode) (files : List String) : IO UInt32 := do
  let cert :: input :: rest := files | do
    IO.eprintln orderUsage
    return 2
  let (file, flags) := match mode with
    | .emit => ("", rest)
    | _ => (rest.headD "", rest.drop 1)
  if file.isEmpty && !(match mode with | .emit => true | _ => false) then
    IO.eprintln orderUsage
    return 2
  let some fuel := stepLimit flags | do
    IO.eprintln orderUsage
    return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document cert) i)
    let syntaxEval := Enumeration.syntaxAnswer i
    match mode with
    | .emit =>
      let xs ← IO.ofExcept (Enumeration.enumerate s i fuel none syntaxEval)
      IO.println (toJson xs).compress
      return 0
    | .pair =>
      IO.ofExcept (Enumeration.two s i fuel (← document file))
      IO.println "Certified two distinct syntax paths"
    | .compare req one =>
      let xs ← if one then pure [← document file] else document file
      IO.ofExcept (Enumeration.check s i fuel req syntaxEval xs)
      IO.println "Certified ordered syntax results"
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify syntax results: {e}"
    return 1

private def contractUsage := "--check-action-contract CERT CONTRACT"

private def contractCheck (files : List String) : IO UInt32 := do
  let [cert, contract] := files | do
    IO.eprintln contractUsage
    return 2
  try
    IO.ofExcept (MergeContract.verifyJson (← document cert) (← document contract))
    IO.println "Certified action contract"
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify action contract: {e}"
    return 1

private def valueUsage := "  --check-value CERT INPUT SPEC WITNESS RESULT [--steps N]\n" ++
  "  --check-rejection CERT INPUT SPEC WITNESS [--steps N]\n" ++
  "  --emit-values CERT INPUT SPEC [--steps N]\n" ++
  "  --check-values (--prefix K | --all | --single) CERT INPUT SPEC LIST [--steps N]"

private inductive ValueMode where
  | one
  | reject
  | emit
  | many (req : Enumeration.Request)

private def valueCheck (mode : ValueMode) (files : List String) : IO UInt32 := do
  let cert :: input :: spec :: rest := files | do
    IO.eprintln valueUsage
    return 2
  let need := match mode with
    | .one => 2
    | .emit => 0
    | _ => 1
  if rest.length < need then
    IO.eprintln valueUsage
    return 2
  let some fuel := stepLimit (rest.drop need) | do
    IO.eprintln valueUsage
    return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document cert) i)
    let json ← IO.ofExcept (Json.parse (← IO.FS.readFile spec))
    let d ← IO.ofExcept (do
      if (json.getObjVal? "contract").isOk then
        ActionContract.bindInput s i (← decode json)
      else ActionResults.prepare s i (← decode json))
    match mode with
    | .emit =>
      let results ← IO.ofExcept (ActionResults.collect s i d fuel none)
      IO.println (toJson results).compress
      return 0
    | .many req =>
      IO.ofExcept (ActionResults.compare s i d fuel req (← document rest[0]!))
      IO.println "Certified ordered semantic results"
    | .one =>
      IO.ofExcept (ActionResults.check s i d fuel (← document rest[0]!) (some (← document rest[1]!)))
      IO.println "Certified specified value"
    | .reject =>
      IO.ofExcept (ActionResults.check s i d fuel (← document rest[0]!) none)
      IO.println "Certified specified rejection"
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify semantic result: {e}"
    return 1

private def staticUsage := "  --check-path-equivalence CERT_A CERT_B"

private def staticCheck (files : List String) : IO UInt32 := do
  let [x, y] := files | do
    IO.eprintln staticUsage
    return 2
  try
    IO.ofExcept (OrderedGraph.verify (← document x) (← document y))
    IO.println "Certified ordered syntax path equivalence for every input"
    return 0
  catch e =>
    IO.eprintln s!"Unknown — {e}"
    return 1

private def compareUsage := "  --compare-paths [--ties] CERT_A CERT_B INPUT [--steps N]\n" ++
  "  --check-correspondence [--ties] CERT_A CERT_B INPUT REPORT [--steps N]"

private def compareCheck (verify : Bool) (files : List String) : IO UInt32 := do
  let (ties, args) := match files with
    | "--ties" :: rest => (true, rest)
    | _ => (false, files)
  let a :: b :: input :: rest := args | do
    IO.eprintln compareUsage
    return 2
  if verify && rest.isEmpty then
    IO.eprintln compareUsage
    return 2
  let some fuel := stepLimit (if verify then rest.drop 1 else rest)
    | do
      IO.eprintln compareUsage
      return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document a) i)
    let r ← IO.ofExcept (Path.load (← document b) i)
    if verify then
      IO.ofExcept (Correspondence.check s r i fuel ties (← document (rest.headD "")))
      IO.println "Certified per-input derivation correspondence"
    else
      IO.println (toJson (← IO.ofExcept (Correspondence.verify s r i fuel ties))).compress
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify correspondence: {e}"
    return 1

private def recoveryUsage := "  --emit-recovery CERT INPUT LOCATIONS [--steps N]\n" ++
  "  --check-recovery CERT INPUT LOCATIONS REPORT [--steps N]"

private def mergeUsage := "  --emit-merges CERT INPUT POLICY [--steps N]\n" ++
  "  --check-merges CERT INPUT POLICY REPORT [--steps N]"

private def countedUsage := "  --emit-counted CERT INPUT WITNESS [--steps N]\n" ++
  "  --check-counted CERT INPUT WITNESS REPORT [--steps N]"

private def reportCheck {A R : Type} [FromJson A] [ToJson A] [FromJson R] [ToJson R]
    (usage label : String) (output : Path.Session → Path.Input → A → Nat → Except String R)
    (check : Path.Session → Path.Input → A → Nat → R → Except String Unit)
    (verify : Bool) (files : List String) : IO UInt32 := do
  let cert :: input :: specs :: rest := files | do
    IO.eprintln usage
    return 2
  if verify && rest.isEmpty then
    IO.eprintln usage
    return 2
  let some fuel := stepLimit (if verify then rest.drop 1 else rest)
    | do
      IO.eprintln usage
      return 2
  try
    let i ← document input
    let s ← IO.ofExcept (Path.load (← document cert) i)
    let arg ← document specs
    if verify then
      IO.ofExcept (check s i arg fuel (← document (rest.headD "")))
      IO.println s!"Certified {label}"
    else
      IO.println (toJson (← IO.ofExcept (output s i arg fuel))).compress
    return 0
  catch e =>
    IO.eprintln s!"Cannot certify {label}: {e}"
    return 1

private def recoveryCheck := reportCheck recoveryUsage "syntax recovery paths"
  RecoveryPaths.output RecoveryPaths.check

private def countedCheck := reportCheck countedUsage "counted execution"
  CountedPaths.output CountedPaths.check

private def mergeCheck := reportCheck mergeUsage "specified merge graph"
  (fun s i j fuel => do Merging.output s i (← MergeContract.readPolicy s i j) fuel)
  (fun s i j fuel r => do Merging.check s i (← MergeContract.readPolicy s i j) fuel r)

private inductive Mode
  | prove
  | replay (path : String)
  | requireUnique

private def unique (files : List String) (mode : Mode) : IO UInt32 := do
  try
    let (base, target) ← match mode, files with
      | .requireUnique, [] =>
        let input ← (← IO.getStdin).readToEnd
        IO.ofExcept (decode (α := Records × Option Records) (← IO.ofExcept (Json.parse input)))
      | _, [path] => pure (← document path, none)
      | _, [path, opt] => pure (← document path, some (← document opt))
      | _, _ => throw (IO.userError "expected one generator certificate or a none/optimized pair")
    let supplied ← match mode with
      | .replay path => pure (some (← document (α := Suffix.Witness) path))
      | _ => pure none
    let strict := if let .requireUnique := mode then true else false
    let w ← IO.ofExcept (Suffix.verify base target supplied strict)
    if let .prove := mode then IO.println (toJson w).compress
    else IO.println "Certified"
    return 0
  catch e =>
    IO.eprintln s!"Unknown — {e}"
    return 1

-- Keep exported certificates independent of how the grammar was supplied.
-- Confirm exactly which claims were checked, including when this interface
-- is used by a low-level builder with no grammar parser report.
private def generation (frontend unique equivalent contract : Bool) : IO UInt32 := do
  try
    let json ← IO.ofExcept (Json.parse (← (← IO.getStdin).readToEnd))
    let (json, policy) ← if contract then do
        let (text, json) ← IO.ofExcept (decode (α := String × Json) json)
        pure (json, some text)
      else pure (json, none)
    let (data, report) ← if frontend then do
        let (r, data) ← IO.ofExcept (decode (α := Frontend.Report × Json) json)
        pure (data, some r)
      else pure (json, none)
    let (base, target) ← if unique || equivalent then
        IO.ofExcept (decode (α := Records × Option Records) data)
      else pure (← IO.ofExcept (decode (α := Records) data), none)
    if let .error why := Generation.verify report base target unique equivalent policy then
      IO.eprintln why
      return 1
    let header := if frontend then "Certified grammar input and generation" else "Certified"
    let suffix := match unique, equivalent with
      | true, true => " with path equivalence and uniqueness"
      | false, true => " with path equivalence"
      | true, false => " with path uniqueness"
      | _, _ => ""
    let action := if contract then (if suffix.isEmpty then " with" else " and") ++ " action contract" else ""
    IO.println (header ++ suffix ++ action)
    return 0
  catch e =>
    IO.eprintln s!"generation rejected: {e}"
    return 1

private def bootstrap (cert report : String) : IO UInt32 := do
  try
    IO.ofExcept (Frontend.bootstrap (← IO.ofExcept Frontend.current)
      (← document cert) (← document report))
    IO.println "Certified bootstrap execution"
    return 0
  catch e =>
    IO.eprintln s!"bootstrap execution rejected: {e}"
    return 1

private inductive Request
  | ordinary
  | generation
  | fragment
  | depth
  | limit (tokens frames : Nat)

private def usage := "usage: rustylr-check [--stack-depth [--limit TOKENS FRAMES]] [--] [FILE]"

private def request (args : List String) : Option (Request × Option String) := do
  let (mode, rest) ← match args with
    | ["--check-generation"] => pure (Request.generation, [])
    | ["--fragment"] => pure (Request.fragment, [])
    | "--stack-depth" :: "--limit" :: n :: k :: xs => do
      pure (.limit (← n.toNat?) (← k.toNat?), xs)
    | "--stack-depth" :: xs => pure (.depth, xs)
    | xs => pure (.ordinary, xs)
  match rest with
  | [] => return (mode, none)
  | ["--", file] => return (mode, some file)
  | [file] =>
    guard (!file.startsWith "-")
    return (mode, some file)
  | _ => none

private def replay (mode : Request) (input : String) :
    Except String (Option DFS.StackDepth) := do
  let records ← decode (← Json.parse input)
  match mode with
  | .ordinary | .generation =>
    validate records
    return none
  | .fragment =>
    fragment records
    return none
  | .depth | .limit .. => return some (← validateDepth records)

-- The generator emits flags in this order. A stale or duplicated option
-- must not accidentally select a weaker generation request.
private def generationFlags (contract : Bool) (flags : List String) : IO UInt32 := do
  let frontend := flags.head? == some "--with-grammar-input"
  match (if frontend then flags.tail else flags) with
  | [] => generation frontend false false contract
  | ["--require-unique"] => generation frontend true false contract
  | ["--require-path-equivalence"] => generation frontend false true contract
  | ["--require-unique", "--require-path-equivalence"] => generation frontend true true contract
  | _ =>
    IO.eprintln usage
    return 2

def main (args : List String) : IO UInt32 := do
  match args with
  | "--with-action-contract" :: flags => return ← generationFlags true flags
  | "--with-grammar-input" :: _ | ["--require-path-equivalence"]
  | ["--require-unique", "--require-path-equivalence"] => return ← generationFlags false args
  | ["--check-bootstrap", cert, report] => return ← bootstrap cert report
  | "--check-path" :: files => return ← pathCheck files
  | "--emit-counted" :: files => return ← countedCheck false files
  | "--check-counted" :: files => return ← countedCheck true files
  | "--emit-merges" :: files => return ← mergeCheck false files
  | "--check-merges" :: files => return ← mergeCheck true files
  | "--emit-recovery" :: files => return ← recoveryCheck false files
  | "--check-recovery" :: files => return ← recoveryCheck true files
  | "--check-path-equivalence" :: files => return ← staticCheck files
  | "--compare-paths" :: files => return ← compareCheck false files
  | "--check-correspondence" :: files => return ← compareCheck true files
  | "--check-action-contract" :: files => return ← contractCheck files
  | "--check-value" :: files => return ← valueCheck .one files
  | "--check-rejection" :: files => return ← valueCheck .reject files
  | "--emit-values" :: files => return ← valueCheck .emit files
  | "--check-values" :: "--all" :: files => return ← valueCheck (.many .all) files
  | "--check-values" :: "--single" :: files => return ← valueCheck (.many .single) files
  | "--check-values" :: "--prefix" :: count :: files =>
    let some k := count.toNat? | do
      IO.eprintln valueUsage
      return 2
    return ← valueCheck (.many (.first k)) files
  | "--check-values" :: _ =>
    IO.eprintln valueUsage
    return 2
  | "--emit-tree" :: files => return ← treeCheck false false files
  | "--check-tree" :: files => return ← treeCheck false true files
  | "--emit-source-tree" :: files => return ← treeCheck true false files
  | "--check-source-tree" :: files => return ← treeCheck true true files
  | "--enumerate-paths" :: files => return ← orderCheck .emit files
  | "--check-ambiguity" :: files => return ← orderCheck .pair files
  | "--check-first" :: files => return ← orderCheck (.compare (.first 1) true) files
  | "--check-single" :: files => return ← orderCheck (.compare .single true) files
  | "--check-all" :: files => return ← orderCheck (.compare .all false) files
  | "--check-prefix" :: count :: files =>
    let some k := count.toNat? | do
      IO.eprintln orderUsage
      return 2
    return ← orderCheck (.compare (.first k) false) files
  | ["--require-unique"] => return ← unique [] .requireUnique
  | "--prove-unique" :: files => return ← unique files .prove
  | "--check-unique" :: proof :: files => return ← unique files (.replay proof)
  | ["--check-unique"] =>
    IO.eprintln "Unknown — missing uniqueness witness"
    return 1
  | _ => pure ()
  if args == ["--help"] || args == ["-h"] then
    IO.println usage
    IO.println "Verify a complete certificate from FILE or standard input."
    IO.println s!"  {pathUsage}  Check one accepting syntax path."
    IO.println "  --check-bootstrap CERT REPORT   Check the rebuilt grammar parser execution."
    IO.println orderUsage
    IO.println treeUsage
    IO.println ("  " ++ contractUsage)
    IO.println valueUsage
    IO.println staticUsage
    IO.println compareUsage
    IO.println recoveryUsage
    IO.println mergeUsage
    IO.println countedUsage
    IO.println "  --prove-unique FILE [OPT]        Print a path uniqueness witness. For two files use none first."
    IO.println "  --check-unique PROOF FILE [OPT]  Replay that witness on the same file or pair."
    IO.println "  --stack-depth          Print the logical LR stack bound as JSON (fixed + perToken × tokens)."
    IO.println "  --limit TOKENS FRAMES  Require this bound to fit FRAMES for up to TOKENS ordinary tokens."
    IO.println "Both counts must be nonnegative integers. An insufficient budget exits with code 3."
    return 0
  let some (mode, path) := request args | do
    IO.eprintln usage
    return 2
  let input ← try
    match path with
    | none => (← IO.getStdin).readToEnd
    | some file => IO.FS.readFile file
  catch e =>
    IO.eprintln s!"cannot read certificate: {e}"
    return 1
  match replay mode input with
  | .error e =>
    IO.eprintln s!"certificate rejected: {e}"
    return 1
  | .ok none =>
    if let .generation := mode then IO.println "Certified generation"
    return 0
  | .ok (some d) =>
    if let .limit tokens frames := mode then
      unless d.fits tokens frames do
        IO.eprintln s!"cannot certify {frames} logical stack frames for {tokens} tokens (upper bound {d.bound tokens})"
        return 3
    IO.println (toJson d).compress
    return 0
