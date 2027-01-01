import RustyLR.Counted
import RustyLR.Lookahead
import RustyLR.Early
import RustyLR.Tables
import RustyLR.Values

open Lean RustyLR

/-- Derived decoders can silently turn a missing optional key into none.
    Round-trip at the typed boundary so even a missing null is rejected. -/
def decode {α : Type} [FromJson α] [ToJson α] (v : Json) : Except String α := do
  let a : α ← fromJson? v
  unless toJson a == v do throw "unexpected or missing certificate fields"
  return a

abbrev Records := Array (String × Json)

def checkGrammarPasses (input changes output : Json) : Except String Values.Snapshot := do
  let (a,b) ← decode input
  Values.check a b
  let t : GrammarEvidence.Trace ← decode changes
  GrammarEvidence.replay t
  let (c,d) ← decode output
  Values.check c d
  unless a.tokenType == t.tokenType && a.tokenType == d.tokenType && a.tokenBoxed == d.tokenBoxed && b.ir == t.source && t.output == c.ir do throw "disconnected grammar evidence"
  -- Protection roots include merge symbols, while start order determines
  -- virtual terminal numbers. Keep both the multiset and the ordered list.
  let names := fun (v : Values.Snapshot) =>
    v.starts.mapM fun i => (v.ir.nts[i]?).map GrammarEvidence.Nonterminal.name
  unless names a == names d do throw "changed entry points"
  for stage in (#[a,d] : Array Values.Snapshot) do
    let some starts := names stage | throw "missing start"
    let merges := (stage.ir.nts.filter (fun (n : GrammarEvidence.Nonterminal) => n.merge.isSome)).map GrammarEvidence.Nonterminal.name
    unless (starts ++ merges).qsort (· < ·) == t.roots do throw "changed protected roots"
  return d

structure Header where
  optimized : Bool
  final : Values.Snapshot
  used : Array Bool
  deriving FromJson, ToJson

def productionShapes (final : Values.Snapshot) : Array (Nat × Nat) := Id.run do
  let mut rules := #[]
  for n in [:final.ir.nts.size] do
    for prod in final.ir.nts[n]!.rules do rules := rules.push (n,prod.rhs.size)
  return rules

def passes (optimized merged : Bool) :=
  if !optimized then #["Prune"]
  else if merged then #["Prune","Minimize","Merge","Compress"]
  else #["Prune","Minimize","Compress"]

structure Guards where
  planned : Bool
  seeds : Array (Nat × Nat)
  cells : Array (Nat × Nat)
  deriving FromJson, ToJson

def checkTables (header : Header) (stages records : Records)
    (before : Option Values.Snapshot := none) : Except String (Array Encoding.State) := do
  let ⟨optimized,final,used⟩ := header
  let #[("normalization",n),("early",e)] := stages | throw "missing normalization or early states"
  let t : Normalization.Trace ← decode n
  if let some source := before then
    unless t.source == source do throw "disconnected normalization"
  let early : Early.Evidence ← decode e
  let combined := optimized && records.size == 5
  let required := passes optimized combined
  unless records.size == required.size + (if combined then 1 else 0) do
    throw "wrong number of table passes"
  let mut last := none
  let mut merged := none
  for pass in required, record in records do
    let ("table",v) := record | throw "missing table"
    let w : Tables.Witness ← decode v
    unless w.pass == pass do throw s!"expected {pass}"
    if let some rows := last then
      unless rows == w.input do throw "disconnected table witnesses"
    else
      Early.check optimized t early w.input
      Early.finish t.target final optimized used w.output
    if pass == "Merge" then
      if final.ir.nts.any (·.merge.isSome) then throw "lookahead merge with semantic merges"
      Lookahead.check (productionShapes final) w
      merged := some w
    else
      Tables.check w
      if let some proposal := merged then
        let some ("guards",data) := records.back? | throw "missing lookahead guards"
        let guards : Guards ← decode data
        Lookahead.checkGuards proposal w guards.planned guards.seeds guards.cells
    last := some w.output
  let some rows := last | throw "missing tables"
  return rows

structure Emission where
  grammar : Values.Snapshot
  payload : Encoding.Payload
  counted : Option Counted.Plan

/-- Normalization may expand optional cycles or rotate a repetition.
    Use the actual post-normalization grammar to check production numbers
    and arities in every layout, including completely unoptimized builds. -/
def emission (header : Header) (before : Option Values.Snapshot) (records : Records) :
    Except String Emission := do
  let final := header.final
  let some ("encoding", payload) := records.back? | throw "missing encoding"
  let p : Encoding.Payload ← decode payload
  let source := p.source
  unless source.rules == productionShapes final && source.starts == final.starts.size &&
      source.terminals == final.ir.classes.size && source.nonterms == final.ir.nts.size do
    throw "grammar and production metadata disagree"
  let mut tables := records.extract 2 (records.size-1)
  let mut counted := none
  if let some ("counted", data) := tables.back? then
    unless header.optimized && tables.size == 4 do throw "wrong counted passes"
    counted := some (← decode data)
    tables := tables.pop
  let rows ← checkTables header (records.extract 0 2) tables before
  unless rows == source.states do throw "encoding a different LR table"
  return ⟨final,p,counted⟩

/-- Internal hooks are also used for grammars that never reach emission. -/
def fragment (records : Records) : Except String Unit := do
  match records with
  | #[("values",v)] =>
    let (a,b) ← decode v
    Values.check a b
  | #[("rewrite",r)] =>
    let #[("values",i), ("grammar",g), ("values",o)] ← decode (α := Records) r
      | throw "missing optimization evidence"
    let _ ← checkGrammarPasses i g o
  | #[("table",v)] => Tables.check (← decode v)
  | #[("merge",v)] =>
    let (rules,w) ← decode v
    Lookahead.check rules w
  | #[("tables",v)] =>
    let (header, stages, rows) ← decode v
    let _ ← checkTables header stages rows
  | #[("encoding",v)] =>
    let p : Encoding.Payload ← decode v
    -- A counted layout also needs the private productions and the row map.
    if p.packing == "counted" then throw "counted packing requires a complete certificate"
    Encoding.verify p
  | _ => throw "unknown verification fragment"

/-- Check one complete versioned envelope. The LR construction itself
    remains trusted. Cross-check the metadata at its boundary. -/
def validatedPayload (records : Records) : Except String Emission := do
  unless records[0]? == some ("version", toJson 2) do throw "unsupported generator certificate version"
  let some ("generator", raw) := records[1]? | throw "missing generator header"
  let header : Header ← decode raw
  if header.optimized then
    let #[("values",i), ("grammar",g), ("values",o)] := records.extract 2 5
      | throw "missing optimization evidence"
    let before ← checkGrammarPasses i g o
    emission header (some before) (records.extract 5 records.size)
  else emission header none (records.extract 2 records.size)

def validate (records : Records) : Except String Unit :=
  match validatedPayload records with
  | .error e => .error e
  | .ok out =>
    match Encoding.verify out.payload with
    | .error e => .error e
    | .ok () => Counted.verify out.grammar out.payload out.counted

/-- The same grammar and packed table used to check the ordinary emission
    are the input to the counted-region equivalence proof. -/
theorem validate_sound {records : Records} (ok : validate records = .ok ()) :
    ∃ out, validatedPayload records = .ok out ∧ Encoding.verify out.payload = .ok () ∧
      Counted.Valid out.grammar out.payload out.counted := by
  unfold validate at ok
  split at ok
  · contradiction
  · split at ok
    · contradiction
    · exact ⟨_,by assumption,by assumption,Counted.verify_sound ok⟩

def main (args : List String) : IO UInt32 := do
  let input ← match args with
    | [] | ["--fragment"] => (← IO.getStdin).readToEnd
    | [path] => IO.FS.readFile path
    | _ => IO.eprintln "usage: rustylr-check [file]" *> pure ""
  match (do (if args == ["--fragment"] then fragment else validate) (← decode (← Json.parse input))) with
  | .ok () => return 0
  | .error e => IO.eprintln s!"certificate rejected: {e}"; return 1
