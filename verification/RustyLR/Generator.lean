import RustyLR.Conflict
import RustyLR.Counted
import RustyLR.DFSTables
import RustyLR.Early
import RustyLR.GeneratorHeader
import RustyLR.GrammarPath
import RustyLR.LR
import RustyLR.MergeOrder
import RustyLR.Policy
import RustyLR.Origins
import RustyLR.QueryTables
import RustyLR.Stack
import RustyLR.StackDepth
import RustyLR.Values

/-! Replay grammar rewrites, then assemble the tables and the emission
    from a certificate. The final soundness results connect the checked
    table to the grammar, the query engine and the optional depth bound. -/
namespace RustyLR.Generator
open Lean

/-- Derived decoders can silently turn a missing optional key into none.
    Round-trip at the typed boundary so even a missing null is rejected. -/
def decode {α : Type} [FromJson α] [ToJson α] (v : Json) : Except String α := do
  let a : α ← fromJson? v
  unless toJson a == v do throw "unexpected or missing certificate fields"
  return a

abbrev Records := Array (String × Json)

structure Rewrites where
  original : Values.Snapshot
  trace : GrammarEvidence.Trace
  result : Values.Snapshot

def checkGrammarPasses (input changes output : Json)
    (policy : Option LR.Policy) : Except String Rewrites := do
  let (a, b) ← decode input
  Values.check a b
  let t : GrammarEvidence.Trace ← decode changes
  GrammarEvidence.replay t
  if let some p := policy then
    unless t.lr.levels == p.levels do throw "changed terminal precedence"
    unless t.lr.otherToken == p.otherToken do throw "changed fallback terminal"
    unless t.lr == p do throw "changed conflict policy"
    unless GrammarEvidence.initialClasses a.ir do throw "invalid initial terminal partition"
    unless GrammarEvidence.productiveStarts a.ir a.starts do throw "unproductive original start"
  let (c, d) ← decode output
  Values.check c d
  unless a.tokenType == t.tokenType && a.tokenType == d.tokenType &&
      a.tokenBoxed == d.tokenBoxed && b.ir == t.source && t.output == c.ir do
    throw "disconnected grammar evidence"

  -- Protection roots include merge symbols, while start order determines
  -- virtual terminal numbers. Keep both the multiset and the ordered list.
  let names := fun (v : Values.Snapshot) =>
    v.starts.mapM fun i => (v.ir.nts[i]?).map GrammarEvidence.Nonterminal.name
  unless names a == names d do throw "changed entry points"
  for stage in (#[a, d] : Array Values.Snapshot) do
    let some starts := names stage | throw "missing start"
    let merges := (stage.ir.nts.filter fun (n : GrammarEvidence.Nonterminal) =>
      n.merge.isSome).map GrammarEvidence.Nonterminal.name
    unless (starts ++ merges).qsort (· < ·) == t.roots do throw "changed protected roots"
  return ⟨a, t, d⟩

def productionShapes (final : Values.Snapshot) : Array (Nat × Nat) := Id.run do
  let mut rules := #[]
  for n in [:final.ir.nts.size] do
    for prod in final.ir.nts[n]!.rules do rules := rules.push (n, prod.rhs.size)
  return rules

private def tableRecord (record : String × Json) (pass : String) :
    Except String Tables.Witness := do
  let ("table", v) := record | throw "missing table"
  let w : Tables.Witness ← decode v
  unless w.pass == pass do throw s!"expected {pass}"
  return w

structure Assembly where
  builder : LR.Builder
  stages : Normalization.Stages
  rows : Array Encoding.State
  route : DFS.Route

/-- Ordinary passes can be checked here. Keep a merge and its compression
    together for one check against the rules and rows of the encoding. -/
def checkTables (header : GeneratorHeader) (stages records : Records)
    (before : Option Values.Snapshot) : Except String Assembly := do
  let optimized := header.optimized
  let final := header.final
  let #[("normalization", n), ("early", e)] := stages | throw "missing normalization or early states"
  let t : Normalization.Trace ← decode n
  unless t.lr == header.lr do throw "changed normalization policy"
  if let some source := before then
    unless t.source == source do throw "disconnected normalization"
  let early : Early.Evidence ← decode e
  let builder : LR.Builder := ⟨optimized, header.lr, t, early.raw⟩
  unless (if optimized then records.size == 3 || records.size == 5 else records.size == 1) do
    throw "wrong number of table passes"
  let prune ← tableRecord records[0]! "Prune"
  let changes ← Early.check optimized t early prune.input
  Early.finish t.target final optimized header.used prune.output
  Tables.check prune
  let route : DFS.Route := ⟨early.bypassed, prune.input, [prune.image], none⟩
  unless optimized do return ⟨builder, changes, prune.output, route⟩
  let minimized ← tableRecord records[1]! "Minimize"
  unless prune.output == minimized.input do throw "disconnected table witnesses"
  Tables.check minimized
  let route := {route with ordinary := [prune.image, minimized.image]}
  if records.size == 3 then
    let last ← tableRecord records[2]! "Compress"
    unless minimized.output == last.input do throw "disconnected table witnesses"
    Tables.check last
    return ⟨builder, changes, last.output, {route with ordinary := route.ordinary ++ [last.image]}⟩
  if final.ir.nts.any (·.merge.isSome) then throw "lookahead merge with semantic merges"
  let proposal ← tableRecord records[2]! "Merge"
  unless minimized.output == proposal.input do throw "disconnected table witnesses"
  let last ← tableRecord records[3]! "Compress"
  let ("guards", data) := records[4]! | throw "missing lookahead guards"
  return ⟨builder, changes, last.output, {route with sharing := some ⟨proposal, last, ← decode data⟩}⟩

private def checkSharing (merged : Option Lookahead.Sharing)
    (rules : Array (Nat × Nat)) (output : Array Encoding.State) : Except String Unit :=
  match merged with
  | none => .ok ()
  | some s => s.verify rules output

private theorem sharing_sound {merged : Option Lookahead.Sharing} {p : Encoding.Payload}
    (ok : checkSharing merged p.source.rules p.source.states = .ok ()) :
    ∀ s ∈ merged, s.Valid p.source := by
  cases merged with
  | none =>
    simp
  | some s =>
    intro x h
    obtain rfl := Option.some.inj h
    exact Lookahead.Sharing.sound ok

structure Emission where
  original : Values.Snapshot
  declared : LR.Policy
  transformations : List Language.Step
  builder : LR.Builder
  grammar : Values.Snapshot
  classifier : Classifier.Evidence
  route : DFS.Route
  payload : Encoding.Payload
  counted : Option Counted.Plan
  ambiguities : Option Conflict.Evidence

private def ambiguityRecord : Option (String × Json) → Except String (Option Conflict.Evidence)
  | some ("ambiguities", data) => some <$> decode data
  | _ => .ok none

/-- Normalization may expand optional cycles or rotate a repetition.
    Use the actual post-normalization grammar to check production numbers
    and arities in every layout, including completely unoptimized builds. -/
def emission (header : GeneratorHeader) (before : Option Rewrites) (records : Records) :
    Except String Emission := do
  let final := header.final
  let some ("encoding", payload) := records.back? | throw "missing encoding"
  let p : Encoding.Payload ← decode payload
  let source := p.source
  let ambiguities ← ambiguityRecord records[2]?
  let mut tables := records.extract (if ambiguities.isSome then 3 else 2) (records.size - 1)
  let mut counted : Option Counted.Plan := none
  if let some ("counted", data) := tables.back? then
    unless header.optimized && tables.size == 4 do throw "wrong counted passes"
    counted := some (← decode data)
    tables := tables.pop
  let ⟨builder, stages, rows, route⟩ ← checkTables header (records.extract 0 2) tables (before.map (·.result))
  let (original, path) := match before with
    | none => (builder.trace.source, #[])
    | some r => (r.original, Language.rewrites r.original r.result r.trace)
  let path := path ++ Language.normalize builder.trace stages
  -- Sharing.verify compares the compression output directly to source.states.
  if route.sharing.isNone && rows != source.states then throw "encoding a different LR table"
  let declared := (before.map (fun (r : Rewrites) => r.trace.lr)).getD builder.trace.lr
  return ⟨original, declared, path.toList, builder, final, header.classifier, route, p, counted, ambiguities⟩

/-- Internal hooks are also used for grammars that never reach emission. -/
def fragment (records : Records) : Except String Unit := do
  match records with
  | #[("values", v)] =>
    let (a, b) ← decode v
    Values.check a b
  | #[("rewrite", r)] =>
    let #[("values", i), ("grammar", g), ("values", o)] ← decode (α := Records) r
      | throw "missing optimization evidence"
    let r ← checkGrammarPasses i g o none
    Language.verify (Language.view r.original) (Language.view r.result)
      (Language.rewrites r.original r.result r.trace).toList
  | #[("table", v)] => Tables.check (← decode v)
  | #[("merge", v)] =>
    let (rules, w) ← decode v
    Lookahead.check rules w
  | #[("tables", v)] | #[("tables", v), ("ambiguities", _)] =>
    let (header, stages, rows) ← decode v
    let ⟨builder, changes, output, route⟩ ← checkTables header stages rows none
    Language.verify (Language.view builder.trace.source) (Language.view header.final)
      (Language.normalize builder.trace changes).toList
    checkSharing route.sharing (productionShapes header.final) output
    LR.checkBuilder builder
    Conflict.check builder (← ambiguityRecord records[1]?)
  | #[("stack", v)] =>
    let (h, rows, plans) ← decode (α := GeneratorHeader × Array Encoding.State × SemanticStack.Report) v
    SemanticStack.verify h.final h.optimized h.used rows plans
  | #[("encoding", v)] =>
    let p : Encoding.Payload ← decode v
    -- A counted layout also needs the private productions and the row map.
    if p.packing == "counted" then throw "counted packing requires a complete certificate"
    Encoding.verify p
  | _ => throw "unknown verification fragment"

/-- Check one complete versioned envelope, including all LR trials. -/
def validatedPayload (records : Records) : Except String Emission := do
  unless records[0]? == some ("version", toJson 4) do throw "unsupported generator certificate version"
  let some ("generator", raw) := records[1]? | throw "missing generator header"
  let header : GeneratorHeader ← decode raw
  let empty := match records[2]? with
    | some ("emptySets", v) => some v
    | _ => none
  let i := if empty.isSome then 3 else 2
  let out ← if header.optimized then do
    let #[("values", v), ("grammar", g), ("values", o)] := records.extract i (i + 3)
      | throw "missing optimization evidence"
    let before ← checkGrammarPasses v g o (some header.lr)
    emission header (some before) (records.extract (i + 3) records.size)
  else emission header none (records.extract i records.size)
  unless empty.isSome == out.original.ir.hasEmptySets do throw "missing or unexpected empty set evidence"
  let some raw := empty | return out
  let a : Values.Snapshot ← decode raw
  unless a.ir.nts.all (fun n => n.rules.all (fun r =>
      r.rhs.all (GrammarEvidence.validItem a.ir n))) do throw "invalid empty set reference"
  unless {a with ir := a.ir.lowerEmptySets} == out.original do throw "empty set lowering mismatch"
  return {out with original := a, transformations := Language.emptySets a out.original :: out.transformations}

/-- The source and target of the grammar proof are tied to the builder
    and to the actual rule table used by shifts and reductions. -/
def Emission.linked (out : Emission) : Bool :=
  let s := out.payload.source
  let g := out.grammar
  out.declared == out.builder.policy && out.builder.trace.lr == out.builder.policy &&
  Language.view out.builder.trace.target == Language.view g &&
  out.builder.raw.rules == (Normalization.productions g.ir).map Normalization.builderRule &&
  s.rules == productionShapes g && s.starts == g.starts.size &&
  s.terminals == g.ir.classes.size && s.nonterms == g.ir.nts.size &&
  out.original.tokenType == g.tokenType && out.original.starts.size == g.starts.size &&
  out.original.ir.owners.size == g.ir.owners.size

def Emission.Linked (out : Emission) : Prop :=
  let s := out.payload.source
  let g := out.grammar
  out.declared = out.builder.policy ∧ out.builder.trace.lr = out.builder.policy ∧
  Language.view out.builder.trace.target = Language.view g ∧
  out.builder.raw.rules = (Normalization.productions g.ir).map Normalization.builderRule ∧
  s.rules = productionShapes g ∧ s.starts = g.starts.size ∧
  s.terminals = g.ir.classes.size ∧ s.nonterms = g.ir.nts.size ∧
  out.original.tokenType = g.tokenType ∧ out.original.starts.size = g.starts.size ∧
  out.original.ir.owners.size = g.ir.owners.size

theorem Emission.linked_sound {out : Emission} (ok : out.linked = true) : out.Linked := by
  simp only [linked, Bool.and_eq_true, beq_iff_eq, and_assoc] at ok
  exact ok

def Emission.handles (out : Emission) : Except String Unit :=
  if Handles.verify out.grammar out.payload.source out.builder.raw then .ok ()
  else .error "invalid LR handle or start stack"

def Emission.shortcuts (out : Emission) : Except String Unit :=
  if out.route.shortcuts out.payload.source out.builder.raw.states then .ok ()
  else .error "unproven forced reductions"

def Emission.classification (out : Emission) : Except String Unit :=
  if Classifier.check out.classifier out.grammar out.declared.otherToken out.payload.source.terminals
  then .ok () else .error "invalid terminal classifier or empty fallback"

private def Emission.prepare (out : Emission) : Except String Unit := do
  unless out.linked do throw "grammar and production metadata disagree"
  Language.verify (Language.view out.original) (Language.view out.grammar) out.transformations
  Origins.verify out.original out.transformations
  Marked.verify out.original out.grammar out.payload.source out.builder
  Conflict.check out.builder out.ambiguities
  checkSharing out.route.sharing out.payload.source.rules out.payload.source.states
  ActionReads.verify out.original.ir
  ActionReads.verify out.grammar.ir

private def Emission.finish (out : Emission) (m : Encoding.Logical) : Except String Unit := do
  out.handles
  out.shortcuts
  out.route.checkRows out.payload.source m
  Counted.verify out.grammar out.payload out.counted
  Queries.Layout.verifyRows out.payload m
  out.classification

-- Inspect the witness once and release it before the remaining checks.
-- Only a fully checked emission can return a report.
private def Emission.checkWith {α : Type} (out : Emission)
    (report : DFS.Table → DFS.Ranking → α) : Except String α := do
  out.prepare
  -- Share logical rows. The physical decoders still read their own evidence.
  let m ← Encoding.logical out.payload
  let x ← DFS.verifyRowsWith out.payload m report
  out.finish m
  return x

def Emission.check (out : Emission) : Except String Unit :=
  out.checkWith (fun _ _ => ())

def validate (records : Records) : Except String Unit :=
  match validatedPayload records with
  | .error e => .error e
  | .ok out => out.check

def validateDepth (records : Records) : Except String DFS.StackDepth :=
  match validatedPayload records with
  | .error e => .error e
  | .ok out => out.checkWith (DFS.depthReport out.payload.source)

private theorem Emission.checkWith_ok {α : Type} {out : Emission} {x : α}
    {report : DFS.Table → DFS.Ranking → α}
    (ok : out.checkWith report = .ok x) :
    out.prepare = .ok () ∧ DFS.verifyWith out.payload report = .ok x ∧
      ∃ m, Encoding.logical out.payload = .ok m ∧ out.finish m = .ok () := by
  unfold checkWith at ok
  cases hp : out.prepare with
  | error =>
    simp [hp, bind, Except.bind] at ok
  | ok =>
    cases hm : Encoding.logical out.payload with
    | error =>
      simp [hp, hm, bind, Except.bind] at ok
    | ok m =>
      refine ⟨rfl, ?_, m, rfl, ?_⟩
      all_goals cases hd : DFS.verifyRowsWith out.payload m report
      all_goals cases hf : out.finish m
      all_goals simp_all [DFS.verifyWith, bind, Except.bind, pure, Except.pure]

private theorem Emission.erase {α : Type} (out : Emission) (report : DFS.Table → DFS.Ranking → α) :
    (out.checkWith report).map (fun _ => ()) = out.check := by
  have erase := DFS.verifyWith_erase out.payload report
  unfold DFS.verify DFS.verifyWith at erase
  simp only [Emission.check, Emission.checkWith, bind, Except.bind]
  cases out.prepare with
  | error =>
    rfl
  | ok =>
    cases hm : Encoding.logical out.payload with
    | error =>
      rfl
    | ok m =>
      simp only [hm, bind, Except.bind] at erase
      simp only
      rw [← erase]
      cases DFS.verifyRowsWith out.payload m report
      all_goals cases out.finish m
      all_goals rfl

/-- Asking for a report preserves both acceptance and the rejection diagnostic. -/
theorem validateDepth_erase (records : Records) :
    (validateDepth records).map (fun _ => ()) = validate records := by
  unfold validateDepth validate
  cases validatedPayload records with
  | error =>
    rfl
  | ok out =>
    exact out.erase _

/-- Keep the decoded table for subsequent queries on this checked emission. -/
def Emission.checkedTable (out : Emission) : Except String DFS.Table :=
  out.checkWith (fun t _ => t)

theorem Emission.checkedTable_sound {out : Emission} {t : DFS.Table}
    (ok : out.checkedTable = .ok t) :
    out.check = .ok () ∧ ∃ m rows, Encoding.logical out.payload = .ok m ∧
      DFS.decodeProgram out.payload m = .ok rows ∧ t = DFS.table out.payload.source rows := by
  unfold checkedTable at ok
  have erase := out.erase (fun t _ => t)
  rw [ok] at erase
  obtain ⟨m, hm, _, checked, _, _, _, rfl⟩ := DFS.verifyWith_sound (checkWith_ok ok).2.1
  exact ⟨erase.symm, m, (DFS.reference m), hm, (DFS.check_sound checked).2.2.2, rfl⟩

theorem Emission.checkedTable_ranked {out : Emission} {t : DFS.Table}
    (ok : out.checkedTable = .ok t) : ∃ r : DFS.Ranking, r.checks t = true := by
  unfold checkedTable at ok
  obtain ⟨_, _, _, _, _, r, checks, rfl⟩ := DFS.verifyWith_sound (checkWith_ok ok).2.1
  exact ⟨r, checks⟩

theorem validateDepth_sound {records : Records} {d : DFS.StackDepth}
    (ok : validateDepth records = .ok d) :
    validate records = .ok () ∧ ∃ out, validatedPayload records = .ok out ∧
      DFS.Bounded out.payload d := by
  refine ⟨by
      rw [← validateDepth_erase, ok]
      rfl, ?_⟩
  unfold validateDepth at ok
  split at ok
  · contradiction
  rename_i out parsed
  exact ⟨out, parsed, DFS.verified_depth (Emission.checkWith_ok ok).2.1⟩

private theorem join_checks {a : Except String Unit} {b : Unit → Except String Unit} :
    (a >>= b) = .ok () ↔ a = .ok () ∧ b () = .ok () := by
  cases a
  all_goals simp [bind, Except.bind]

private theorem checked_catalogs {records : Records} {out : Emission}
    (parsed : validatedPayload records = .ok out)
    (checked : validate records = .ok ()) :
    Origins.Valid out.original out.transformations ∧
    ActionReads.Valid out.original.ir ∧ ActionReads.Valid out.grammar.ir := by
  simp only [validate, parsed] at checked
  have ok := (Emission.checkWith_ok checked).1
  unfold Emission.prepare at ok
  split at ok
  case isFalse =>
    contradiction
  simp only [join_checks] at ok
  obtain ⟨_, origins, _, _, _, source, target⟩ := ok
  exact ⟨Origins.verify_sound origins, ActionReads.verify_sound source, ActionReads.verify_sound target⟩

/-- Even a generation without a parse request checks the inverse catalogs. -/
theorem validate_origins {records : Records} {out : Emission}
    (parsed : validatedPayload records = .ok out)
    (checked : validate records = .ok ()) : Origins.Valid out.original out.transformations := by
  exact (checked_catalogs parsed checked).1

/-- Check both endpoints even when the generator disables optimization
    and emits no intermediate liveness snapshots. -/
theorem validate_action_reads {records : Records} {out : Emission}
    (parsed : validatedPayload records = .ok out) (checked : validate records = .ok ()) :
    ActionReads.Valid out.original.ir ∧ ActionReads.Valid out.grammar.ir := by
  exact (checked_catalogs parsed checked).2

/-- All of these results use the same emitted grammar and decoded rows.
    Language checks the unfiltered rewrites. Marked also compares
    acceptance under the declared conflict policy. The stack simulation
    crosses shortcuts, quotients, optional widening and compression.
    See also validate_origins for the production occurrence checks. -/
theorem validate_sound {records : Records} (ok : validate records = .ok ()) :
    ∃ out, validatedPayload records = .ok out ∧ out.Linked ∧
      Language.languages (Language.view out.original) = Language.languages (Language.view out.grammar) ∧
      Completeness.Valid out.grammar out.payload.source out.builder ∧
      Conflict.Certified out.builder out.ambiguities ∧
      Encoding.verify out.payload = .ok () ∧ DFS.Ordered out.payload ∧
      (∀ s ∈ out.route.sharing, s.Valid out.payload.source) ∧ out.route.Realized out.payload ∧
      DFS.Simulates (DFS.control out.payload.source out.builder.raw.states)
        (DFS.control out.payload.source out.route.folded) (DFS.letters out.payload.source)
        (out.route.hidden out.payload.source out.builder.raw.states) ∧
      out.route.Compiled out.payload out.builder.raw.states ∧
      Recognition.Valid out.original out.grammar out.payload out.builder ∧
      Marked.Preserved out.original out.grammar out.payload out.declared ∧
      DFS.Terminates out.payload.source out.builder.raw.states ∧
      Handles.Valid out.grammar out.payload.source out.builder.raw ∧
      Counted.Valid out.grammar out.payload out.counted ∧
      Classifier.Valid out.classifier out.grammar out.declared.otherToken out.payload.source.terminals ∧
      Queries.Valid out.classifier out.original out.grammar out.declared out.payload out.route
        out.builder.raw.states := by
  unfold validate at ok
  split at ok
  · contradiction
  rename_i out parsed
  obtain ⟨before, dfs, m, hm, after⟩ := Emission.checkWith_ok ok
  unfold Emission.prepare at before
  split at before
  case isFalse =>
    contradiction
  rename_i linked
  unfold Emission.finish at after
  simp only [join_checks] at before after
  obtain ⟨words, _, builder, ambiguities, merge, _, _⟩ := before
  obtain ⟨handles, early, aligned, counted, physical, cls⟩ := after
  have layout : out.route.checkLayout out.payload = .ok () := by
    rw [DFS.Route.checkLayout, hm]
    exact aligned
  have queries : Queries.Layout.verify out.payload = .ok () := by
    rw [Queries.Layout.verify, hm]
    exact physical
  unfold Emission.classification at cls
  split at cls
  case isFalse =>
    contradiction
  rename_i classifier
  obtain ⟨_, eq, encoding, _⟩ := DFS.verify_sound dfs
  rw [hm] at eq
  cases eq
  unfold Emission.handles at handles
  split at handles
  case isFalse =>
    contradiction
  rename_i handleOK
  unfold Emission.shortcuts at early
  split at early
  case isFalse =>
    contradiction
  rename_i shortcuts
  have shared := sharing_sound (p := out.payload) merge
  have realized := DFS.Route.realized shared dfs layout
  have short := DFS.Route.shortcuts_sound shortcuts
  have ordered := DFS.verified_prefix dfs
  have same := Language.verify_sound words
  have sound := Handles.verify_sound handleOK
  obtain ⟨complete, finite, checked⟩ := Marked.verify_sound builder same sound
  have compiled := DFS.Route.compiled realized ordered short
  obtain ⟨policy, _, _, _, _, _, _, _, _, starts, tokens⟩ := Emission.linked_sound linked
  have recognition := Recognition.sound starts tokens same sound complete compiled
  have preserved := Marked.preserved starts tokens checked recognition
  rw [← policy] at preserved
  have classes := Classifier.check_sound classifier
  exact ⟨out, parsed, Emission.linked_sound linked, same, complete, Conflict.check_sound ambiguities,
    by simp [Encoding.verify, hm, bind, Except.bind, encoding], ordered, shared, realized, short, compiled,
    recognition, preserved, finite, sound, Counted.verify_sound counted, classes,
    Queries.verify_sound tokens dfs queries classes preserved short shared layout⟩

end RustyLR.Generator
