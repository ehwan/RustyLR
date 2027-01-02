import RustyLR.Reference
import RustyLR.Refinement

/-! Tie the reference and optimized programs together. Equal unfiltered
    languages alone would miss a deleted competitor that restores a losing
    action. Check even when the final table reports no conflicts. -/
namespace RustyLR.Marked
open Language DFS Handles

private def markedPair (ref act : Instance) (before after : Nat) : Option Bool :=
  let u := ref.marked ref.model
  let v := act.marked act.model
  if ref.verify u && act.verify v then
    (propose ref act u v before after).accepts u v ref.g.ir.owners.size
  else some false

/-- Use the ordinary grammar proof only if neither LR construction
    removed a move. Even a grammar without an explicit priority gets
    its own reference and an independent demand check. -/
def compareInstances (ref act : Instance) (before after : Nat) : Option Bool :=
  if ref.g.starts.size == act.g.starts.size && ref.g.ir.owners.size == act.g.ir.owners.size &&
      Handles.verify ref.g ref.s ref.raw &&
      Completeness.check ref.g ref.s ref.raw
        (Completeness.synthesize ref.g ref.s ref.raw ref.vetoes) then
    if ref.vetoes.isEmpty && act.vetoes.isEmpty then some true else markedPair ref act before after
  else some false

def Same (ref act : Instance) : Prop :=
  ∀ i xs, i < act.g.starts.size → ValidTokens act.g xs →
    (act.accept i xs ↔ ref.accept i xs)

theorem Instance.unrestricted {a : Instance} (free : a.vetoes = [])
    (handles : Handles.Valid a.g a.s a.raw)
    (cover : Completeness.Covered a.g a.s a.raw a.vetoes)
    {i : Nat} {xs : List Nat} (start : i < a.g.starts.size) (valid : ValidTokens a.g xs) :
    a.accept i xs ↔ Recognition.WordAt a.g i xs := by
  rw [free] at cover
  constructor
  · intro yes
    obtain ⟨log, run⟩ := succeeds_iff.mp yes
    obtain ⟨n, _, slot, tree, _⟩ := (handles i xs start valid).2 log run
    exact ⟨n, slot, tree.derives⟩
  · rintro ⟨n, slot, word⟩
    exact cover.full i n xs slot word

theorem compare_sound {ref act : Instance} {before after : Nat}
    (ok : compareInstances ref act before after = some true)
    (words : languages (view act.g) = languages (view ref.g))
    (handles : Handles.Valid act.g act.s act.raw)
    (cover : Completeness.Covered act.g act.s act.raw act.vetoes) :
    Handles.Valid ref.g ref.s ref.raw ∧
    Completeness.Covered ref.g ref.s ref.raw ref.vetoes ∧ Same ref act := by
  unfold compareInstances at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i ready
  simp only [Bool.and_eq_true, beq_iff_eq] at ready
  obtain ⟨⟨⟨starts, tokens⟩, safe⟩, full⟩ := ready
  have correct := Handles.verify_sound safe
  have complete := Completeness.check_sound full
  refine ⟨correct, complete, ?_⟩
  intro i xs start valid
  have entry : i < ref.g.starts.size := by
    rwa [starts]
  have domain : ValidTokens ref.g xs := by
    simpa only [ValidTokens, tokens] using valid
  split at ok
  · rename_i neither
    simp only [Bool.and_eq_true, List.isEmpty_iff] at neither
    rw [Instance.unrestricted neither.1 correct complete entry domain,
        Instance.unrestricted neither.2 handles cover start valid, Recognition.transport words]
  · simp only [markedPair] at ok
    split at ok
    case isFalse =>
      contradiction
    rename_i paired
    obtain ⟨left, right⟩ := Bool.and_eq_true_iff.mp paired
    rw [Instance.realizes left correct complete i xs entry domain,
        Instance.realizes right handles cover i xs start valid]
    exact (Pairing.accepts_sound ok i (spelled xs)).symm

private def budget (a : Values.Snapshot) (b : LR.Builder) : Nat :=
  -- Each pre-quotient production can contribute a full set of variants.
  -- Allow the optional definitions that disappear before emission too.
  (Normalization.productions a.ir).size * (b.raw.rules.size + 2)

def verify (a g : Values.Snapshot) (s : Encoding.Source) (b : LR.Builder) : Except String Unit :=
  match Completeness.verify g s b with
  | .error e => .error e
  | .ok vs =>
    match reconstruct a b.policy (some (budget a b)) with
    | .error e => .error e
    | .ok r =>
      match Language.verify (view a) (view r.ref.g) r.path with
      | .error e => .error e
      | .ok () =>
        if !terminating r.ref.s r.ref.raw.states then .error "unproven reference progress"
        else if !terminating s b.raw.states then .error "unproven builder progress"
        else match compareInstances r.ref ⟨g, s, b.raw, vs⟩ a.ir.nts.size b.trace.source.ir.nts.size with
          | some true => .ok ()
          | some false => .error "unproven recognition after conflict resolution"
          | none => .error "lookahead grammar exceeds verification budget"

structure Established (a : Values.Snapshot) (policy : LR.Policy) (ref : Instance) : Prop where
  built : reference a policy = .ok ref
  sites : Origin a policy ref
  words : languages (view a) = languages (view ref.g)
  handles : Handles.Valid ref.g ref.s ref.raw
  covered : Completeness.Covered ref.g ref.s ref.raw ref.vetoes
  finite : Terminates ref.s ref.raw.states

def Checked (a g : Values.Snapshot) (s : Encoding.Source) (b : LR.Builder) : Prop :=
  ∃ ref vs, Established a b.policy ref ∧ b.Sites vs ∧ Same ref ⟨g, s, b.raw, vs⟩

theorem verify_sound {a g : Values.Snapshot} {s : Encoding.Source} {b : LR.Builder}
    (ok : verify a g s b = .ok ()) (words : languages (view a) = languages (view g))
    (handles : Handles.Valid g s b.raw) :
    Completeness.Valid g s b ∧ Terminates s b.raw.states ∧ Checked a g s b := by
  unfold verify at ok
  split at ok
  · contradiction
  rename_i vs built
  split at ok
  · contradiction
  rename_i r baseline
  split at ok
  · contradiction
  rename_i unfiltered
  split at ok
  · contradiction
  rename_i refProgress
  split at ok
  · contradiction
  rename_i rawProgress
  split at ok
  all_goals try contradiction
  rename_i paired
  obtain ⟨complete, sites, covered⟩ := Completeness.verify_sound built
  have equal := words.symm.trans (Language.verify_sound unfiltered)
  obtain ⟨safe, all, eq⟩ := compare_sound paired equal handles covered
  exact ⟨complete, terminating_sound (by simpa using rawProgress), r.ref, vs,
    ⟨reference_sound baseline, reference_origin (reference_sound baseline),
      Language.verify_sound unfiltered, safe, all,
      terminating_sound (by simpa using refProgress)⟩, sites, eq⟩

/-- One decoded program and one reference, determined by the original
    grammar and declarations, serve every start and finite input word.
    This compares acceptance. Derivation counts, parse trees and tie
    order across distinct grammar translations are separate questions. -/
def Preserved (a g : Values.Snapshot) (p : Encoding.Payload) (policy : LR.Policy) : Prop :=
  ∃ ref m rows, Established a policy ref ∧
    Encoding.logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
    ∀ i xs, i < a.starts.size → ValidTokens a xs →
      (Succeeds (machine p.source rows) (Handles.framed g p.source i xs) ↔ ref.accept i xs)

theorem preserved {a g : Values.Snapshot} {p : Encoding.Payload} {b : LR.Builder}
    (starts : a.starts.size = g.starts.size) (tokens : a.ir.owners.size = g.ir.owners.size)
    (checked : Checked a g p.source b) (recognition : Recognition.Valid a g p b) :
    Preserved a g p b.policy := by
  obtain ⟨m, rows, vs, table, program, _, each⟩ := recognition
  obtain ⟨ref, cuts, spec, _, same⟩ := checked
  refine ⟨ref, m, rows, spec, table, program, ?_⟩
  intro i xs start valid
  obtain ⟨_, _, run, accept, _⟩ := each i xs start valid
  have entry : i < g.starts.size := by
    rwa [← starts]
  have domain : ValidTokens g xs := by
    simpa only [ValidTokens, tokens] using valid

  -- The reference comparison applies to the raw machine.
  let c := Handles.framed g p.source i xs
  let parser := machine p.source rows
  let raw := control p.source b.raw.states
  let veto := Completeness.Blocked raw (.ofList vs) c
  calc
    Succeeds parser c ↔ ∃ log, Recognition.TreeAt g i xs log ∧ ¬veto log := accept
    _ ↔ ∃ log, Exec raw c log := (exists_congr run).symm
    _ ↔ Succeeds raw c := succeeds_iff.symm
    _ ↔ ref.accept i xs := same i xs entry domain

/-- No common numbering is needed across generated programs. Each one
    classifies the original input and uses its own decoded rows. -/
def Accepts (g : Values.Snapshot) (p : Encoding.Payload) (i : Nat) (xs : List Nat) : Prop :=
  ∃ m rows, Encoding.logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
    Succeeds (machine p.source rows) (Handles.framed g p.source i xs)

theorem Preserved.iff_reference {a g : Values.Snapshot} {p : Encoding.Payload}
    {policy : LR.Policy} (h : Preserved a g p policy)
    {i : Nat} {xs : List Nat} (start : i < a.starts.size) (valid : ValidTokens a xs) :
    Accepts g p i xs ↔ ∃ ref, reference a policy = .ok ref ∧ ref.accept i xs := by
  obtain ⟨ref, m, rows, ready, table, program, accept⟩ := h
  constructor
  · rintro ⟨_, _, t, d, live⟩
    rw [table] at t
    cases t
    rw [program] at d
    cases d
    exact ⟨ref, ready.built, (accept i xs start valid).mp live⟩
  · rintro ⟨_, built, live⟩
    rw [ready.built] at built
    cases built
    exact ⟨m, rows, table, program, (accept i xs start valid).mpr live⟩

theorem same_acceptance {a g h : Values.Snapshot} {p q : Encoding.Payload} {policy : LR.Policy}
    (left : Preserved a g p policy) (right : Preserved a h q policy)
    {i : Nat} {xs : List Nat} (start : i < a.starts.size) (valid : ValidTokens a xs) :
    Accepts g p i xs ↔ Accepts h q i xs :=
  (left.iff_reference start valid).trans (right.iff_reference start valid).symm

end RustyLR.Marked
