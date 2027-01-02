import RustyLR.Suffix.Transfer

/-! Optional static verification of syntactic multiplicity. A single proof
    checks one translation. A pair uses the suffix proof of the unoptimized
    grammar only. Replay never searches for missing pairs or graph edges. -/
namespace RustyLR.Suffix
open Lean Generator

structure Witness where
  version : Nat
  suffix : Certificate
  callers : List Callers.Entry
  refinement : Option Refinement.Graph
  deriving FromJson, ToJson

private def load (records : Records) : Except String Emission :=
  match validatedPayload records with
  | .error e => .error e
  | .ok a =>
    match a.check with
    | .error e => .error e
    | .ok () =>
      if (source a).states.any (fun r => r.shifts.any (·.term == (1, 0)) ||
          r.reductions.any (·.term == (1, 0))) then
        .error "error recovery is outside the path model"
      else if Multiplicity.aligned (source a) then .ok a
      else .error "unmatched action occurrences"

private def other : Option Records → Except String (Option Emission)
  | none => .ok none
  | some records =>
    match load records with
    | .error e => .error e
    | .ok a => .ok (some a)

-- Search is untrusted. The same complete checks run on its output
-- and on a witness supplied explicitly for replay.
private def candidate (a : Emission) (b : Option Emission) :
    Option Witness → Except String Witness
  | some w => .ok w
  | none => do
    let (c, entries) := Callers.propose (source a)
    match b with
    | none => return ⟨1, c, entries, none⟩
    | some b =>
      unless sameGrammar a b do
        throw "expected none and optimized certificates for the same grammar and alphabet"
      unless Callers.check (source a) c entries do throw "incomplete baseline suffix certificate"
      return ⟨1, c, entries, some (Refinement.propose (comparison a b))⟩

private def checkWitness (a : Emission) (b : Option Emission) (w : Witness) :
    Except String Unit :=
  if w.version == 1 then
    match b, w.refinement with
    | none, none =>
      if Callers.check (source a) w.suffix w.callers then .ok ()
      else .error "incomplete suffix certificate"
    | some b, some g => certifyPair a b w.suffix w.callers g
    | _, _ => .error "expected a stack refinement exactly when comparing two certificates"
  else .error "unsupported uniqueness witness version"

/-- Strict generation requires an unoptimized reference even when the
    requested parser itself uses optimization level none. -/
def verify (base : Records) (target : Option Records) (supplied : Option Witness)
    (requireBaseline : Bool := false) : Except String Witness :=
  match load base, other target with
  | .ok a, .ok b =>
    if requireBaseline && a.builder.optimized then
      .error "strict generation needs a version 4 unoptimized reference"
    else
      match candidate a b supplied with
      | .error e => .error e
      | .ok w =>
        match checkWitness a b w with
        | .error e => .error e
        | .ok () => .ok w
  | .error e, _ | _, .error e => .error e

/-- These properties all refer to the same decoded generator document. -/
structure Certified (records : Records) (a : Emission) : Prop where
  checked : validate records = .ok ()
  parsed : validatedPayload records = .ok a
  slots : Unique (source a)
  paths : AtMostOne a.payload
  policy : Marked.Preserved a.original a.grammar a.payload a.declared
  recognition : Recognition.Valid a.original a.grammar a.payload a.builder
  linked : a.Linked
  classifier : Classifier.Valid a.classifier a.grammar a.declared.otherToken a.payload.source.terminals

private theorem certified {records : Records} {a : Emission} (loaded : load records = .ok a)
    (h : Unique (source a)) : Certified records a := by
  unfold load at loaded
  split at loaded
  · contradiction
  rename_i out parsed
  split at loaded
  · contradiction
  rename_i checked
  split at loaded
  · contradiction
  split at loaded
  case isFalse =>
    contradiction
  rename_i aligned
  cases Except.ok.inj loaded
  have ok : validate records = .ok () := by
    unfold validate
    rw [parsed]
    exact checked
  obtain ⟨_, header, link, _, _, _, _, order, _, sim, _, _, recognition, policy, _, _, _, cls, _⟩ :=
    validate_sound ok
  rw [parsed] at header
  cases header
  exact ⟨ok, parsed, h, atMostOne sim order aligned h, policy, recognition, link, cls⟩

/-- Both programs classify the original word independently. Even the
    unoptimized side is checked against the common LR policy reference. -/
def SameAcceptance (a b : Emission) : Prop :=
  ∀ i xs, i < a.original.starts.size → Handles.ValidTokens a.original xs →
    (Marked.Accepts a.grammar a.payload i xs ↔ Marked.Accepts b.grammar b.payload i xs)

theorem sameAcceptance {x y : Records} {a b : Emission} (left : Certified x a)
    (right : Certified y b)
    (same : SameGrammar a b) : SameAcceptance a b := by
  have policy_ok := right.policy
  rw [← same.2.2.1, ← same.2.2.2.1] at policy_ok
  exact fun _ _ s w => Marked.same_acceptance left.policy policy_ok s w

structure PairCertified (base opt : Records) (a b : Emission) : Prop where
  baseline : Certified base a
  optimized : Certified opt b
  preserved : Preserved a b
  acceptance : SameAcceptance a b

/-- The length includes duplicate results, even with identical traces. -/
def CountAt (a : Emission) (c : DFS.Config) (k : Nat) : Prop :=
  ∃ m rows n, Encoding.logical a.payload = .ok m ∧ DFS.decodeProgram a.payload m = .ok rows ∧
    ∀ d ≥ n, (DFS.paths (DFS.machine a.payload.source rows) d c).length = k

def HasCount (a : Emission) (s : Nat) (xs : List Nat) (k : Nat) : Prop :=
  CountAt a (Handles.framed a.grammar a.payload.source s xs) k

theorem Certified.count {records : Records} {a : Emission} {s : Nat} {xs : List Nat}
    (cert : Certified records a)
    (start : s < a.original.starts.size) (word : Handles.ValidTokens a.original xs) :
    ∃ k ≤ 1, HasCount a s xs k ∧ (Marked.Accepts a.grammar a.payload s xs ↔ k = 1) := by
  obtain ⟨_, _, _, _, _, _, recognized⟩ := cert.recognition
  obtain ⟨m, rows, table, program, answers⟩ := cert.paths
  obtain ⟨_, results, bound, ⟨n, fixed⟩, _⟩ := answers s _ _ (recognized s xs start word).1
  have stable := fun d le => congrArg List.length (fixed d le)
  have succeeds := DFS.succeeds_stable stable
  refine ⟨results.length, bound, ⟨m, rows, n, table, program, stable⟩, ?_⟩
  have unit : results ≠ [] ↔ results.length = 1 := by
    rw [← List.length_pos_iff]
    omega
  rw [← unit]
  constructor
  · rintro ⟨_, _, parsed, decoded, run⟩
    rw [table] at parsed
    cases parsed
    rw [program] at decoded
    cases decoded
    exact succeeds.mp run
  · exact fun h => ⟨m, rows, table, program, succeeds.mpr h⟩

/-- Both decoded machines eventually enumerate zero results or both
    enumerate one. Their depths, states and traces may differ. -/
theorem PairCertified.sameCount {base opt : Records} {a b : Emission} {s : Nat}
    {xs : List Nat} (pair : PairCertified base opt a b)
    (start : s < a.original.starts.size) (word : Handles.ValidTokens a.original xs) :
    ∃ k ≤ 1, HasCount a s xs k ∧ HasCount b s xs k := by
  obtain ⟨i, hi, ci, pi⟩ := pair.baseline.count start word
  have same := pair.preserved.grammar.2.2.1
  obtain ⟨j, hj, cj, pj⟩ := pair.optimized.count (s := s) (xs := xs)
    (by rwa [← same]) (by rwa [← same])
  have equal := pi.symm.trans ((pair.acceptance s xs start word).trans pj)
  have eq : i = j := by
    omega
  exact ⟨i, hi, ci, eq.symm ▸ cj⟩

/-- Use the emitted classifier in each build, including its own fallback,
    lookup table, non-ASCII arms and ordered custom pattern classes. -/
def inputConfig (a : Emission) (s : Nat) (xs : List Classifier.Input) : DFS.Config :=
  let src := a.payload.source
  ⟨[(0, 0)], Queries.framedPrefix src a.classifier s xs ++ [src.terminals + 1], []⟩

theorem input_word {a : Emission} {xs : List Classifier.Input}
    (linked : a.Linked)
    (cls : Classifier.Valid a.classifier a.grammar a.declared.otherToken a.payload.source.terminals)
    (s : Nat) (legal : ∀ x ∈ xs, Classifier.Input.legal a.original x = true) :
    let ids := xs.map (Classifier.Input.id a.classifier a.declared.otherToken)
    Handles.ValidTokens a.original ids ∧
      inputConfig a s xs = Handles.framed a.grammar a.payload.source s ids := by
  obtain ⟨_, _, _, _, _, _, _, _, ty, _, size⟩ := linked
  have valid : ∀ x ∈ xs, Classifier.Input.legal a.grammar x = true := by
    intro x hx
    have possible := legal x hx
    cases x
    all_goals simpa only [Classifier.Input.legal, Classifier.literal, ty] using possible
  obtain ⟨ids, classes⟩ := cls.word valid
  refine ⟨fun i hi => by
      rw [size]
      exact ids i hi, ?_⟩
  simp [inputConfig, Queries.framedPrefix, Handles.framed, classes]

/-- An ordinary word of bytes, Unicode scalars or pattern outcomes
    yields the same number of successes even if its classes change. -/
theorem PairCertified.sameInputCount {base opt : Records} {a b : Emission} {s : Nat}
    {xs : List Classifier.Input}
    (pair : PairCertified base opt a b)
    (start : s < a.original.starts.size)
    (legal : ∀ x ∈ xs, Classifier.Input.legal a.original x = true) :
    ∃ k ≤ 1, CountAt a (inputConfig a s xs) k ∧ CountAt b (inputConfig b s xs) k := by
  obtain ⟨valid, left⟩ := input_word pair.baseline.linked pair.baseline.classifier s legal
  have same := pair.preserved.grammar
  obtain ⟨_, right⟩ := input_word (xs := xs) pair.optimized.linked pair.optimized.classifier s
    (by rwa [← same.2.2.1])
  rw [left, right, ← same.identities]
  exact pair.sameCount start valid

theorem verify_sound {base : Records} {target : Option Records} {supplied : Option Witness}
    {strict : Bool} {w : Witness}
    (ok : verify base target supplied strict = .ok w) :
    match target with
    | none => ∃ a, Certified base a ∧
        (strict = true → a.builder.optimized = false)
    | some opt => ∃ a b, PairCertified base opt a b := by
  unfold verify at ok
  split at ok
  all_goals try contradiction
  rename_i a b va vb
  split at ok
  · contradiction
  rename_i policy
  split at ok
  · contradiction
  split at ok
  · contradiction
  rename_i checked
  cases Except.ok.inj ok
  unfold checkWitness at checked
  split at checked
  case isFalse =>
    contradiction
  cases target with
  | none =>
    cases Except.ok.inj vb
    cases h : w.refinement
    all_goals rw [h] at checked
    all_goals try contradiction
    split at checked
    all_goals try contradiction
    have suffix : Callers.check (source a) w.suffix w.callers = true := by
      split at checked
      · assumption
      · contradiction
    refine ⟨a, certified va (Callers.check_sound suffix), ?_⟩
    intro h
    simpa [h] using policy
  | some opt =>
    simp only [other] at vb
    split at vb
    · contradiction
    rename_i i loadOpt
    cases Except.ok.inj vb
    cases h : w.refinement
    all_goals rw [h] at checked
    all_goals try contradiction
    obtain ⟨pr, u, v⟩ := certifyPair_sound checked
    have x := certified va u
    have y := certified loadOpt v
    exact ⟨a, i, x, y, pr, sameAcceptance x y pr.grammar⟩

end RustyLR.Suffix
