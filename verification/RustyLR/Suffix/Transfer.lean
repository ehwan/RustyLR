import RustyLR.Generator
import RustyLR.Suffix.Callers
import RustyLR.Suffix.Multiplicity
import RustyLR.Suffix.Simulation

/-! Compare the two translations at the boundary before state pruning.
    The shared DFS proof transports the resulting multiplicity bound through
    minimization, lookahead widening, compression and decoding. -/
namespace RustyLR.Suffix
open Generator Encoding

deriving instance DecidableEq for GrammarEvidence.Item
deriving instance DecidableEq for GrammarEvidence.Production
deriving instance DecidableEq for GrammarEvidence.Nonterminal
deriving instance DecidableEq for GrammarEvidence.Helper
deriving instance DecidableEq for GrammarEvidence.Snapshot
deriving instance DecidableEq for Values.Snapshot

def source (a : Emission) := folded a.payload a.route

/-- The original snapshot precedes even mandatory empty-set lowering.
    Its start array fixes virtual start numbers. Literal ranges identify
    the input before merging. Custom tokens use pattern outcomes in
    declaration order, with the same fallback index in the policy. -/
def SameGrammar (a b : Emission) : Prop :=
  a.builder.optimized = false ∧ b.builder.optimized = true ∧
  a.original = b.original ∧ a.declared = b.declared ∧
  a.classifier.ranges = b.classifier.ranges

def sameGrammar (a b : Emission) : Bool :=
  !a.builder.optimized && b.builder.optimized &&
  decide (a.original = b.original) && a.declared == b.declared &&
  a.classifier.ranges == b.classifier.ranges

theorem sameGrammar_sound {a b : Emission} (h : sameGrammar a b = true) : SameGrammar a b := by
  simpa [sameGrammar, SameGrammar, and_assoc] using h

theorem SameGrammar.identities {a b : Emission} (h : SameGrammar a b) :
    Classifier.Input.id a.classifier a.declared.otherToken =
      Classifier.Input.id b.classifier b.declared.otherToken := by
  funext x
  cases x
  all_goals simp [Classifier.Input.id, Classifier.identity, h.2.2.2.1, h.2.2.2.2]

def owner (a : Emission) := Handles.classify a.grammar

def comparison (a b : Emission) : Refinement.Model :=
  let classes := b.grammar.ir.classes.map fun members =>
    let xs := (members.toList.map (owner a)).eraseDups
    (xs.headD 0, xs.tail)
  let lhs := b.grammar.ir.nts.map fun n =>
    a.grammar.ir.nts.findIdx? (·.name == n.name)
  ⟨source a, source b, classes, lhs⟩

-- Check each original token, including fallback, against both
-- classifications. A single representative per new class is insufficient.
def covers (a b : Emission) (m : Refinement.Model) : Bool :=
  (List.range a.grammar.ir.owners.size).all fun k =>
    (m.preimages (owner b k)).contains (owner a k)

theorem covers_sound {a b : Emission} {m : Refinement.Model} (ok : covers a b m = true)
    {word : List Nat} (valid : Handles.ValidTokens a.grammar word) :
    Refinement.SameInput m (word.map (owner a)) (word.map (owner b)) := by
  induction word with
  | nil =>
    exact .cons (by simp [Refinement.Model.tokens, eof]) .nil
  | cons x xs ih =>
    have mem := List.contains_iff_mem.mp
      (List.all_eq_true.mp ok x (List.mem_range.mpr (valid x List.mem_cons_self)))
    exact .cons (by simp [Refinement.Model.tokens, mem])
      (ih (fun i h => valid i (List.mem_cons_of_mem x h)))

/-- Distinct optimized successes lift to distinct baseline successes
    for the same concrete input. This is stronger than language inclusion. -/
def Reflects (a b : Emission) : Prop :=
  ∀ {s : Nat} {w : List Nat} {l r : List Site}, Handles.ValidTokens a.grammar w →
    Accepts (source b) s (Handles.ordinary b.grammar w) l →
    Accepts (source b) s (Handles.ordinary b.grammar w) r →
    ∃ u v, Accepts (source a) s (Handles.ordinary a.grammar w) u ∧
      Accepts (source a) s (Handles.ordinary a.grammar w) v ∧ (u = v → l = r)

structure Preserved (a b : Emission) : Prop where
  grammar : SameGrammar a b
  reflects : Reflects a b
  unique : Unique (source a) → Unique (source b)

def transfer (a b : Emission) (g : Refinement.Graph) : Except String Unit :=
  if sameGrammar a b then
    let p := comparison a b
    if covers a b p && Refinement.check p g then .ok ()
    else .error "incomplete stack refinement"
  else .error "expected none and optimized certificates for the same grammar and alphabet"

theorem transfer_sound {a b : Emission} {g : Refinement.Graph} (ok : transfer a b g = .ok ()) :
    Preserved a b := by
  unfold transfer at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i same
  dsimp only at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i yes
  obtain ⟨classes, closed⟩ := Bool.and_eq_true_iff.mp yes
  refine ⟨sameGrammar_sound same, ?_, Refinement.preserves (p := comparison a b) closed⟩
  intro s w l r valid left right
  have rep := covers_sound classes valid
  obtain ⟨x, hx, ex⟩ := Refinement.lift (p := comparison a b) (s := s) closed rep left
  obtain ⟨y, hy, ey⟩ := Refinement.lift (p := comparison a b) (s := s) closed rep right
  refine ⟨x, y, hx, hy, ?_⟩
  intro eq
  subst y
  exact Refinement.decisions_injective left right (ex.symm.trans ey)

/-- The only suffix witness here belongs to the baseline. -/
def certifyPair (a b : Emission) (c : Certificate) (entries : List Callers.Entry)
    (g : Refinement.Graph) : Except String Unit :=
  if Callers.check (source a) c entries then transfer a b g
  else .error "incomplete baseline suffix certificate"

theorem certifyPair_sound {a b : Emission} {c : Certificate} {entries : List Callers.Entry}
    {g : Refinement.Graph} (ok : certifyPair a b c entries g = .ok ()) :
    Preserved a b ∧ Unique (source a) ∧ Unique (source b) := by
  unfold certifyPair at ok
  split at ok
  · have h : Unique (source a) := by
      exact Callers.check_sound (by assumption)
    have t := transfer_sound ok
    exact ⟨t, h, t.unique h⟩
  · contradiction

end RustyLR.Suffix
