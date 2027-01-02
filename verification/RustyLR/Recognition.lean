import RustyLR.Demands
import RustyLR.GrammarPath

/-! Recognition over the original terminal identities, from the first
    grammar to the program decoded from the emitted table. -/
namespace RustyLR.Recognition
open DFS Language Handles Completeness

/-- Choose a start by its declared position, even after compaction. -/
def WordAt (g : Values.Snapshot) (i : Nat) (xs : List Nat) : Prop :=
  ∃ start, g.starts[i]? = some start ∧ Derives (grammar g.ir) start (spelled xs)

private theorem slot (g : Values.Snapshot) (i : Nat) (xs : List Nat) :
    WordAt g i xs ↔ ∃ L, (languages (view g))[i]? = some L ∧ L (spelled xs) := by
  simp only [WordAt, languages, view, List.getElem?_map, Array.getElem?_toList]
  cases g.starts[i]?
  all_goals simp

theorem transport {a b : Values.Snapshot} (words : languages (view a) = languages (view b))
    (i : Nat) (xs : List Nat) : WordAt a i xs ↔ WordAt b i xs := by
  rw [slot, slot, words]

/-- The derivation is identified before resolving conflicts. The virtual
    start and EOF are not part of the word or the user production. -/
def TreeAt (g : Values.Snapshot) (i : Nat) (xs : List Nat) (log : Trace) : Prop :=
  ∃ start tr, g.starts[i]? = some start ∧
    Postorder (grammar g.ir) [.nt start] (spelled xs) tr ∧
    log = .shift :: (tr ++ [.shift])

theorem trees {a g : Values.Snapshot} (words : languages (view a) = languages (view g))
    (plain : Plain (grammar g.ir)) (i : Nat) (xs : List Nat) :
    WordAt a i xs ↔ ∃ log, TreeAt g i xs log := by
  rw [transport words]
  constructor
  · rintro ⟨s, h, word⟩
    obtain ⟨tr, tree⟩ := (postorder_iff plain s (spelled xs)).mp word
    exact ⟨_, s, tr, h, tree, rfl⟩
  · rintro ⟨_, s, _, h, tree, _⟩
    exact ⟨s, h, tree.derives⟩

/-- For each complete derivation, independently of ambiguity, the exact
    postorder succeeds or encounters a veto at the first missing move.
    Rejecting an original word requires explaining every derivation. -/
def Valid (a g : Values.Snapshot) (p : Encoding.Payload) (b : LR.Builder) : Prop :=
  ∃ m rows vs, Encoding.logical p = .ok m ∧ decodeProgram p m = .ok rows ∧ b.Sites vs ∧
    ∀ i xs, i < a.starts.size → ValidTokens a xs →
      let c := Handles.framed g p.source i xs
      let parser := machine p.source rows
      let raw := control p.source b.raw.states
      let veto := Blocked raw (.ofList vs) c
      initial p.source i (ordinary g xs) = some c ∧
      (WordAt a i xs ↔ ∃ log, TreeAt g i xs log) ∧
      (∀ log, Exec raw c log ↔ TreeAt g i xs log ∧ ¬veto log) ∧
      (Succeeds parser c ↔ ∃ log, TreeAt g i xs log ∧ ¬veto log) ∧
      (¬Succeeds parser c ↔ ∀ log, TreeAt g i xs log → veto log) ∧
      (Succeeds parser c → WordAt a i xs) ∧
      (b.raw.resolved.isEmpty = true → (Succeeds parser c ↔ WordAt a i xs))

theorem sound {a g : Values.Snapshot} {p : Encoding.Payload} {b : LR.Builder} {route : Route}
    (starts : a.starts.size = g.starts.size) (tokens : a.ir.owners.size = g.ir.owners.size)
    (words : languages (view a) = languages (view g))
    (handles : Handles.Valid g p.source b.raw)
    (complete : Completeness.Valid g p.source b)
    (compiled : route.Compiled p b.raw.states) : Valid a g p b := by
  obtain ⟨m, rows, logical, decoded, all⟩ := compiled
  obtain ⟨_, ⟨vs, sites, covered⟩, full⟩ := complete
  refine ⟨m, rows, vs, logical, decoded, sites, ?_⟩
  intro i xs start valid
  rw [starts] at start
  unfold ValidTokens at valid
  rw [tokens] at valid
  obtain ⟨first, accept⟩ := handles i xs start valid
  obtain ⟨_, _, raw, parser, _⟩ := all i (ordinary g xs) (Handles.framed g p.source i xs) first
  have toRaw := parser.trans raw.symm
  let c := Handles.framed g p.source i xs
  let t := control p.source b.raw.states
  let veto := Blocked t (.ofList vs) c
  have arb : ∀ log, TreeAt g i xs log → Explained t (.ofList vs) c log := by
    rintro _ ⟨s, tr, slot, tree, rfl⟩
    exact covered.2 i s xs tr slot tree
  have run : ∀ log, Exec t c log ↔ TreeAt g i xs log ∧ ¬veto log := by
    intro log
    exact ⟨fun h => ⟨accept log h, fun bad => bad.excludes h⟩, fun ⟨tree, no⟩ =>
      (arb log tree).resolve_right no⟩
  have yes : Succeeds (machine p.source rows) c ↔ ∃ log, TreeAt g i xs log ∧ ¬veto log :=
    toRaw.trans (succeeds_iff.trans (exists_congr run))
  have no : ¬Succeeds (machine p.source rows) c ↔ ∀ log, TreeAt g i xs log → veto log := by
    constructor
    · intro dead log tree
      exact (arb log tree).resolve_left fun exec => dead (toRaw.mpr exec.succeeds)
    · rintro blocked live
      obtain ⟨log, tree, pass⟩ := yes.mp live
      exact pass (blocked log tree)
  have shape := trees words covered.1 i xs
  have back : Succeeds (machine p.source rows) c → WordAt a i xs := by
    intro live
    obtain ⟨log, tree, _⟩ := yes.mp live
    exact shape.mpr ⟨log, tree⟩
  refine ⟨first, shape, run, yes, no, back, fun none => ⟨back, ?_⟩⟩
  intro word
  obtain ⟨s, chosen, deriv⟩ := (transport words i xs).mp word
  exact toRaw.mpr (full none i s xs chosen deriv)

end RustyLR.Recognition
