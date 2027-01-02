import RustyLR.OrderedSearch

/-! Static path comparison is a sufficient test for all finite words.
    The common sequence records every occurrence, in depth-first order.
    The two decoded iterators may have different shortcut traces. -/
namespace RustyLR.OrderedGraph
open Generator DFS

structure Valid (doc : Records) (a : Emission) : Prop where
  checked : validate doc = .ok ()
  parsed : validatedPayload doc = .ok a

structure Certified (x y : Records) (a b : Emission) : Prop where
  left : Valid x a
  right : Valid y b
  same : Compatible a b
  relation : ∃ g, (comparison a b).check g = true

abbrev Answers := List Observation

/-- The observations are those of complete builder runs. The decoded
    iterator produces the corresponding traces after hiding shortcuts,
    for every result window and every partition of the input. -/
def Outcomes (a b : Emission) (c : Config) (observations : Answers) : Prop :=
  ∃ k results m rows n,
    covered (side a b).machine k c = true ∧
    observations = (side a b).results k c ∧
    Paired (a.route.hidden a.payload.source a.builder.raw.states c.input)
      (paths (side a b).machine k c) results ∧
    Encoding.logical a.payload = .ok m ∧ decodeProgram a.payload m = .ok rows ∧
    (∀ d ≥ n, paths (machine a.payload.source rows) d c = results) ∧
    ∀ w, let parser := machine a.payload.source rows
         Agrees results (observe parser w c) ∧
         (∀ chunks : List (List Nat), chunks.flatten = c.input →
           Agrees results (Chunks.observe parser w c chunks)) ∧
         Chunks.Online parser w c

theorem Outcomes.count {a b : Emission} {c : Config} {obs : Answers} (h : Outcomes a b c obs) :
    Suffix.CountAt a c obs.length := by
  obtain ⟨k, results, m, rows, n, _, rfl, pair, doc, decoded, stable, _⟩ := h
  refine ⟨m, rows, n, doc, decoded, ?_⟩
  intro d le
  have erase := Enumeration.erase (side a b).machine k ⟨c, []⟩
  rw [stable d le, ← pair.length, ← erase]
  simp [Side.results, Side.subtree]

theorem Outcomes.distinct {a b : Emission} {c : Config} {obs : Answers} (h : Outcomes a b c obs) :
    (obs.map Prod.fst).Nodup := by
  obtain ⟨k, _, _, _, _, done, rfl, _⟩ := h
  simp only [Side.results, Side.subtree, List.map_map]
  exact Enumeration.addresses (j := ⟨c, []⟩) done

abbrev startAt (a : Emission) (i : Nat) (xs : List Nat) :=
  Handles.framed a.grammar a.payload.source i xs

theorem Outcomes.slots {a b : Emission} {i : Nat} {xs : List Nat} {obs : Answers}
    {slots : List Nat} (h : Outcomes a b (startAt a i xs) obs) :
    slots ∈ obs.map Prod.fst ↔
    ∃ tr, Path.Occurrence (control a.payload.source a.builder.raw.states)
      (startAt a i xs) slots tr := by
  obtain ⟨k, _, _, _, _, done, rfl, _⟩ := h
  rw [Side.results, Side.subtree, List.map_map, List.mem_map]
  constructor
  · rintro ⟨answer, mem, rfl⟩
    obtain ⟨js, tr, run, addr, _⟩ := (Enumeration.member done).mp mem
    change answer.slots = js at addr
    change ∃ _, Path.Occurrence _ (startAt a i xs) answer.slots _
    rw [addr]
    exact ⟨tr, run⟩
  · rintro ⟨tr, run⟩
    exact ⟨⟨slots, tr⟩, (Enumeration.member done).mpr ⟨slots, tr, run, rfl, rfl⟩, rfl⟩

private theorem Valid.complete {doc : Records} {a : Emission} {i : Nat} {xs : List Nat}
    (valid : Valid doc a) (b : Emission)
    (start : i < a.original.starts.size) (word : Handles.ValidTokens a.original xs) :
    ∃ n, covered (side a b).machine n (startAt a i xs) = true ∧
      Outcomes a b (startAt a i xs) ((side a b).results n (startAt a i xs)) := by
  obtain ⟨_, parsed, _, _, _, _, _, ordered, _, realized, simulation, _, recognition, _, term, _⟩ :=
    validate_sound valid.checked
  rw [valid.parsed] at parsed
  cases parsed
  obtain ⟨_, _, _, _, _, _, recognized⟩ := recognition
  have initial := (recognized i xs start word).1
  have alphabet := framed initial
  obtain ⟨n, done⟩ := term _ alphabet
  obtain ⟨m, hm, decoded, same⟩ := realized
  obtain ⟨m', rows, h', _, decoded', iter⟩ := ordered
  rw [hm] at h'
  cases h'
  rw [decoded] at decoded'
  cases decoded'
  obtain ⟨k, _, stable, answers⟩ := iter i (Handles.ordinary a.grammar xs) _ initial
  have matchRows := same _ alphabet
  have folded := fun d le => (matchRows d).trans ((stable d le).trans (matchRows k).symm)
  obtain ⟨p, limit⟩ := simulation.stable alphabet (n := k) folded
  have pair := limit (max n p) (Nat.le_max_right n p)
  rw [paths_stable done (Nat.le_max_left n p), matchRows k] at pair
  exact ⟨n, done, n, _, m, (reference m), k, done, rfl, pair, hm, decoded, stable, answers⟩

theorem Certified.all {x y : Records} {a b : Emission} {i : Nat} {xs : List Nat}
    (h : Certified x y a b)
    (start : i < a.original.starts.size) (word : Handles.ValidTokens a.original xs) :
    ∃ obs, Outcomes a b (startAt a i xs) obs ∧ Outcomes b a (startAt b i xs) obs := by
  obtain ⟨n, l, first⟩ := h.left.complete b start word
  obtain ⟨k, r, last⟩ := h.right.complete (i := i) (xs := xs) a
    (by rwa [← h.same.1]) (by rwa [← h.same.1])
  obtain ⟨g, ok⟩ := h.relation
  have base : (root, root) ∈ g := by
    simpa using (Bool.and_eq_true_iff.mp ok).1
  have rel : Related (comparison a b) g (startAt a i xs) (startAt b i xs) :=
    ⟨.root base, inputs start word, rfl⟩
  have eq : (side a b).results n (startAt a i xs) = (side b a).results k (startAt b i xs) :=
    Model.results ok rel l r
  exact ⟨_, first, eq.symm ▸ last⟩

/-- Addresses are on the two builder machines before table shortcuts.
    The returned Rust witnesses belong to the respective decoded tables. -/
theorem Certified.sameChoices {x y : Records} {a b : Emission} {i : Nat} {xs : List Nat}
    (h : Certified x y a b)
    (start : i < a.original.starts.size) (word : Handles.ValidTokens a.original xs)
    (slots : List Nat) :
    (∃ tr, Path.Occurrence (control a.payload.source a.builder.raw.states) (startAt a i xs) slots tr) ↔
    (∃ tr, Path.Occurrence (control b.payload.source b.builder.raw.states) (startAt b i xs) slots tr) := by
  obtain ⟨_, l, r⟩ := h.all start word
  exact l.slots.symm.trans r.slots

theorem Certified.sameCount {x y : Records} {a b : Emission} {i : Nat} {xs : List Nat}
    (h : Certified x y a b)
    (start : i < a.original.starts.size) (word : Handles.ValidTokens a.original xs) :
    ∃ k, Suffix.HasCount a i xs k ∧ Suffix.HasCount b i xs k := by
  obtain ⟨_, l, r⟩ := h.all start word
  exact ⟨_, l.count, r.count⟩

private theorem Valid.word {doc : Records} {a : Emission} (valid : Valid doc a)
    {xs : List Classifier.Input}
    (i : Nat) (legal : ∀ x ∈ xs, Classifier.Input.legal a.original x = true) :
    let ids := xs.map (Classifier.Input.id a.classifier a.declared.otherToken)
    Handles.ValidTokens a.original ids ∧ Suffix.inputConfig a i xs = startAt a i ids := by
  obtain ⟨_, parsed, link, _, _, _, _, _, _, _, _, _, _, _, _, _, _, cls, _⟩ := validate_sound valid.checked
  rw [valid.parsed] at parsed
  cases parsed
  exact Suffix.input_word link cls i legal

theorem Certified.allInputs {x y : Records} {a b : Emission} {i : Nat}
    {xs : List Classifier.Input} (h : Certified x y a b)
    (start : i < a.original.starts.size)
    (legal : ∀ x ∈ xs, Classifier.Input.legal a.original x = true) :
    ∃ obs, Outcomes a b (Suffix.inputConfig a i xs) obs ∧
      Outcomes b a (Suffix.inputConfig b i xs) obs := by
  obtain ⟨valid, l⟩ := h.left.word i legal
  obtain ⟨_, r⟩ := h.right.word (xs := xs) i (by rwa [← h.same.1])
  have ids : Classifier.Input.id a.classifier a.declared.otherToken =
      Classifier.Input.id b.classifier b.declared.otherToken := by
    funext x
    cases x
    all_goals simp [Classifier.Input.id, Classifier.identity, h.same.2.1, h.same.2.2]
  rw [l, r, ← ids]
  exact h.all start valid

theorem Certified.sameInputCount {x y : Records} {a b : Emission} {i : Nat}
    {xs : List Classifier.Input}
    (h : Certified x y a b) (start : i < a.original.starts.size)
    (legal : ∀ x ∈ xs, Classifier.Input.legal a.original x = true) :
    ∃ k, Suffix.CountAt a (Suffix.inputConfig a i xs) k ∧
      Suffix.CountAt b (Suffix.inputConfig b i xs) k := by
  obtain ⟨_, l, r⟩ := h.allInputs start legal
  exact ⟨_, l.count, r.count⟩

private def load (doc : Records) : Except String Emission :=
  match validatedPayload doc with
  | .error e => .error e
  | .ok a =>
    match a.check with
    | .error e => .error e
    | .ok () => .ok a

private theorem load_sound {doc : Records} {a : Emission} (ok : load doc = .ok a) :
    Valid doc a := by
  unfold load at ok
  split at ok
  · contradiction
  rename_i parsed
  split at ok
  · contradiction
  cases ok
  exact ⟨by
      unfold validate
      rw [parsed]
      assumption, parsed⟩

private def reason (m : Model) (g : Graph) : String := Id.run do
  for (q, b) in g do
    if !m.gotos g q then return s!"unmatched gotos at raw states {q}"
    for a in m.alphabet do
      if !m.cell g q b a then
        return s!"unmatched options at raw states {q} with predecessors {b} and columns {a}"
  return "incomplete path comparison graph"

def verify (x y : Records) (requireBaseline : Bool := false) : Except String Unit :=
  match load x, load y with
  | .error e, _ | _, .error e => .error e
  | .ok a, .ok b =>
    if requireBaseline && a.builder.optimized then .error "expected an unoptimized reference"
    else if compatible a b then
      if distinct a && distinct b then
        let m := comparison a b
        match m.propose with
        | none => .error "path comparison edge limit reached"
        | some g => if m.check g then .ok () else .error (reason m g)
      else .error "duplicate nonterminal names"
    else .error "different original grammars, conflict policies or alphabets"

theorem verify_sound {x y : Records} {baseline : Bool} (ok : verify x y baseline = .ok ()) :
    ∃ a b, Certified x y a b ∧ (baseline = true → a.builder.optimized = false) := by
  unfold verify at ok
  split at ok
  · contradiction
  · contradiction
  rename_i a b l r
  split at ok
  · contradiction
  rename_i base
  split at ok
  case isFalse =>
    contradiction
  rename_i same
  split at ok
  case isFalse =>
    contradiction
  dsimp only at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  rename_i checked
  refine ⟨a, b, ⟨load_sound l, load_sound r, compatible_sound same, _, checked⟩, ?_⟩
  intro h
  simpa [h] using base

end RustyLR.OrderedGraph
