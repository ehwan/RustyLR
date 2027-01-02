import RustyLR.Alignment

/-! Each successful optimized path has a corresponding original path.
    Only forced reductions may disappear. Compare whole paths, including
    the deterministic stretches between forks, and preserve list order. -/
namespace RustyLR.DFS

/-- Histories are stored newest first. Replay the exact prefix on the
    corresponding table, so a rule forced elsewhere cannot authorize
    skipping it at a conflict. -/
def atHistory (t : Machine) (input : List Nat) : Trace → Config
  | [] => ⟨[(0, 0)], input, []⟩
  | m :: h => child t (atHistory t input h) m

def alternatives (t : Machine) (input : List Nat) (h : Trace) :=
  order (moves t (atHistory t input h))

inductive Trim (src dst : Machine) (input : List Nat) : Trace → Trace → Prop where
  | nil : Trim src dst input [] []
  | keep {x y : Trace} {m : Move} : Trim src dst input x y →
      alternatives src input x = alternatives dst input y →
      m ∈ alternatives src input x → Trim src dst input (m :: x) (m :: y)
  | skip {x y : Trace} {i : Nat} : Trim src dst input x y →
      alternatives src input x = [.reduce i] → Trim src dst input (.reduce i :: x) y

/-- Every shift survives, in the same position relative to every other
    retained action. -/
theorem Trim.preserves {src dst : Machine} {input : List Nat} {x y : Trace}
    (h : Trim src dst input x y) :
    y.Sublist x ∧ x.filter (· == .shift) = y.filter (· == .shift) := by
  induction h with
  | nil =>
    exact ⟨.slnil, rfl⟩
  | keep _ _ _ ih =>
    exact ⟨.cons_cons _ ih.1, by simp [List.filter_cons, ih.2]⟩
  | skip _ _ ih =>
    exact ⟨.cons _ ih.1, by simpa using ih.2⟩

/-- Every actual fork keeps the entire ordered menu and the chosen
    action, including alternatives whose continuation later fails. -/
def forks (t : Machine) (input : List Nat) : Trace → List (List Move × Move)
  | [] => []
  | m :: h =>
    let acts := alternatives t input h
    let rest := forks t input h
    if acts.length > 1 then (acts, m) :: rest else rest

theorem Trim.forks_eq {src dst : Machine} {input : List Nat} {x y : Trace}
    (h : Trim src dst input x y) :
    forks src input x = forks dst input y := by
  induction h with
  | nil =>
    rfl
  | keep _ equal _ ih =>
    simp only [forks, equal, ih]
  | skip _ only ih =>
    simp [forks, only, ih]

private def via (f g : Trace → Trace → Prop) (x z : Trace) := ∃ y, f x y ∧ g y z

variable {f g : Trace → Trace → Prop}

/-- During induction the raw search may have gone farther. Allow extra
    paths temporarily, then eliminate that case using the converse bound. -/
inductive Lifts (allowed : Trace → Trace → Prop) : List Trace → List Trace → Prop where
  | nil : Lifts allowed [] []
  | drop {x : Trace} {xs ys : List Trace} : Lifts allowed xs ys → Lifts allowed (x :: xs) ys
  | both {x y : Trace} {xs ys : List Trace} :
      allowed x.reverse y.reverse → Lifts allowed xs ys → Lifts allowed (x :: xs) (y :: ys)

inductive Paired (allowed : Trace → Trace → Prop) : List Trace → List Trace → Prop where
  | nil : Paired allowed [] []
  | cons {x y : Trace} {xs ys : List Trace} :
      allowed x.reverse y.reverse → Paired allowed xs ys → Paired allowed (x :: xs) (y :: ys)

namespace Lifts

theorem append {xs ys us vs : List Trace} (a : Lifts f xs ys) (b : Lifts f us vs) :
    Lifts f (xs ++ us) (ys ++ vs) := by
  induction a with
  | nil =>
    exact b
  | drop _ ih =>
    exact .drop ih
  | both h _ ih =>
    exact .both h ih

theorem length_le {xs ys : List Trace} (a : Lifts f xs ys) : ys.length ≤ xs.length := by
  induction a with
  | nil =>
    exact Nat.le_refl 0
  | drop _ ih =>
    exact Nat.le.step ih
  | both _ _ ih =>
    exact Nat.succ_le_succ ih

theorem pair {xs ys : List Trace} (a : Lifts f xs ys) (le : xs.length ≤ ys.length) :
    Paired f xs ys := by
  induction a with
  | nil =>
    exact .nil
  | drop more _ =>
    have length_le := more.length_le
    simp only [List.length_cons] at le
    omega
  | both matchOne _ ih =>
    exact .cons matchOne (ih (Nat.le_of_succ_le_succ le))

theorem widen {xs ys zs : List Trace} (a : Lifts f xs ys) (sub : xs.Sublist zs) :
    Lifts f zs ys := by
  induction sub generalizing ys with
  | slnil =>
    exact a
  | cons _ _ ih =>
    exact .drop (ih a)
  | cons_cons _ _ ih =>
    cases a with
    | drop more =>
      exact .drop (ih more)
    | both h more =>
      exact .both h (ih more)

theorem trans {x y z : List Trace} (xy : Lifts f x y) (yz : Lifts g y z) :
    Lifts (via f g) x z := by
  induction xy generalizing z with
  | nil =>
    cases yz
    exact .nil
  | drop _ ih =>
    exact .drop (ih yz)
  | both one _ ih =>
    cases yz with
    | drop more =>
      exact .drop (ih more)
    | both next more =>
      exact .both ⟨_, one, next⟩ (ih more)

end Lifts

private theorem flat_sub {xs : List Move} {a b : Move → List Trace}
    (hit : ∀ m ∈ xs, (a m).Sublist (b m)) :
    (xs.flatMap a).Sublist (xs.flatMap b) := by
  induction xs with
  | nil =>
    exact .slnil
  | cons x xs ih =>
    rw [List.flatMap_cons, List.flatMap_cons]
    exact (hit x (by simp)).append (ih fun m hm => hit m (by simp [hm]))

theorem paths_mono (t : Machine) (c : Config) {m n : Nat} (le : m ≤ n) :
    (paths t m c).Sublist (paths t n c) := by
  induction m generalizing n c with
  | zero =>
    exact List.nil_sublist (paths t n c)
  | succ m ih =>
    cases n with
    | zero =>
      omega
    | succ n =>
      simp only [paths]
      split
      · exact List.Sublist.refl [List.reverse c.history]
      · apply flat_sub
        intro move _
        apply ih
        omega

/-- At a miss or exhausted input the endpoint may have a different
    stack. As soon as there is a move, its entire stack must agree with
    replay of its own history. -/
def Aligned (t : Machine) (input : List Nat) (x : Config) : Prop :=
  order (moves t x) ≠ [] → atHistory t input x.history = x

/-- Reconstruct each skipped action at its actual position on the
    original machine. A miss must not manufacture an extra answer. -/
def Delay (t : Machine) (k : Nat) (x y : Config) : Prop :=
  ∃ log, (∀ dst input h, atHistory t input x.history = x → Trim t dst input x.history h →
      Trim t dst input log h ∧ Aligned t input {y with history := log}) ∧
    ∀ n, (paths t n x).Sublist (paths t n {y with history := log}) ∧
         (paths t n {y with history := log}).Sublist (paths t (n + k) x)

theorem Delay.same (t : Machine) (k : Nat) (stack : List Position) (input : List Nat)
    (h g : Trace) :
    Delay t k ⟨stack, input, h⟩ ⟨stack, input, g⟩ :=
  ⟨h, fun _ _ _ back trim => ⟨trim, fun _ => back⟩, fun n => ⟨List.Sublist.refl _, paths_mono t _ (by omega)⟩⟩

theorem Delay.endOfInput (t : Machine) (k : Nat) (q : Position) (qs : List Position)
    (b : Position) (bs : List Position) (h g : Trace) :
    Delay t k ⟨q :: qs, [], h⟩ ⟨b :: bs, [], g⟩ := by
  refine ⟨h, fun _ _ _ _ trim => ⟨trim, by simp [Aligned, moves, order]⟩, ?_⟩
  intro n
  cases n with
  | zero =>
    exact ⟨.slnil, List.nil_sublist _⟩
  | succ n =>
    rw [Nat.succ_add]
    simp [paths, accepted]

theorem Delay.miss {t : Machine} {k : Nat} {q : Position} {qs : List Position} {b : Position}
    {bs : List Position} {a : Nat} {as : List Nat} {h g : Trace}
    (l : order (t.lookup q a).plan = []) (r : order (t.lookup b a).plan = []) :
    Delay t k ⟨q :: qs, a :: as, h⟩ ⟨b :: bs, a :: as, g⟩ := by
  refine ⟨h, fun _ _ _ _ trim => ⟨trim, by simp [Aligned, moves, r]⟩, ?_⟩
  intro n
  have empty (p ps) (dead : order (t.lookup p a).plan = []) :
      paths t n ⟨p :: ps, a :: as, h⟩ = [] := by
    cases n
    all_goals simp [paths, accepted, moves, dead]
  simp only
  rw [empty q qs l, empty b bs r]
  exact ⟨.slnil, List.nil_sublist _⟩

theorem Delay.step {t : Machine} {k : Nat} {q : Position} {qs : List Position} {a : Nat}
    {as : List Nat} {h : Trace} {i : Nat} {y : Config}
    (forced : order (t.lookup q a).plan = [.reduce i])
    (record : (child t ⟨q :: qs, a :: as, h⟩ (.reduce i)).history = .reduce i :: h)
    (next : Delay t k (child t ⟨q :: qs, a :: as, h⟩ (.reduce i)) y) :
    Delay t (k + 1) ⟨q :: qs, a :: as, h⟩ y := by
  have step (j : Nat) : paths t (j + 1) ⟨q :: qs, a :: as, h⟩ =
      paths t j (child t ⟨q :: qs, a :: as, h⟩ (.reduce i)) := by
    simp [paths, accepted, moves, forced]
  obtain ⟨log, lift, both⟩ := next
  refine ⟨log, ?_, ?_⟩
  · intro dst input old back trim
    apply lift
    · rw [record, atHistory]
      rw [show atHistory t input h = _ from back]
    · rw [record]
      apply Trim.skip trim
      unfold alternatives
      rw [show atHistory t input h = _ from back]
      exact forced
  intro n
  refine ⟨?_, ?_⟩
  · cases n with
    | zero =>
      apply List.nil_sublist
    | succ n =>
      rw [step]
      exact (both n).1.trans (paths_mono t _ (by omega))
  · rw [← Nat.add_assoc, step]
    exact (both n).2

structure Shortens (src dst : Machine) (d : Domain) (k : Nat) : Prop where
  root : 0 < d.states
  step : ∀ stack input h g, d.Valid stack → Alphabet d.letters input →
    let x : Config := ⟨stack, input, h⟩
    let y : Config := ⟨stack, input, g⟩
    order (moves src x) = order (moves dst y) ∧
    ∀ m ∈ order (moves src x), d.Valid (child dst y m).stack ∧
      Alphabet d.letters (child dst y m).input ∧
      (child src x m).history = m :: h ∧ (child dst y m).history = m :: g ∧
      Delay src k (child src x m) (child dst y m)

/-- The optimized search sees every original answer. Each of its
    answers lifts, in order, to an original trace at a sufficient depth. -/
def Simulates (src dst : Machine) (letters : Nat) (allowed : List Nat → Trace → Trace → Prop) :
    Prop :=
  ∀ input, Alphabet letters input →
    let c : Config := ⟨[(0, 0)], input, []⟩
    ∀ n, (paths src n c).length ≤ (paths dst n c).length ∧
      ∃ d, Lifts (allowed input) (paths src d c) (paths dst n c)

private theorem flat_lifts {xs : List Move} {a b c : Move → List Trace}
    (hit : ∀ m ∈ xs, (a m).length ≤ (b m).length ∧ Lifts f (c m) (b m)) :
    (xs.flatMap a).length ≤ (xs.flatMap b).length ∧ Lifts f (xs.flatMap c) (xs.flatMap b) := by
  induction xs with
  | nil =>
    exact ⟨Nat.le_refl _, .nil⟩
  | cons x xs ih =>
    simp only [List.flatMap_cons, List.length_append]
    obtain ⟨le, first⟩ := hit x (by simp)
    obtain ⟨le', rest⟩ := ih fun m hm => hit m (by simp [hm])
    exact ⟨Nat.add_le_add le le', first.append rest⟩

theorem Shortens.simulates {src dst : Machine} {d : Domain} {k : Nat}
    (proof : Shortens src dst d k) :
    Simulates src dst d.letters (Trim src dst) := by
  intro word valid c₀ n
  have all (n : Nat) (c : Config) (h : Trace) (trim : Trim src dst word h c.history)
      (oldPath : Aligned src word {c with history := h}) (newPath : atHistory dst word c.history = c)
      (stack : d.Valid c.stack) (input : Alphabet d.letters c.input) :
      (paths src n {c with history := h}).length ≤ (paths dst n c).length ∧
      Lifts (Trim src dst word) (paths src ((k + 1) * n) {c with history := h}) (paths dst n c) := by
    induction n generalizing c h with
    | zero =>
      rw [Nat.mul_zero]
      exact ⟨Nat.le_refl _, .nil⟩
    | succ n ih =>
      rcases c with ⟨qs, as, h'⟩
      obtain ⟨same, children⟩ := proof.step qs as h h' stack input
      rw [Nat.mul_succ, ← Nat.add_assoc]
      by_cases done : (!qs.isEmpty && as.isEmpty) = true
      · simp only [paths, accepted, done, ↓reduceIte]
        exact ⟨Nat.le_refl 1, .both (by simpa using trim) .nil⟩
      simp only [paths, accepted, done, ← same]
      apply flat_lifts
      intro m mem
      obtain ⟨valid, tail, old, new, log, skip, compare⟩ := children m mem
      have here : atHistory src word h = ⟨qs, as, h⟩ := by
        exact oldPath (List.ne_nil_of_mem mem)
      change atHistory dst word h' = ⟨qs, as, h'⟩ at newPath
      have keep : Trim src dst word (m :: h) (m :: h') := by
        apply Trim.keep trim
        all_goals unfold alternatives
        · rw [here, newPath]
          exact same
        · rw [here]
          exact mem
      obtain ⟨next, onPath⟩ := skip dst word (m :: h') (by rw [old, atHistory, here]) (by
          rw [old]
          exact keep)
      rw [← new] at next
      obtain ⟨le, lift⟩ := ih _ log next onPath (by rw [new, atHistory, newPath]) valid tail
      exact ⟨Nat.le_trans (compare n).1.length_le le, lift.widen (compare _).2⟩
  obtain ⟨a, b⟩ := all n ⟨[(0, 0)], word, []⟩ [] .nil (fun _ => rfl) rfl (Domain.root proof.root) valid
  exact ⟨a, _, b⟩

theorem Simulates.trans {f g : List Nat → Trace → Trace → Prop} {a b c : Machine}
    {letters : Nat} (ab : Simulates a b letters f)
    (bc : Simulates b c letters g) :
    Simulates a c letters (fun input => via (f input) (g input)) := by
  intro input ok cfg n
  obtain ⟨left, limit, h⟩ := bc input ok n
  obtain ⟨d, back⟩ := (ab input ok limit).2
  exact ⟨Nat.le_trans (ab input ok n).1 left, d, back.trans h⟩

theorem Simulates.stable {f : List Nat → Trace → Trace → Prop} {a b : Machine} {letters : Nat}
    (sim : Simulates a b letters f)
    {input : List Nat} (ok : Alphabet letters input) {n : Nat}
    (done : ∀ d ≥ n, paths b d ⟨[(0, 0)], input, []⟩ = paths b n ⟨[(0, 0)], input, []⟩) :
    ∃ k, ∀ d ≥ k, Paired (f input) (paths a d ⟨[(0, 0)], input, []⟩) (paths b n ⟨[(0, 0)], input, []⟩) := by
  obtain ⟨limit, back⟩ := (sim input ok n).2
  refine ⟨max n limit, ?_⟩
  intro d bound
  have front := (sim input ok d).1
  rw [done d (by omega)] at front
  exact (back.widen (paths_mono a _ (by omega))).pair front

theorem Paired.length {xs ys : List Trace} (h : Paired f xs ys) : xs.length = ys.length := by
  induction h with
  | nil =>
    rfl
  | cons _ _ ih =>
    simp [ih]

end RustyLR.DFS
