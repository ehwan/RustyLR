import RustyLR.Handles

/-! Connect the input classifier to the terminal identities used by recognition.
    The literal partition and the emitted LUT and arms have independent
    boundaries. Checking their common refinement also gives a witness for
    every inhabited class. Custom patterns can overlap or match nothing. -/
namespace RustyLR.Classifier
open Handles

abbrev Interval := Nat × Nat

structure Evidence where
  ranges : Array Interval
  lut : Array Nat
  arms : Array (Interval × Nat)
  patterns : Array (Nat × Nat)
  fallback : Nat
  empty : Option Nat
  deriving Lean.FromJson, Lean.ToJson

def literal (g : Values.Snapshot) : Bool := g.tokenType == "char" || g.tokenType == "u8"

def scalar (byte : Bool) (n : Nat) : Bool :=
  if byte then n < 256 else n < 0xd800 || (0xe000 ≤ n && n < 0x110000)

def hit (n : Nat) (r : Interval) : Bool := r.1 ≤ n && n ≤ r.2

-- Missing the last explicit range returns the final (fallback) identity.
def identity (c : Evidence) (n : Nat) := c.ranges.toList.findIdx (hit n)

def lookup (c : Evidence) (n : Nat) : Nat :=
  match c.lut[n]? with
  | some k => k
  | none => ((c.arms.toList.find? (fun a => hit n a.1)).map Prod.snd).getD c.fallback

def cuts (r : Interval) := [r.1, r.2 + 1]

def boundaries (c : Evidence) : List Nat :=
  0xe000 :: (List.range (c.lut.size + 1) ++ c.ranges.toList.flatMap cuts ++
    c.arms.toList.flatMap (fun a => cuts a.1))

private theorem previous (bs : List Nat) (zero : 0 ∈ bs) (n : Nat) :
    ∃ i ∈ bs, i ≤ n ∧ ∀ j ∈ bs, j ≤ n → j ≤ i := by
  let below := bs.filter (· ≤ n)
  have first : 0 ∈ below := by
    exact List.mem_filter.mpr ⟨zero, by simp⟩
  cases h : below.max? with
  | none =>
    exact absurd (List.max?_eq_none_iff.mp h) (List.ne_nil_of_mem first)
  | some i =>
    obtain ⟨mem, greatest⟩ := List.max?_eq_some_iff.mp h
    obtain ⟨hb, le⟩ := List.mem_filter.mp mem
    exact ⟨i, hb, of_decide_eq_true le,
      fun j b hj => greatest j (List.mem_filter.mpr ⟨b, decide_eq_true hj⟩)⟩

private theorem same_hit {i n : Nat} (le : i ≤ n) (r : Interval)
    (cut : ∀ j ∈ cuts r, j ≤ n → j ≤ i) : hit i r = hit n r := by
  have lo := cut r.1 (by simp [cuts])
  have hi := cut (r.2 + 1) (by simp [cuts])
  rw [Bool.eq_iff_iff]
  simp only [hit, Bool.and_eq_true, decide_eq_true_eq]
  omega

private theorem find_same {α : Type} {xs : List α} {p q : α → Bool}
    (h : ∀ x ∈ xs, p x = q x) :
    xs.findIdx p = xs.findIdx q ∧ xs.find? p = xs.find? q := by
  induction xs with
  | nil =>
    exact ⟨rfl, rfl⟩
  | cons x xs ih =>
    obtain ⟨idx, found⟩ := ih (fun y hy => h y (List.mem_cons_of_mem x hy))
    simp only [List.findIdx_cons, List.find?_cons, h x (by simp), idx, found, and_self]

def samples (c : Evidence) (byte : Bool) := (boundaries c).filter (scalar byte)

/-- One representative for each possible change in either classification.
    A surrogate boundary is never used as a witness for a Rust char. -/
theorem representative {c : Evidence} {byte : Bool} {n : Nat} (valid : scalar byte n = true) :
    ∃ i ∈ samples c byte, identity c i = identity c n ∧ lookup c i = lookup c n := by
  obtain ⟨i, b, le, max⟩ := previous (boundaries c) (by simp [boundaries]) n
  -- The boundary just past the surrogate range keeps i a valid scalar.
  have split := max 0xe000 (by simp [boundaries])
  have inside : scalar byte i = true := by
    cases byte
    all_goals simp [scalar] at valid ⊢
    all_goals omega

  -- No boundary between i and n can change a range or a lookup arm.
  refine ⟨i, List.mem_filter.mpr ⟨b, inside⟩, ?_, ?_⟩
  · apply (find_same (xs := c.ranges.toList) (p := hit i) (q := hit n) ?_).1
    intro r hr
    apply same_hit le
    intro j h
    apply max j
    simp only [boundaries, List.mem_cons, List.mem_append]
    exact .inr (.inl (.inr (List.mem_flatMap.mpr ⟨r, hr, h⟩)))
  · by_cases small : n < c.lut.size
    · have hi := max n (by simp [boundaries, Nat.lt_succ_of_lt small]) (by omega)
      rw [Nat.le_antisymm le hi]
    have past := max c.lut.size (by simp [boundaries]) (by omega)
    rw [lookup, lookup, Array.getElem?_eq_none past, Array.getElem?_eq_none (by omega : c.lut.size ≤ n)]
    have same : ∀ a ∈ c.arms.toList, hit i a.1 = hit n a.1 := by
      intro a ha
      apply same_hit le
      intro j h
      apply max j
      simp only [boundaries, List.mem_cons, List.mem_append]
      exact .inr (.inr (List.mem_flatMap.mpr ⟨a, ha, h⟩))
    rw [(find_same (xs := c.arms.toList) (p := fun a => hit i a.1) (q := fun a => hit n a.1) same).2]

private def disjoint (byte : Bool) : Nat → List Interval → Bool
  | _, [] => true
  | next, (lo, hi) :: rs =>
    next ≤ lo && lo ≤ hi && scalar byte lo && scalar byte hi && disjoint byte (hi + 1) rs

def shape (c : Evidence) (byte : Bool) (other count : Nat) :=
  c.ranges.size == other && c.lut.size == (if byte then 256 else 128) &&
  c.patterns.isEmpty && (!byte || c.arms.isEmpty) &&
  disjoint byte 0 c.ranges.toList &&
  disjoint byte 128 ((c.arms.toList.map Prod.fst).mergeSort (fun a b => a.1 ≤ b.1)) &&
  c.arms.all (fun a => a.2 != c.fallback && a.2 < count)

def literals (c : Evidence) (g : Values.Snapshot) (byte : Bool) (count : Nat) : Bool :=
  let points := samples c byte
  let seen := Std.HashSet.ofList (points.map (lookup c))
  (points.all fun n => identity c n < g.ir.owners.size &&
    lookup c n == classify g (identity c n) && lookup c n < count) &&
  (List.range count).all fun k => seen.contains k == (c.empty != some k)

def LiteralValid (c : Evidence) (g : Values.Snapshot) (byte : Bool) (count : Nat) : Prop :=
  (∀ n, scalar byte n = true → identity c n < g.ir.owners.size ∧
    lookup c n = classify g (identity c n) ∧ lookup c n < count) ∧
  ∀ k, k < count → (c.empty ≠ some k ↔ ∃ n, scalar byte n = true ∧ lookup c n = k)

theorem literals_sound {c : Evidence} {g : Values.Snapshot} {b : Bool} {count : Nat}
    (ok : literals c g b count = true) :
    LiteralValid c g b count := by
  simp only [literals, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq,
    beq_iff_eq, List.mem_range] at ok
  constructor
  · intro n h
    obtain ⟨i, mem, id, cls⟩ := representative (c := c) h
    simpa only [id, cls, and_assoc] using ok.1 i mem
  intro k hk
  have exactSet := Bool.eq_iff_iff.mp (ok.2 k hk)
  simp only [← Std.HashSet.mem_iff_contains, Std.HashSet.mem_ofList, List.contains_iff_mem,
    List.mem_map, bne_iff_ne] at exactSet
  rw [← exactSet]
  constructor
  · rintro ⟨n, h, rfl⟩
    exact ⟨n, (List.mem_filter.mp h).2, rfl⟩
  · rintro ⟨n, h, rfl⟩
    obtain ⟨i, mem, _, cls⟩ := representative (c := c) h
    exact ⟨i, mem, cls⟩

-- The caller supplies a truth value for each Rust pattern. No exhaustiveness,
-- disjointness, or even inhabitation assumption on these predicates is used.
def winner (other : Nat) (test : Nat → Bool) :=
  ((List.range other).find? test).getD other

def custom (c : Evidence) (test : Nat → Bool) :=
  ((c.patterns.toList.find? (fun a => test a.1)).map Prod.snd).getD c.fallback

def patterns (g : Values.Snapshot) (other : Nat) :=
  (List.range other).map (fun i => (i, classify g i))

-- An identity can be made the unique match in the symbolic model.
-- The fallback is selected by making every explicit pattern fail.
private theorem winner_single {i n : Nat} (le : i ≤ n) : winner n (· == i) = i := by
  unfold winner
  cases found : (List.range n).find? (· == i) with
  | some j =>
    have hit := List.find?_some found
    exact eq_of_beq hit
  | none =>
    by_cases lt : i < n
    · have miss := List.find?_eq_none.mp found i (List.mem_range.mpr lt)
      simp at miss
    exact Nat.le_antisymm (Nat.le_of_not_lt lt) le

def represented (g : Values.Snapshot) (count : Nat) :=
  let seen := Std.HashSet.ofList g.ir.owners.toList
  (List.range count).all seen.contains

private theorem represented_sound {g : Values.Snapshot} {n : Nat} (seen : represented g n = true) :
    ∀ k, k < n → ∃ i, i < g.ir.owners.size ∧ classify g i = k := by
  intro k lt
  have hit := List.all_eq_true.mp seen k (List.mem_range.mpr lt)
  simp only [← Std.HashSet.mem_iff_contains, Std.HashSet.mem_ofList, List.contains_iff_mem] at hit
  have member : k ∈ g.ir.owners := by
    simpa using hit
  obtain ⟨i, bound, eq⟩ := Array.mem_iff_getElem.mp member
  exact ⟨i, bound, by simp [classify, bound, eq]⟩

def check (c : Evidence) (g : Values.Snapshot) (other count : Nat) : Bool :=
  g.ir.owners.size == other + 1 && c.fallback == g.ir.other &&
  classify g other == c.fallback && c.fallback < count &&
  (c.empty == none || c.empty == some c.fallback) &&
  if literal g then
    let byte := g.tokenType == "u8"
    shape c byte other count && literals c g byte count
  else
    c.ranges.isEmpty && c.lut.isEmpty && c.arms.isEmpty && c.empty == none &&
    c.patterns.toList == patterns g other && represented g count && g.ir.owners.all (· < count)

def Valid (c : Evidence) (g : Values.Snapshot) (other count : Nat) : Prop :=
  g.ir.owners.size = other + 1 ∧ c.fallback = g.ir.other ∧ classify g other = c.fallback ∧
  c.fallback < count ∧ (c.empty = none ∨ c.empty = some c.fallback) ∧
  if literal g then
    shape c (g.tokenType == "u8") other count = true ∧
    LiteralValid c g (g.tokenType == "u8") count
  else
    c.empty = none ∧ c.patterns.toList = patterns g other ∧
    (∀ k, k < count → ∃ i, i < g.ir.owners.size ∧ classify g i = k) ∧
    ∀ test, winner other test < g.ir.owners.size ∧
      custom c test = classify g (winner other test) ∧ custom c test < count

theorem check_sound {c : Evidence} {g : Values.Snapshot} {other count : Nat}
    (ok : check c g other count = true) :
    Valid c g other count := by
  simp only [check, Bool.and_eq_true, Bool.or_eq_true, beq_iff_eq, decide_eq_true_eq, and_assoc] at ok
  obtain ⟨size, fb, last, bound, empty, ok⟩ := ok
  refine ⟨size, fb, last, bound, empty, ?_⟩
  split at ok
  all_goals rename_i h
  · rw [ite_eq_left h]
    exact ⟨(Bool.and_eq_true_iff.mp ok).1, literals_sound (Bool.and_eq_true_iff.mp ok).2⟩
  rw [ite_eq_right h]
  simp only [Bool.and_eq_true, beq_iff_eq, and_assoc, Array.all_eq_true, decide_eq_true_eq] at ok
  obtain ⟨_, _, _, none, arms, seen, good⟩ := ok
  refine ⟨none, arms, represented_sound seen, ?_⟩
  intro test
  unfold custom winner
  rw [arms, patterns, List.find?_map]
  simp only [Function.comp_def]
  cases hm : (List.range other).find? test with
  | none =>
    simp [last, size, bound]
  | some i =>
    have lt := List.mem_range.mp (List.mem_of_find?_eq_some hm)
    have valid : i < g.ir.owners.size := by
      omega
    simp [valid, classify, good i valid]

inductive Input where
  | code (n : Nat)
  | matchesPatterns (test : Nat → Bool)

def Input.legal (g : Values.Snapshot) : Input → Bool
  | .code n => literal g && scalar (g.tokenType == "u8") n
  | .matchesPatterns _ => !literal g

def Input.id (c : Evidence) (other : Nat) : Input → Nat
  | .code n => identity c n
  | .matchesPatterns test => winner other test

def Input.classOf (c : Evidence) : Input → Nat
  | .code n => lookup c n
  | .matchesPatterns test => custom c test

theorem Valid.input {c : Evidence} {g : Values.Snapshot} {other count : Nat}
    (ok : Valid c g other count) {x : Input}
    (h : Input.legal g x = true) :
    Input.id c other x < g.ir.owners.size ∧
    Input.classOf c x = classify g (Input.id c other x) ∧
    Input.classOf c x < count ∧ c.empty ≠ some (Input.classOf c x) := by
  obtain ⟨_, _, _, _, _, good⟩ := ok
  cases x with
  | code n =>
    obtain ⟨lit, scalar⟩ := Bool.and_eq_true_iff.mp h
    rw [ite_eq_left lit] at good
    obtain ⟨lt, eq, bound⟩ := good.2.1 n scalar
    exact ⟨lt, eq, bound, (good.2.2 (lookup c n) bound).mpr ⟨n, scalar, rfl⟩⟩
  | matchesPatterns test =>
    have no : ¬literal g = true := by
      simpa [Input.legal] using h
    rw [ite_eq_right no] at good
    obtain ⟨lt, eq, bound⟩ := good.2.2.2 test
    exact ⟨lt, eq, bound, by simp [good.1]⟩

/-- For literals the witness is a scalar. For custom tokens it is a
    pattern outcome, without a claim that Rust can construct such a token. -/
theorem Valid.witness {c : Evidence} {g : Values.Snapshot} {other count : Nat}
    (ok : Valid c g other count) (k : Nat) :
    k < count ∧ c.empty ≠ some k ↔
      ∃ x, Input.legal g x = true ∧ Input.classOf c x = k := by
  constructor
  · rintro ⟨lt, visible⟩
    obtain ⟨size, _, _, _, _, good⟩ := ok
    split at good
    all_goals rename_i lit
    · obtain ⟨i, valid, eq⟩ := (good.2.2 k lt).mp visible
      exact ⟨.code i, by simp [Input.legal, lit, valid], eq⟩
    obtain ⟨i, bound, eq⟩ := good.2.2.1 k lt
    refine ⟨.matchesPatterns (· == i), by simp [Input.legal, lit], ?_⟩
    exact (good.2.2.2 (fun x => x == i)).2.1.trans (by rw [winner_single (show i ≤ other by omega), eq])
  · rintro ⟨x, h, rfl⟩
    exact (ok.input h).2.2

def Feasible (c : Evidence) (count : Nat) (ks : List Nat) :=
  ∀ k ∈ ks, k < count ∧ c.empty ≠ some k

theorem Valid.suffix {c : Evidence} {g : Values.Snapshot} {other count : Nat}
    (ok : Valid c g other count) (ks : List Nat) :
    Feasible c count ks ↔
      ∃ xs : List Input, (∀ x ∈ xs, Input.legal g x = true) ∧ xs.map (Input.classOf c) = ks := by
  constructor
  · intro good
    induction ks with
    | nil =>
      exact ⟨[], by simp, rfl⟩
    | cons k ks ih =>
      obtain ⟨x, valid, eq⟩ := (ok.witness k).mp (good k List.mem_cons_self)
      obtain ⟨xs, legal, rest⟩ := ih (fun a h => good a (List.mem_cons_of_mem k h))
      exact ⟨x :: xs, List.forall_mem_cons.mpr ⟨valid, legal⟩, by simp [eq, rest]⟩
  · rintro ⟨xs, legal, rfl⟩ k mem
    obtain ⟨x, h, rfl⟩ := List.mem_map.mp mem
    exact (ok.input (legal x h)).2.2

/-- Lift a concrete literal word or a list of pattern outcomes to the
    exact terminal identities and class stream used by recognition. -/
theorem Valid.word {c : Evidence} {g : Values.Snapshot} {other count : Nat}
    (ok : Valid c g other count)
    {xs : List Input} (legal : ∀ x ∈ xs, Input.legal g x = true) :
    ValidTokens g (xs.map (Input.id c other)) ∧
    xs.map (Input.classOf c) = ordinary g (xs.map (Input.id c other)) := by
  constructor
  · intro i hi
    obtain ⟨x, hx, rfl⟩ := List.mem_map.mp hi
    exact (ok.input (legal x hx)).1
  · rw [ordinary, List.map_map]
    exact List.map_congr_left fun x hx => (ok.input (legal x hx)).2.1

end RustyLR.Classifier
