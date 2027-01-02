import Lean
import Bridge

open RustyLR

/-! check.py compares this entire small instance with fresh Rust rows.
    Columns a, b, p, x, y have indices 0, 1, 2, 3, 4 respectively. -/
namespace Nested
open Suffix RustyLR.Encoding

def t (i : Nat) : Symbol := (0, i)
def row (sh : List (Symbol × Nat) := []) (go : List (Nat × Nat) := [])
    (rd : List (Symbol × List Nat) := []) (save : Bool := true) : State :=
  ⟨(sh.map fun (a, d) => ⟨a, d, save, #[0, 0, 0]⟩).toArray,
   (go.map fun (n, d) => ⟨n, d, true, #[0, 0, 0]⟩).toArray,
   (rd.map fun (a, rs) => ⟨a, rs.toArray, false⟩).toArray, #[], none⟩

-- All three optimizers drop real-token payloads in this grammar.
-- The virtual start and EOF still push. Both tables share the proof.
variable (save : Bool)

def table (save : Bool) : Source := ⟨6, 1, 4, #[
  row [((3, 0), 1)],
  row (save := save) [(t 0, 2), (t 2, 3)] [(0, 8), (1, 10), (2, 12)],
  row (save := save) [(t 0, 2), (t 2, 3)] [(1, 4), (2, 6)],
  row [] [] [(t 1, [3, 5]), (t 3, [3]), (t 4, [5])],
  row (save := save) [(t 1, 5)], row [] [] [(t 1, [2]), (t 3, [2])],
  row (save := save) [(t 1, 7)], row [] [] [(t 1, [4]), (t 4, [4])],
  row [(eof, 9)], row [],
  row (save := save) [(t 3, 11)], row [] [] [(eof, [0])],
  row (save := save) [(t 4, 13)], row [] [] [(eof, [1])]],
  #[(0, 2), (0, 2), (1, 3), (1, 1), (2, 3), (2, 1), (3, 3)]⟩

def evidence : Certificate :=
  ⟨(List.range (table save).states.size).flatMap (sites (table save)),
   [((3, 0), (3, 1)), ((4, 0), (3, 1)), ((4, 0), (6, 0)), ((5, 0), (7, 0)), ((4, 0), (7, 0))], []⟩

set_option maxRecDepth 4096 in
theorem checked : check (table save) (evidence save) = true := by
  cases save
  all_goals decide

theorem unique {s : Nat} {w : List Nat} {p q : List Site} (l : Accepts (table save) s w p)
    (r : Accepts (table save) s w q) : p = q :=
  check_sound (checked save) l r

def callers (n : Nat) := List.replicate n 2 ++ [1, 0]
def marker (right : Bool) : Nat := if right then 4 else 3
def arm (right : Bool) : Site := if right then (6, 0) else (4, 0)
def choice (right : Bool) : Site := if right then (3, 1) else (3, 0)
def suffixWord (r : Bool) (n : Nat) := List.replicate n (t 1) ++ [t (marker r), eof]

-- Check the finite row facts together. Keep the stack equation separate
-- because it may depend on the number of outstanding callers.
private theorem push_to {m : Source} {a : Site} {xs : List Nat} {w : List Symbol}
    {path : List Site} (b : Site)
    (row : op m a = .shift b.1 none ∧ token m a ≠ eof ∧ b ∈ sites m b.1)
    (tail : Run m b (a.1 :: xs) w path) :
    Run m a xs (token m b :: w) (b :: path) :=
  .shift row.1 row.2.1 rfl row.2.2 tail

private theorem pop_to {m : Source} {a b : Site} {xs : List Nat} {w : List Symbol}
    {path : List Site} (i : Nat) (ys : List Nat)
    (row : op m a = .reduce i ∧ b ∈ sites m b.1 ∧ token m b = token m a)
    (step : reduce m a i xs = some (b.1, ys)) (tail : Run m b ys w path) :
    Run m a xs w (b :: path) :=
  .pop row.1 step row.2.1 row.2.2 tail

-- After the pivot reduction, the first b is held. Each additional b
-- consumes one more caller frame before the final x or y.
theorem unwind (r : Bool) (n : Nat) :
    ∃ path, Run (table save) (arm r) (callers (n + 1)) (suffixWord r n) path := by
  induction n with
  | zero =>
    -- The last caller selects the marker that completes its arm.
    cases r with
    | false =>
      exists [(5, 1), (10, 0), (11, 0), (8, 0)]
      apply push_to (5, 1)
      · decide +revert
      apply pop_to 2 [1, 0]
      · decide +revert
      · rfl
      apply push_to (11, 0)
      · decide +revert
      apply pop_to 0 [1, 0]
      · decide +revert
      · rfl
      exact .finish rfl rfl
    | true =>
      exists [(7, 1), (12, 0), (13, 0), (8, 0)]
      apply push_to (7, 1)
      · decide +revert
      apply pop_to 4 [1, 0]
      · decide +revert
      · rfl
      apply push_to (13, 0)
      · decide +revert
      apply pop_to 1 [1, 0]
      · decide +revert
      · rfl
      exact .finish rfl rfl
  | succ n ih =>
    -- An inner caller returns to the same arm with one fewer b.
    obtain ⟨path, tail⟩ := ih
    cases r with
    | false =>
      exists (5, 0) :: (4, 0) :: path
      apply push_to (5, 0)
      · cases save
        all_goals decide
      apply pop_to 2 (callers (n + 1))
      · cases save
        all_goals decide
      · rfl
      · exact tail
    | true =>
      exists (7, 0) :: (6, 0) :: path
      apply push_to (7, 0)
      · cases save
        all_goals decide
      apply pop_to 4 (callers (n + 1))
      · cases save
        all_goals decide
      · rfl
      · exact tail

theorem pivot (r : Bool) (n : Nat) :
    ∃ path, Run (table save) (choice r) (callers (n + 1)) (suffixWord r n) path := by
  obtain ⟨path, tail⟩ := unwind save r n
  exists arm r :: path
  cases r with
  | false =>
    apply pop_to 3 (callers (n + 1))
    · cases save
      all_goals decide
    · rfl
    · exact tail
  | true =>
    apply pop_to 5 (callers (n + 1))
    · cases save
      all_goals decide
    · rfl
    · exact tail

theorem descend (n : Nat) {q : Nat} {xs : List Nat} {z : Site} {w : List Symbol}
    {path : List Site} (src : q = 1 ∨ q = 2)
    (mem : z ∈ sites (table save) 3) (held : token (table save) z = t 1)
    (tail : Run (table save) z (List.replicate (n + 1) 2 ++ q :: xs) w path) :
    Run (table save) (q, 0) xs (List.replicate n (t 0) ++ t 2 :: t 1 :: w)
      (List.replicate n (2, 0) ++ (2, 1) :: z :: path) := by
  -- Both the entry state and the loop state shift into row 2.
  have enter (j : Nat) (start : j = 1 ∨ j = 2) (slot : Nat) (valid : slot = 0 ∨ slot = 1) :
      op (table save) (j, 0) = .shift 2 none ∧ token (table save) (j, 0) ≠ eof ∧
        (2, slot) ∈ sites (table save) 2 := by
    rcases start with rfl | rfl
    all_goals rcases valid with rfl | rfl
    all_goals cases save
    all_goals decide

  induction n generalizing q xs with
  | zero =>
    -- Shift the pivot before handing control to the chosen reduction.
    rw [← held]
    apply push_to (2, 1)
    · exact enter q src 1 (.inr rfl)
    have pivot_edge : op (table save) (2, 1) = .shift 3 none := by
      rfl
    apply Run.shift pivot_edge
    · cases save
      all_goals decide
    · rfl
    · exact mem
    · exact tail
  | succ n ih =>
    rw [List.replicate_succ', List.append_assoc] at tail
    apply push_to (2, 0)
    · exact enter q src 0 (.inl rfl)
    apply ih
    · exact .inr rfl
    · exact tail

def history (n : Nat) : List Site :=
  (0, 0) :: (1, 0) :: (List.replicate n (2, 0) ++ [(2, 1)])

/-- For each n the same shifts up to and including p lead to the same
    stack. The two successful choices share n+1 held and future b tokens.
    Take n = k to rule out any fixed k (counting the held token). -/
theorem delayed (n : Nat) (r : Bool) :
    ∃ path, Accepts (table save) 0
      (List.replicate (n + 1) 0 ++ [2] ++ List.replicate (n + 1) 1 ++ [marker r])
      (history n ++ choice r :: path) := by
  -- Both reduction sites are reachable after the same shift prefix.
  obtain ⟨path, tail⟩ := pivot save r n
  have enabled : choice r ∈ sites (table save) 3 := by
    cases r
    all_goals cases save
    all_goals decide
  have held : token (table save) (choice r) = t 1 := by
    cases r
    all_goals rfl

  exists path
  exists (0, 0)
  exists (1, 0) :: (List.replicate n (2, 0) ++ (2, 1) :: choice r :: path)
  refine ⟨?_, ?_, rfl, ?_⟩
  · simp [history]
  · cases save
    all_goals decide

  -- Remove the virtual start to expose the common descent.
  simp only [List.map_append, List.map_replicate, List.map_cons, List.map_nil,
    List.append_assoc, List.cons_append, List.nil_append]
  apply push_to (1, 0)
  · cases save
    all_goals decide
  apply descend
  · exact .inl rfl
  · exact enabled
  · exact held
  · exact tail

-- It suffices to defeat a predictor at prefixes consisting only of shifts.
-- Even the full history is available to it. The held token counts toward k.
def Predicts (k : Nat) (f : List Site → List Symbol → Site) : Prop :=
  ∀ w pre a rest, Accepts (table save) 0 w (pre ++ a :: rest) →
    (∀ p ∈ pre, ∃ d, op (table save) p = .shift d none) →
    f pre ((((3, 0) :: (w.map t ++ [eof])).drop pre.length).take k) = a

theorem no_fixed (k : Nat) (f : List Site → List Symbol → Site) : ¬ Predicts save k f := by
  intro correct
  have force (r : Bool) : f (history k) (List.replicate k (t 1)) = choice r := by
    obtain ⟨rest, path⟩ := delayed save k r
    have shifts : ∀ p ∈ history k, ∃ d, op (table save) p = .shift d none := by
      intro p mem
      simp [history, List.mem_replicate] at mem
      rcases mem with rfl | rfl | ⟨_, rfl⟩ | rfl
      · exact ⟨1, rfl⟩
      · exact ⟨2, rfl⟩
      · exact ⟨2, rfl⟩
      · exact ⟨3, rfl⟩
    have prediction := correct _ (history k) (choice r) rest path shifts
    rw [List.append_assoc (List.replicate (k + 1) 0 ++ [2]), List.map_append,
      List.append_assoc, ← List.cons_append, List.drop_left' (by simp [history]),
      List.map_append, List.map_replicate, List.replicate_succ', List.append_assoc,
      List.append_assoc, List.take_left' (by simp)] at prediction
    exact prediction
  have impossible := (force false).symm.trans (force true)
  contradiction

end Nested

namespace Hidden
open Suffix RustyLR.Encoding Nested

-- The hidden EOF conflict and a mutation with two copies of rule 2.
def source (dup : Bool) : Source := ⟨2, 1, 4, #[
  row [((3, 0), 1)], row [(t 0, 2)] [(0, 3), (1, 5), (2, 6)],
  row [] [] [(eof, [2, if dup then 2 else 3])],
  row [(eof, 4)], row [], row [] [] [(eof, [0])], row [] [] [(eof, [1])]],
  #[(0, 1), (0, 1), (1, 1), (2, 1), (3, 3)]⟩

def trace (slot dst : Nat) : List Site := [(0, 0), (1, 0), (2, slot), (dst, 0), (3, 0)]

theorem two (dup : Bool) :
    Accepts (source dup) 0 [0] (trace 0 5) ∧
    Accepts (source dup) 0 [0] (trace 1 (if dup then 5 else 6)) := by
  -- The prefix reaches the same EOF conflict in the original and mutated rows.
  have from_conflict (flag : Bool) (slot dst : Nat)
      (tail : Run (source flag) (1, 0) [0] [eof] [(2, slot), (dst, 0), (3, 0)]) :
      Accepts (source flag) 0 [0] (trace slot dst) := by
    exists (0, 0)
    exists [(1, 0), (2, slot), (dst, 0), (3, 0)]
    refine ⟨rfl, ?_, rfl, ?_⟩
    · cases flag
      all_goals decide
    apply push_to (1, 0)
    · cases flag
      all_goals decide
    · exact tail

  cases dup
  all_goals constructor
  all_goals apply from_conflict

  -- The first slot always takes rule 2. Duplicating that rule changes
  -- the second slot's destination but leaves its address distinct.
  case false.left | true.left =>
    apply push_to (2, 0)
    · decide
    apply pop_to 2 [1, 0]
    · decide
    · rfl
    apply pop_to 0 [1, 0]
    · decide
    · rfl
    exact .finish rfl rfl
  case false.right =>
    apply push_to (2, 1)
    · decide
    apply pop_to 3 [1, 0]
    · decide
    · rfl
    apply pop_to 1 [1, 0]
    · decide
    · rfl
    exact .finish rfl rfl
  case true.right =>
    apply push_to (2, 1)
    · decide
    apply pop_to 2 [1, 0]
    · decide
    · rfl
    apply pop_to 0 [1, 0]
    · decide
    · rfl
    exact .finish rfl rfl

theorem impossible (dup : Bool) (c : Certificate) : check (source dup) c ≠ true := by
  intro ok
  have eq := check_sound ok (two dup).1 (two dup).2
  simp [trace] at eq

end Hidden

-- For balance.rustylr, afterA i is a DFA's state after i+1 letters a.
-- finish q j reads j+1 letters b and EOF. This obstruction concerns the
-- two specified language families, independent of LR construction.
theorem no_finite_separator (n : Nat) (afterA : Nat → Nat) (finish : Nat → Nat → Bool)
    (bound : ∀ i, afterA i < n) (equal : ∀ i, finish (afterA i) i = true)
    (extra : ∀ i j, i < j → finish (afterA i) j = false) : False := by
  have diff (i j : Nat) (lt : i < j) : afterA i ≠ afterA j := by
    intro same
    have bad := extra i j lt
    rw [same, equal] at bad
    contradiction

  -- The separating suffix forces n + 1 distinct states.
  have distinct : ((List.range (n + 1)).map afterA).Nodup := by
    rw [List.Nodup, List.pairwise_map]
    refine List.Pairwise.imp ?_ List.nodup_range
    intro i j ne
    rcases Nat.lt_trichotomy i j with l | e | g
    · exact diff i j l
    · contradiction
    · exact (diff j i g).symm

  -- Every one of those states must fit into the same n-element range.
  have inside : (List.range (n + 1)).map afterA ⊆ List.range n := by
    intro q mem
    obtain ⟨i, _, rfl⟩ := List.mem_map.mp mem
    exact List.mem_range.mpr (bound i)
  have too_many := distinct.length_le_of_subset inside
  simp at too_many
  omega

run_cmd do
  for name in [``Suffix.unique_traces, ``Nested.unique, ``Nested.no_fixed,
      ``Hidden.impossible, ``no_finite_separator] do
    for ax in ← Lean.collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

def main : IO Unit :=
  IO.println (Lean.toJson ((Nested.table true, Nested.table false, Nested.evidence true),
    (Hidden.source false, Hidden.source true))).compress
