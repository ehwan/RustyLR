import Lean
import Bridge

open RustyLR

/-! check.py compares this entire small instance with fresh Rust rows.
    Columns a, b, p, x, y have indices 0, 1, 2, 3, 4 respectively. -/
namespace Nested
open Suffix RustyLR.Encoding

def t (i : Nat) : Symbol := (0,i)
def row (sh : List (Symbol × Nat) := []) (go : List (Nat × Nat) := [])
    (rd : List (Symbol × List Nat) := []) (save : Bool := true) : State :=
  ⟨(sh.map fun (a,d) => ⟨a,d,save,#[0,0,0]⟩).toArray,
   (go.map fun (n,d) => ⟨n,d,true,#[0,0,0]⟩).toArray,
   (rd.map fun (a,rs) => ⟨a,rs.toArray,false⟩).toArray, #[],none⟩

-- All three optimizers drop real-token payloads in this grammar.
-- The virtual start and EOF still push. Both tables share the proof.
variable (save : Bool)

def table (save : Bool) : Source := ⟨6,1,4,#[
  row [((3,0),1)],
  row (save := save) [(t 0,2),(t 2,3)] [(0,8),(1,10),(2,12)],
  row (save := save) [(t 0,2),(t 2,3)] [(1,4),(2,6)],
  row [] [] [(t 1,[3,5]),(t 3,[3]),(t 4,[5])],
  row (save := save) [(t 1,5)], row [] [] [(t 1,[2]),(t 3,[2])],
  row (save := save) [(t 1,7)], row [] [] [(t 1,[4]),(t 4,[4])],
  row [(eof,9)], row [],
  row (save := save) [(t 3,11)], row [] [] [(eof,[0])],
  row (save := save) [(t 4,13)], row [] [] [(eof,[1])]],
  #[(0,2),(0,2),(1,3),(1,1),(2,3),(2,1),(3,3)]⟩

def evidence : Certificate :=
  ⟨(List.range (table save).states.size).flatMap (sites (table save)),
   [((3,0),(3,1)), ((4,0),(3,1)), ((4,0),(6,0)), ((5,0),(7,0)), ((4,0),(7,0))], []⟩

set_option maxRecDepth 4096 in
theorem checked : check (table save) (evidence save) = true := by cases save <;> decide

theorem unique {s w p q} (l : Accepts (table save) s w p) (r : Accepts (table save) s w q) : p = q :=
  check_sound (checked save) l r

def callers (n : Nat) := List.replicate n 2 ++ [1,0]
def marker (right : Bool) : Nat := if right then 4 else 3
def arm (right : Bool) : Site := if right then (6,0) else (4,0)
def choice (right : Bool) : Site := if right then (3,1) else (3,0)
def suffixWord (r : Bool) (n : Nat) := List.replicate n (t 1) ++ [t (marker r),eof]

-- After the pivot reduction, the first b is held. Each additional b
-- consumes one more caller frame before the final x or y.
theorem unwind (r : Bool) (n : Nat) :
    ∃ path, Run (table save) (arm r) (callers (n+1)) (suffixWord r n) path := by
  induction n with
  | zero =>
    cases r
    · exact ⟨_, .shift (f := none) (d := 5) (b := (5,1)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 2) (d := 10) (ys := [1,0]) (b := (10,0)) rfl rfl (by cases save <;> decide) rfl
        (.shift (f := none) (d := 11) (b := (11,0)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 0) (d := 8) (ys := [1,0]) (b := (8,0)) rfl rfl (by cases save <;> decide) rfl
        (.finish (f := none) (d := 9) rfl rfl))))⟩
    · exact ⟨_, .shift (f := none) (d := 7) (b := (7,1)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 4) (d := 12) (ys := [1,0]) (b := (12,0)) rfl rfl (by cases save <;> decide) rfl
        (.shift (f := none) (d := 13) (b := (13,0)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 1) (d := 8) (ys := [1,0]) (b := (8,0)) rfl rfl (by cases save <;> decide) rfl
        (.finish (f := none) (d := 9) rfl rfl))))⟩
  | succ n ih =>
    obtain ⟨path,tail⟩ := ih
    cases r
    · exact ⟨_, .shift (f := none) (d := 5) (b := (5,0)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 2) (d := 4) (b := (4,0)) rfl rfl (by cases save <;> decide) rfl tail)⟩
    · exact ⟨_, .shift (f := none) (d := 7) (b := (7,0)) rfl (by cases save <;> decide) rfl (by cases save <;> decide)
        (.pop (i := 4) (d := 6) (b := (6,0)) rfl rfl (by cases save <;> decide) rfl tail)⟩

theorem pivot (r : Bool) (n : Nat) :
    ∃ path, Run (table save) (choice r) (callers (n+1)) (suffixWord r n) path := by
  obtain ⟨_,tail⟩ := unwind save r n
  cases r
  · exact ⟨_, .pop (i := 3) (d := 4) (b := (4,0)) rfl rfl (by cases save <;> decide) rfl tail⟩
  · exact ⟨_, .pop (i := 5) (d := 6) (b := (6,0)) rfl rfl (by cases save <;> decide) rfl tail⟩

theorem descend (n : Nat) {q xs z w path} (src : q = 1 ∨ q = 2)
    (mem : z ∈ sites (table save) 3) (held : token (table save) z = t 1)
    (tail : Run (table save) z (List.replicate (n+1) 2 ++ q :: xs) w path) :
    Run (table save) (q,0) xs (List.replicate n (t 0) ++ t 2 :: t 1 :: w)
      (List.replicate n (2,0) ++ (2,1) :: z :: path) := by
  have sh : op (table save) (q,0) = .shift 2 none := by rcases src with rfl|rfl <;> rfl
  have more : token (table save) (q,0) ≠ eof := by rcases src with rfl|rfl <;> cases save <;> decide
  induction n generalizing q xs with
  | zero =>
    rw [← held]
    exact .shift (b := (2,1)) sh more rfl (by cases save <;> decide) (.shift (f := none) (d := 3) rfl (by cases save <;> decide) rfl mem tail)
  | succ n ih =>
    rw [List.replicate_succ',List.append_assoc] at tail
    have h := ih (q := 2) (xs := q :: xs) (.inr rfl) tail rfl (by cases save <;> decide)
    exact .shift (b := (2,0)) sh more rfl (by cases save <;> decide) h

def history (n : Nat) : List Site :=
  (0,0) :: (1,0) :: (List.replicate n (2,0) ++ [(2,1)])

/-- For each n the same shifts up to and including p lead to the same
    stack. The two successful choices share n+1 held and future b tokens.
    Take n = k to rule out any fixed k (counting the held token). -/
theorem delayed (n : Nat) (r : Bool) :
    ∃ path, Accepts (table save) 0
      (List.replicate (n+1) 0 ++ [2] ++ List.replicate (n+1) 1 ++ [marker r])
      (history n ++ choice r :: path) := by
  obtain ⟨path,tail⟩ := pivot save r n
  have h := descend save n (q := 1) (xs := [0]) (z := choice r) (.inl rfl)
    (by cases r <;> cases save <;> decide) (by cases r <;> rfl) tail
  refine ⟨path,(0,0),(1,0) :: (List.replicate n (2,0) ++ (2,1) :: choice r :: path),
    ?_,by cases save <;> decide,rfl,?_⟩
  · simp [history]
  · simp only [List.map_append,List.map_replicate,List.map_cons,List.map_nil,
      List.append_assoc,List.cons_append,List.nil_append]
    exact .shift (f := none) (d := 1) (b := (1,0)) rfl (by cases save <;> decide) rfl (by cases save <;> decide) h

-- It suffices to defeat a predictor at prefixes consisting only of shifts.
-- Even the full history is available to it. The held token counts toward k.
def Predicts (k : Nat) (f : List Site → List Symbol → Site) : Prop :=
  ∀ w pre a rest, Accepts (table save) 0 w (pre ++ a :: rest) →
    (∀ p ∈ pre, ∃ d, op (table save) p = .shift d none) →
    f pre ((((3,0) :: (w.map t ++ [eof])).drop pre.length).take k) = a

theorem no_fixed (k : Nat) (f : List Site → List Symbol → Site) : ¬ Predicts save k f := by
  intro correct
  have force (r : Bool) : f (history k) (List.replicate k (t 1)) = choice r := by
    obtain ⟨rest,path⟩ := delayed save k r
    have shifts : ∀ p ∈ history k, ∃ d, op (table save) p = .shift d none := by
      intro p mem
      simp [history,List.mem_replicate] at mem
      rcases mem with rfl | rfl | ⟨_,rfl⟩ | rfl
      · exact ⟨1,rfl⟩
      · exact ⟨2,rfl⟩
      · exact ⟨2,rfl⟩
      · exact ⟨3,rfl⟩
    have h := correct _ _ _ _ path shifts
    rw [List.append_assoc (List.replicate (k+1) 0 ++ [2]), List.map_append,
      List.append_assoc, ← List.cons_append, List.drop_left' (by simp [history]),
      List.map_append,List.map_replicate,List.replicate_succ',List.append_assoc,
      List.append_assoc,List.take_left' (by simp)] at h
    exact h
  have impossible := (force false).symm.trans (force true)
  contradiction

end Nested

namespace Hidden
open Suffix RustyLR.Encoding Nested

-- The hidden EOF conflict and a mutation with two copies of rule 2.
def source (dup : Bool) : Source := ⟨2,1,4,#[
  row [((3,0),1)], row [(t 0,2)] [(0,3),(1,5),(2,6)],
  row [] [] [(eof,[2,if dup then 2 else 3])],
  row [(eof,4)], row [], row [] [] [(eof,[0])], row [] [] [(eof,[1])]],
  #[(0,1),(0,1),(1,1),(2,1),(3,3)]⟩

def trace (slot dst : Nat) : List Site := [(0,0),(1,0),(2,slot),(dst,0),(3,0)]

theorem two (dup : Bool) :
    Accepts (source dup) 0 [0] (trace 0 5) ∧
    Accepts (source dup) 0 [0] (trace 1 (if dup then 5 else 6)) := by
  cases dup <;> constructor
  all_goals
    refine ⟨(0,0),_,rfl,by decide,rfl,?_⟩
    refine .shift (f := none) (d := 1) (b := (1,0)) rfl (by decide) rfl (by decide) ?_
    first
    | refine .shift (f := none) (d := 2) (b := (2,0)) rfl (by decide) rfl (by decide) ?_
    | refine .shift (f := none) (d := 2) (b := (2,1)) rfl (by decide) rfl (by decide) ?_
    first
    | refine .pop (i := 2) (d := 5) (ys := [1,0]) rfl rfl (by decide) rfl ?_
      refine .pop (i := 0) (d := 3) (ys := [1,0]) rfl rfl (by decide) rfl ?_
    | refine .pop (i := 3) (d := 6) (ys := [1,0]) rfl rfl (by decide) rfl ?_
      refine .pop (i := 1) (d := 3) (ys := [1,0]) rfl rfl (by decide) rfl ?_
    exact .finish (f := none) (d := 4) rfl rfl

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
    rw [same,equal] at bad
    contradiction
  have distinct : ((List.range (n+1)).map afterA).Nodup := by
    rw [List.Nodup,List.pairwise_map]
    apply List.Pairwise.imp _ List.nodup_range
    intro i j ne
    rcases Nat.lt_trichotomy i j with l | e | g
    · exact diff i j l
    · contradiction
    · exact (diff j i g).symm
  have tooMany := distinct.length_le_of_subset (l₂ := List.range n) (by
    intro q mem
    obtain ⟨i,_,rfl⟩ := List.mem_map.mp mem
    exact List.mem_range.mpr (bound i))
  simp at tooMany
  omega

run_cmd do
  for name in [``Suffix.unique_traces, ``Nested.unique, ``Nested.no_fixed,
      ``Hidden.impossible, ``no_finite_separator] do
    for ax in ← Lean.collectAxioms name do
      unless #[``propext,``Classical.choice,``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

def main : IO Unit := IO.println (Lean.toJson
  ((Nested.table true,Nested.table false,Nested.evidence true),(Hidden.source false, Hidden.source true))).compress
