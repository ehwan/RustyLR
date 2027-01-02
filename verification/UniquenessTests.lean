import RustyLR.Uniqueness
import Lean

/-! Kernel checks on small real tables. uniqueness.py compares the entire
    serialized values below with fresh CLI emissions, including all flags. -/
namespace UniquenessTests
open RustyLR Encoding Suffix

def row (sh : List (Symbol × Nat) := []) (go : List (Nat × Nat) := [])
    (rd : List (Symbol × List Nat) := []) (save : Bool := true) : State :=
  ⟨(sh.map fun (t, d) => ⟨t, d, save, #[0, 0, 0]⟩).toArray,
   (go.map fun (n, d) => ⟨n, d, true, #[0, 0, 0]⟩).toArray,
   (rd.map fun (t, rs) => ⟨t, rs.toArray, false⟩).toArray, #[], none⟩

def t (i : Nat) : Symbol := (0, i)
def start := row [((3, 0), 1)]
def last (i : Nat) := row [] [] [(eof, [i])]
def deterministic (m : Source) : Certificate :=
  ⟨(List.range m.states.size).flatMap (sites m), [], []⟩

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

-- S -> A t | B t | X t Dead | z. A, B and X all derive p.
-- Only X has priority 2. Dead -> z Dead.
def baseline : Source := ⟨4, 1, 6, #[start,
  row [(t 0, 2), (t 2, 3)] [(0, 4), (1, 6), (2, 8), (3, 10)],
  row [] [] [(t 1, [6])], last 3, row [(eof, 5)], row [],
  row [(t 1, 7)], last 0, row [(t 1, 9)], last 1, row [(t 1, 11)],
  row [(t 2, 12)] [(4, 14)], row [(t 2, 12)] [(4, 13)], last 7, last 2],
  #[(0, 2), (0, 2), (0, 3), (0, 1), (1, 1), (2, 1), (3, 1), (4, 2), (5, 3)]⟩

-- After the old productivity pass and reachability pruning.
def pruned : Source := ⟨4, 1, 4, #[start,
  row (save := false) [(t 0, 2), (t 2, 3)] [(0, 3), (1, 5), (2, 7)],
  row [] [] [(t 1, [3, 4])], row [(eof, 4)], row [],
  row (save := false) [(t 1, 6)], last 0, row (save := false) [(t 1, 8)], last 1],
  #[(0, 2), (0, 2), (0, 1), (1, 1), (2, 1), (3, 3)]⟩

theorem before_unique : Unique baseline :=
  replay_sound (c := deterministic baseline) (by decide +kernel)

def path (i d : Nat) : List Site := [(0, 0), (1, 0), (2, i), (d, 0), (d + 1, 0), (3, 0)]

theorem two : Accepts pruned 0 [0, 1] (path 0 5) ∧ Accepts pruned 0 [0, 1] (path 1 7) := by
  constructor
  · exact ⟨(0, 0), _, rfl, by decide, rfl,
      .shift (d := 1) (f := none) (b := (1, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 2) (f := none) (b := (2, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 3) (d := 5) (ys := [1, 0]) (b := (5, 0)) rfl rfl (by decide) rfl
      (.shift (d := 6) (f := none) (b := (6, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 0) (d := 3) (ys := [1, 0]) (b := (3, 0)) rfl rfl (by decide) rfl
      (.finish (d := 4) (f := none) rfl rfl)))))⟩
  · exact ⟨(0, 0), _, rfl, by decide, rfl,
      .shift (d := 1) (f := none) (b := (1, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 2) (f := none) (b := (2, 1)) rfl (by decide) rfl (by decide)
      (.pop (i := 4) (d := 7) (ys := [1, 0]) (b := (7, 0)) rfl rfl (by decide) rfl
      (.shift (d := 8) (f := none) (b := (8, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 1) (d := 3) (ys := [1, 0]) (b := (3, 0)) rfl rfl (by decide) rfl
      (.finish (d := 4) (f := none) rfl rfl)))))⟩

theorem no_transfer (g : Refinement.Graph) (ts : Array (Nat × List Nat)) (ns : Array (Option Nat)) :
    Refinement.check ⟨baseline, pruned, ts, ns⟩ g ≠ true := by
  intro h
  have bad := Refinement.preserves h before_unique two.1 two.2
  contradiction

-- The same list before and after rotating, initializing and folding it.
-- Comma, semicolon and e have numbers 0, 1 and 2.
def right : Source := ⟨4, 1, 3, #[start,
  row [(t 2, 2)] [(0, 5), (1, 7)], row [(t 0, 3)] [] [(t 1, [1])],
  row [(t 2, 2)] [(1, 4)], row [] [] [(t 1, [2])],
  row [(eof, 6)], row [], row [(t 1, 8)], last 0],
  #[(0, 2), (1, 1), (1, 3), (2, 3)]⟩

-- Work before pruning. The old reduction rows 2 and 7 remain in the
-- table but are unreachable after folding. The final encoding has 7 rows.
def left : Source := {right with states := #[start,
  ⟨#[⟨t 2, 5, false, #[4, 1, 0]⟩], #[⟨0, 3, true, #[0, 0, 0]⟩, ⟨1, 5, true, #[0, 0, 0]⟩], #[], #[], none⟩,
  row [] [] [(t 0, [1]), (t 1, [1])], row [(eof, 4)], row [],
  row (save := false) [(t 0, 6), (t 1, 8)],
  ⟨#[⟨t 2, 5, false, #[3, 2, 1]⟩], #[], #[], #[], none⟩,
  row [] [] [(t 0, [2]), (t 1, [2])], last 0]}

def listModel : Refinement.Model := ⟨right, left, #[], #[some 0, some 1, some 2]⟩
def graph : Refinement.Graph :=
  [((1, 1), (0, 0)), ((7, 5), (1, 1)), ((8, 8), (7, 5)), ((5, 3), (1, 1))]

theorem list_preserved : Unique right → Unique left :=
  Refinement.preserves (p := listModel) (g := graph) (by decide +kernel)

theorem list_unique : Unique left :=
  list_preserved (replay_sound (c := deterministic right) (by decide +kernel))

-- Deleting the recursive return breaks only later iterations.
def broken := {right with states := right.states.set! 3 (row [(t 2, 2)])}

theorem refused : Refinement.check {listModel with before := broken} graph = false ∧
    Refinement.check listModel graph.tail = false := by
  decide +kernel

-- S -> K s | K t | z | q Dead, K -> L, L -> p, Unused -> u, Dead -> r Dead.
-- Real terminal numbers are p q r s t u z, followed by the fallback.
def original : Source := ⟨8, 1, 6, #[start,
  row [(t 0, 2), (t 1, 3), (t 6, 7)] [(0, 8), (1, 10), (2, 13)],
  row [] [] [(t 3, [5]), (t 4, [5])], row [(t 2, 4)] [(4, 6)], row [(t 2, 4)] [(4, 5)],
  last 7, last 3, last 2, row [(eof, 9)], row [],
  row [(t 3, 11), (t 4, 12)], last 0, last 1, row [] [] [(t 3, [4]), (t 4, [4])]],
  #[(0, 2), (0, 2), (0, 1), (0, 2), (1, 1), (2, 1), (3, 1), (4, 2), (5, 3)]⟩

-- The optimized shift on z also takes the final reduction. Both s and t
-- use one shift, but expose different old rows when S reduces.
def compacted : Source := ⟨4, 1, 2, #[start,
  row (save := false) [(t 0, 2), (t 3, 5)] [(0, 5)],
  row (save := false) [(t 2, 3)], last 0, last 1, row [(eof, 6)], row []],
  #[(0, 2), (0, 1), (1, 3)]⟩

def compactModel : Refinement.Model :=
  ⟨original, compacted, #[(0, []), (7, [1, 2, 5]), (3, [4]), (6, [])], #[some 0, some 5]⟩

def compactGraph : Refinement.Graph :=
  [((1, 1), (0, 0)), ((10, 2), (1, 1)), ((8, 5), (1, 1)), ((11, 3), (10, 2)), ((12, 3), (10, 2))]

theorem compact_preserved : Unique original → Unique compacted :=
  Refinement.preserves (p := compactModel) (g := compactGraph) (by decide +kernel)

theorem compact_unique : Unique compacted :=
  compact_preserved (replay_sound (c := deterministic original) (by decide +kernel))

-- The last edge concerns only t. Pretending the merged class contains
-- only s would wrongly discharge this check. Transfer derives the full
-- partition from the two validated emissions and requires coverage.
theorem all_preimages :
    Refinement.check compactModel compactGraph.dropLast = false ∧
    Refinement.check {compactModel with classes := compactModel.classes.set! 2 (3, [])}
      compactGraph.dropLast = true := by
  decide +kernel

-- An artificial duplicate of one rule is stronger than a pair of
-- different rules returning the same value. Even the two traces coincide.
def copies (ids : List Nat) : Source :=
  ⟨1, 1, 2, #[start, row [(t 0, 2)] [(0, 3)], row [] [] [(eof, ids)], row [(eof, 4)], row []],
    #[(0, 1), (1, 3)]⟩

def trace : DFS.Trace := [.shift, .shift, .reduce 0, .shift]
def input : DFS.Config := ⟨[(0, 0)], [3, 0, 2], []⟩

theorem repeated :
    DFS.initial (copies [0, 0]) 0 [0] = some input ∧
    Multiplicity.aligned (copies [0, 0]) = true ∧
    DFS.paths (DFS.control (copies [0]) (copies [0]).states) 5 input = [trace] ∧
    DFS.paths (DFS.control (copies [0, 0]) (copies [0, 0]).states) 5 input = [trace, trace] := by
  refine ⟨rfl, ?_⟩
  decide +kernel

theorem no_duplicates (c : Certificate) (entries : List Callers.Entry) :
    Callers.check (copies [0, 0]) c entries ≠ true := by
  intro h
  have le := Multiplicity.bound repeated.2.1 (Callers.check_sound h) repeated.1 5
  rw [repeated.2.2.2] at le
  contradiction

-- This lemma applies the multiplicity theorem to the actual folded list
-- for every start, class stream and depth, without executing an iterator.
theorem list_count {s : Nat} {xs : List Nat} {c : DFS.Config}
    (initial : DFS.initial left s xs = some c) (d : Nat) :
    (DFS.paths (DFS.control left left.states) d c).length ≤ 1 :=
  Multiplicity.bound (m := left) (by decide +kernel) list_unique initial d

run_cmd do
  for name in [``before_unique, ``two, ``no_transfer, ``list_preserved, ``list_unique, ``refused,
      ``compact_preserved, ``compact_unique, ``all_preimages, ``repeated, ``no_duplicates, ``list_count] do
    for ax in ← Lean.collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

end UniquenessTests

open UniquenessTests

def main : IO Unit :=
  IO.println (Lean.toJson (#[baseline, pruned, right, left, original, compacted],
    compactModel.classes.map (fun (x, xs) => x :: xs), compactGraph)).compress
