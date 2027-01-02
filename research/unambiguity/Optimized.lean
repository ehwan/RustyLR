import Lean
import Merge

open RustyLR

/-! check.py exports these two concrete symbol tables. Quoting the
    computed expansions only supplies candidate terms. The kernel
    independently reduces both expansions and the positive replay. -/
open Suffix Lean RustyLR Encoding
namespace Optimized

deriving instance ToExpr for Shift
deriving instance ToExpr for Goto
deriving instance ToExpr for Reduction
deriving instance ToExpr for Chain
deriving instance ToExpr for State
deriving instance ToExpr for Source
deriving instance ToExpr for Certificate

elab "fixtures" : term => do
  let json ← IO.ofExcept (Json.parse (← IO.FS.readFile "target/optimized.replay.jsonl"))
  let (data, c) ← IO.ofExcept (fromJson? (α := Array (String × Json) × Certificate) json)
  let v ← IO.ofExcept (data.back!.2.getObjVal? "source")
  let s ← IO.ofExcept (fromJson? (α := Source) v)
  let bad ← IO.ofExcept (fromJson? (α := Source) (← IO.ofExcept
    (Json.parse (← IO.FS.readFile "target/overlap.json"))))
  let m ← IO.ofExcept (expandSource s)
  let b ← IO.ofExcept (expandSource bad)
  return toExpr ((s, m, c), (bad, b))

def samples : (Source × Source × Certificate) × (Source × Source) := fixtures
abbrev raw := samples.1.1
abbrev table := samples.1.2.1
abbrev overlap := samples.2.2

set_option maxRecDepth 8192
set_option maxHeartbeats 2000000

theorem checked : raw.states.size = 26 ∧ table.states.size = 32 ∧
    (expandSource raw).toOption = some table ∧ Suffix.replay table samples.1.2.2 = true ∧
    (expandSource samples.2.1).toOption = some overlap := by
  decide +kernel

theorem unique : Unique table := replay_sound checked.2.2.2.1

-- Start 1 is Fork. p k u v x has classes 11, 8, 12, 13, 14.
-- The two chains both end in x in the overlapping fixture.
def path (i d : Nat) : List Site :=
  [(0, 1), (21, 0), (22, 0), (23, i), (d, 0), (d + 1, 0), (d + 2, 0), (d + 3, 0), (19, 0)]

theorem two : Accepts overlap 1 [11, 8, 12, 13, 14] (path 0 24) ∧
              Accepts overlap 1 [11, 8, 12, 13, 14] (path 1 28) := by
  constructor
  all_goals
    refine ⟨(0, 1), _, rfl, by decide, rfl, ?_⟩
    refine .shift (d := 21) (f := none) (b := (21, 0)) rfl (by decide) rfl (by decide) ?_
    refine .shift (d := 22) (f := none) (b := (22, 0)) rfl (by decide) rfl (by decide) ?_
  · exact .shift (d := 23) (f := none) (b := (23, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 8) (d := 24) (ys := [21, 0]) (b := (24, 0)) rfl rfl (by decide) rfl
      (.shift (d := 25) (f := none) (b := (25, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 26) (f := none) (b := (26, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 27) (f := none) (b := (27, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 6) (d := 19) (ys := [21, 0]) (b := (19, 0)) rfl rfl (by decide) rfl
      (.finish (d := 20) (f := none) rfl rfl))))))
  · exact .shift (d := 23) (f := none) (b := (23, 1)) rfl (by decide) rfl (by decide)
      (.pop (i := 9) (d := 28) (ys := [21, 0]) (b := (28, 0)) rfl rfl (by decide) rfl
      (.shift (d := 29) (f := none) (b := (29, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 30) (f := none) (b := (30, 0)) rfl (by decide) rfl (by decide)
      (.shift (d := 31) (f := none) (b := (31, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 7) (d := 19) (ys := [21, 0]) (b := (19, 0)) rfl rfl (by decide) rfl
      (.finish (d := 20) (f := none) rfl rfl))))))

theorem impossible (c : Certificate) : check overlap c ≠ true := by
  intro ok
  have eq := check_sound ok two.1 two.2
  simp [path] at eq

-- Start 0 accepts f e (, e)* ; . The list frame is 11. An append
-- discards the separator frame 12, restoring the same stack.
def ending : Nat → List Nat
  | 0 => [3]
  | n + 1 => 0 :: 6 :: ending n

theorem list_tail (n : Nat) :
    ∃ a w path, a ∈ sites table 11 ∧ (ending n).map (0, ·) ++ [eof] = token table a :: w ∧
      Run table a [10, 1, 0] w path := by
  induction n with
  | zero =>
    exact ⟨(11, 1), [eof], _, by decide, rfl,
      .pop (i := 13) (d := 13) (ys := [10, 1, 0]) (b := (13, 0)) rfl rfl (by decide) rfl
      (.shift (d := 14) (f := none) (b := (14, 0)) rfl (by decide) rfl (by decide)
      (.pop (i := 3) (d := 19) (ys := [1, 0]) (b := (19, 0)) rfl rfl (by decide) rfl
      (.finish (d := 20) (f := none) rfl rfl)))⟩
  | succ n ih =>
    obtain ⟨a, w, p, mem, h, tail⟩ := ih
    refine ⟨(11, 0), _, _, by decide, ?_,
      .shift (d := 12) (f := none) (b := (12, 0)) rfl (by decide) rfl (by decide)
        (.shift (d := 11) (f := some 1) (ys := [10, 1, 0]) rfl (by decide) rfl mem tail)⟩
    simp only [ending, List.map_cons, List.cons_append, h]
    rfl

theorem folded (n : Nat) : ∃ p, Accepts table 0 (7 :: 6 :: ending n) p := by
  obtain ⟨a, w, p, mem, h, tail⟩ := list_tail n
  refine ⟨_, (0, 0), (1, 2) :: (10, 0) :: a :: p, rfl, by decide, rfl, ?_⟩
  simp only [List.map_cons, List.cons_append, h]
  exact .shift (d := 1) (f := none) (b := (1, 2)) rfl (by decide) rfl (by decide)
    (.shift (d := 10) (f := none) (b := (10, 0)) rfl (by decide) rfl (by decide)
    (.shift (d := 11) (f := none) rfl (by decide) rfl mem tail))

run_cmd do
  for name in [``unique, ``impossible, ``folded] do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

end Optimized

-- The merged fixture needs the earlier rows. The quoted model, composed
-- image and earlier certificate are all checked against the final rows.
namespace CheckedMerge
-- Quote only data. Rebuild the predecessor map with its completeness
-- proof, which is now a mandatory component of every lookahead model.
abbrev Parts := Array State × Array State × Array (Option Symbol)

elab "mergedFixture" : term => do
  let v ← IO.ofExcept (Json.parse (← IO.FS.lines "target/merged.replay.jsonl")[0]!)
  let (data, c) ← IO.ofExcept (fromJson? (α := Array (String × Json) × Json) v)
  let cert ← IO.ofExcept (fromJson? (α := Certificate) (← IO.ofExcept (c.getObjVal? "beforeMerge")))
  let raw ← IO.ofExcept (fromJson? (α := Source) (← IO.ofExcept (data.back!.2.getObjVal? "source")))
  let m ← IO.ofExcept (expandSource raw)
  let ts := data.filter (fun e => e.1 == "table")
  let w ← IO.ofExcept (fromJson? (α := Tables.Witness) ts[2]!.2)
  let compression ← IO.ofExcept (fromJson? (α := Tables.Witness) ts[3]!.2)
  let (_, _, g) ← IO.ofExcept (Tables.prepare compression)
  let f := w.image.map fun q => q.bind fun (i, _) => g[i]?.join
  let model ← IO.ofExcept (Lookahead.prepare m.rules w)
  return toExpr (raw, m, (model.before, model.rows, model.witness), f, cert)

def sample : Source × Source × Parts × Tables.Image × Certificate := mergedFixture
abbrev physical := sample.1
abbrev final := sample.2.1
abbrev parts := sample.2.2.1
def model := { Lookahead.ordinary final.rules parts.2.1 with
  before := parts.1, witness := parts.2.2 }
abbrev image := sample.2.2.2.1
abbrev evidence := sample.2.2.2.2

set_option maxRecDepth 8192
set_option maxHeartbeats 3000000

open Lookahead

-- The verifier stores predecessor lists in a hash map. Expose just a
-- lookup as a fold for kernel evaluation, retaining the insertion order.
private def arcs (rows : Array State) : List (Nat × Nat) :=
  (List.range rows.size).flatMap fun q =>
    let r := rows[q]?.getD default
    r.shifts.toList.map (fun e => (q, e.dst)) ++ r.gotos.toList.map (fun e => (q, e.dst))

private def add (p : Std.HashMap Nat (List Nat)) (edge : Nat × Nat) :=
  p.insert edge.2 (edge.1 :: p.getD edge.2 [])

private def collect (q : Nat) (xs : List Nat) (edge : Nat × Nat) :=
  if edge.2 == q then edge.1 :: xs else xs

private theorem lookup (xs : List (Nat × Nat)) (p : Std.HashMap Nat (List Nat)) (q : Nat) :
    (xs.foldl add p).getD q [] = xs.foldl (collect q) (p.getD q []) := by
  induction xs generalizing p with
  | nil =>
    rfl
  | cons e xs ih =>
    rw [List.foldl_cons, List.foldl_cons, ih]
    by_cases h : e.2 = q
    all_goals simp [add, collect, Std.HashMap.getD_insert, h]

private def parents (m : Model) (q : Nat) := (arcs m.rows).foldl (collect q) []

private theorem parents_eq (m : Model) : m.pred = parents m := by
  funext q
  unfold Model.pred
  rw [m.complete]
  change ((arcs m.rows).foldl add ∅).getD q [] = _
  rw [lookup]
  simp [parents]

private def atDepth (m : Model) : Nat → List Nat → List Nat
  | 0, xs => xs
  | k + 1, xs => atDepth m k (xs.flatMap (parents m)).eraseDups

private def hasFrames (m : Model) : Nat → List Nat → Bool
  | 0, _ => true
  | k + 1, xs => xs.all (fun q => !(parents m q).isEmpty) &&
      hasFrames m k (xs.flatMap (parents m)).eraseDups

private theorem depth_eq (m : Model) (k : Nat) (xs : List Nat) : layer m k xs = atDepth m k xs := by
  induction k generalizing xs with
  | zero =>
    rfl
  | succ _ ih =>
    rw [layer, atDepth, parents_eq, ih]

private theorem frames_eq (m : Model) (k : Nat) (xs : List Nat) :
    safePop m k xs = hasFrames m k xs := by
  induction k generalizing xs with
  | zero =>
    rfl
  | succ _ ih =>
    rw [safePop, hasFrames, parents_eq, ih]

-- For this grammar the immediate successors of the two additions
-- already form a closed set. Use extensional membership so the kernel
-- need not evaluate the hash table implementation.
def dead := (changes model).flatMap (·.next model)

private theorem tabulate (xs : List Node) (p : Node → Bool) :
    (Std.HashSet.ofList xs).toList.all p = xs.all p := by
  rw [Bool.eq_iff_iff]
  simp only [List.all_eq_true, Std.HashSet.mem_toList, Std.HashSet.mem_ofList, List.contains_iff_mem]

private theorem contains (xs : List Node) :
    (Std.HashSet.ofList xs).contains = xs.contains := by
  funext x
  rw [Bool.eq_iff_iff, Std.HashSet.contains_iff_mem, Std.HashSet.mem_ofList]

theorem closure_ok : Lookahead.closed model (changes model) (Std.HashSet.ofList dead) = true := by
  unfold Lookahead.closed
  rw [tabulate]
  unfold seedOk nodeOk
  simp only [contains, dead, Seed.next, Node.next, valid, targets, depth_eq, frames_eq]
  decide +kernel

theorem checked : (expandSource physical).toOption = some final ∧
    Merge.checkLift final model image evidence = true := by
  unfold Merge.checkLift Merge.connected Merge.links Merge.compatible
  simp only [parents_eq]
  decide +kernel

-- Corrupt the composed map or remove the original rows after decoding.
theorem broken : Merge.checkLift final model (image.set! 20 (some 12)) evidence = false ∧
    Merge.checkLift final {model with before := #[]}
      image evidence = false := by
  unfold Merge.checkLift Merge.connected Merge.links Merge.compatible
  simp only [parents_eq]
  decide +kernel

theorem unique : Unique final := by
  have keep : Merge.Kept model :=
    fun _ _ _ _ _ => (same_plans closure_ok (by decide +kernel) ..).mpr
  intro _ _ _ _ left right
  exact Merge.lift_sound keep checked.2 left right

-- A finite obstruction to every direct certificate, independent of
-- the proposal algorithm. Both sides can choose the same abstract
-- caller after the digit, then synchronize through x and EOF.
private def obstruction (p : Pair) : List Pair → Bool
  | [] => !safe final p
  | q :: qs => (successors final p).contains q && obstruction q qs

private theorem excluded {c : Certificate} {p : Pair} {ps : List Pair}
    (ok : Suffix.check final c = true)
    (bad : obstruction p ps = true) (mem : p ∈ c.apart) : False := by
  induction ps generalizing p with
  | nil =>
    obtain ⟨a, b⟩ := p
    have safe := (Suffix.closed ok mem).1
    simp [obstruction, safe] at bad
  | cons q qs ih =>
    -- Closure puts the next pair in the same certificate.
    obtain ⟨a, b⟩ := p
    have step := (Suffix.closed ok mem).2
    simp only [obstruction, Bool.and_eq_true, List.contains_iff_mem] at bad
    exact ih bad.2 (step q bad.1)

def splitPair : Pair := ((3, 0), (3, 1))
def joint : Pair := ((6, 0), (15, 0))
def collision : List Pair :=
  [((7, 0), (16, 0)), ((8, 0), (17, 0)), ((9, 0), (18, 0)), ((10, 0), (18, 0)),
   ((10, 0), (19, 0)), ((11, 1), (11, 1)), ((13, 0), (11, 1)), ((13, 0), (13, 0)),
   ((14, 0), (14, 0)), ((4, 0), (14, 0)), ((4, 0), (4, 0))]

theorem no_direct (c : Certificate) : Suffix.check final c ≠ true := by
  intro ok
  have parts := ok
  simp only [Suffix.check, Bool.and_eq_true] at parts
  have root : (0, 0) ∈ c.live := List.contains_iff_mem.mp
    (List.all_eq_true.mp parts.1.1.1.1 (0, 0) (by decide))
  have p := live_next ok root (b := (1, 0)) (by decide)
  have k := live_next ok p (b := (2, 0)) (by decide)
  have fork := live_next ok k (b := (3, 0)) (by decide)
  have first : covered c splitPair = true := List.all_eq_true.mp parts.1.1.2 splitPair
    (List.mem_flatMap.mpr ⟨_, fork, by decide⟩)
  have bad : obstruction joint collision = true := by
    decide +kernel
  rcases Bool.or_eq_true_iff.mp first with sep | linked
  · exact excluded (p := splitPair) (ps := ((6, 0), (3, 1)) :: joint :: collision)
      ok (by decide +kernel) (List.contains_iff_mem.mp sep)
  · have choices := List.all_eq_true.mp parts.1.2 splitPair (List.contains_iff_mem.mp linked)
    rw [show sharedNext final splitPair = some [joint] by decide] at choices
    have next : covered c joint = true := by
      simpa using choices
    rcases Bool.or_eq_true_iff.mp next with sep | linked
    · exact excluded ok bad (List.contains_iff_mem.mp sep)
    · have forced := List.all_eq_true.mp parts.1.2 joint (List.contains_iff_mem.mp linked)
      rw [show sharedNext final joint = none by decide] at forced
      contradiction

run_cmd do
  for name in [``unique, ``no_direct, ``broken] do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

end CheckedMerge

namespace Alias
open Transport

-- Artificial graph testing the scope of checkRows alone. A real emission
-- must additionally justify the creation of this fold in Early.check.
def loop (d stop : Nat) : Tables.Row :=
  ⟨(#[], #[]), #[(.shift (0, 0) false #[3, 0, 0], d), (.shift eof true #[0, 0, 0], stop)]⟩
def root : Tables.Row := ⟨(#[], #[]), #[(.shift (3, 0) true #[0, 0, 0], 1)]⟩
def stop : Tables.Row := ⟨(#[], #[]), #[]⟩
def graph : Tables.Table := #[root, loop 2 3, loop 2 3, stop]
def compact : Tables.Table := #[root, loop 1 2, stop]
def image : Tables.Image := #[some 0, some 1, some 1, some 2]
def src := view ⟨1, 1, 1, #[], #[(0, 2)]⟩ graph

-- The first append at row 1 requires the old top to be row 2. After
-- identifying 1 and 2 the same guard succeeds, so that step has no lift.
theorem trap : Tables.checkRows graph compact image = true ∧ rigid src image = false ∧
    shiftStack 2 (some 0) [1, 0] ≠ [2, 0] ∧
    shiftStack (addr image 2) (some 0) [addr image 1, 0] = [addr image 2, 0] := by
  decide +kernel

end Alias
