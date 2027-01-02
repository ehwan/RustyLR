import RustyLR.Classifier
import RustyLR.QueryReplay

/-! Public syntax observations. Enumerating the discriminants in order
    specifies both membership and normalization of the output vectors. -/
namespace RustyLR.Queries
open DFS

structure Symbols where
  terms : Nat
  nts : Nat
  empty : Option Nat

abbrev Symbols.err (d : Symbols) := d.terms
abbrev Symbols.eof (d : Symbols) := d.terms + 1

def Symbols.Visible (d : Symbols) (k : Nat) :=
  k < d.terms + 2 ∧ d.empty ≠ some k

def offers (t : Machine) (s : Stack) (nt : Nat) :=
  match s with
  | [] => false
  | q :: _ => (t.goto q.1 nt).isSome

def Report (t : Machine) (d : Symbols) (s : Stack) (nt : Nat) :=
  ∃ a, a < d.terms + 2 ∧ ∃ v, Path t a s (.visit v) ∧ offers t v nt = true

def Shiftable (t : Machine) (d : Symbols) (x : Snapshot) (a : Nat) :=
  ∃ s, Current t d.err x s ∧ ∃ u, Takes t s a u

def Completion (t : Machine) (d : Symbols) (x : Snapshot) (a : Nat) (tail : List Nat) :=
  ∃ s, Current t d.err x s ∧ Succeeds t ⟨s, a :: (tail ++ [d.eof]), []⟩

def Completable (t : Machine) (d : Symbols) (x : Snapshot) (c : Classifier.Evidence) (a : Nat) :=
  ∃ tail, Classifier.Feasible c d.terms tail ∧ Completion t d x a tail

-- An action rejection has no NoAction stack. The report position is
-- supplied by the driver and can be shared by both kinds of failure.
structure Failure where
  index : Nat
  noAction : Option Stack

def failed (log : List Failure) (i : Nat) :=
  log.filterMap fun f => if f.index = i then f.noAction else none

theorem failed_iff {s : Stack} {log : List Failure} {i : Nat} :
    s ∈ failed log i ↔ ∃ f ∈ log, f.index = i ∧ f.noAction = some s := by
  simp only [failed, List.mem_filterMap]
  exact exists_congr fun f => and_congr_right fun _ => by
      split
      all_goals simp_all

def Sorted (xs : List Nat) := xs.Pairwise (· < ·) ∧ xs.Nodup

theorem sorted (n : Nat) (p : Nat → Bool) : Sorted ((List.range n).filter p) := by
  have strict := (List.pairwise_lt_range (n := n)).filter p
  exact ⟨strict, strict.imp fun lt => Nat.ne_of_lt lt⟩

namespace Engine

def shifts (e : Engine) (s : Stack) (a : Nat) := !(e.advance s a).isEmpty

def reports (e : Engine) (d : Symbols) (s : Stack) (nt : Nat) :=
  (List.range (d.terms + 2)).any fun a => (e.explore s a).any fun
    | .visit v => offers e.control v nt
    | .shifted _ => false

def canShift (e : Engine) (d : Symbols) (x : Snapshot) (a : Nat) :=
  (e.live d.err x).any fun s => e.shifts s a

def canFeed (e : Engine) (d : Symbols) (x : Snapshot) (c : Classifier.Evidence)
    (input : Classifier.Input) := e.canShift d x (Classifier.Input.classOf c input)

def canAccept (e : Engine) (d : Symbols) (x : Snapshot) := e.canShift d x d.eof

def expected (e : Engine) (d : Symbols) (x : Snapshot) : List Nat × List Nat :=
  let stacks := e.live d.err x
  ((List.range (d.terms + 2)).filter fun a =>
    d.empty != some a && stacks.any fun s => e.shifts s a,
   (List.range d.nts).filter fun nt => stacks.any fun s => e.reports d s nt)

def diagnostic (e : Engine) (d : Symbols) (log : List Failure) (i : Nat) : Option (List Nat) :=
  let stacks := failed log i
  if stacks.isEmpty then none else
    some ((List.range (d.terms + 2)).filter fun a =>
      a != d.err && d.empty != some a && stacks.any fun s => e.shifts s a)

variable {e : Engine} {x : Snapshot} {d : Symbols} {s : Stack} {a nt : Nat}

theorem shifts_iff (ok : e.safe) (hs : e.valid s) :
    e.shifts s a = true ↔ ∃ u, Takes e.control s a u := by
  simp only [shifts, ← advance_iff ok hs]
  cases e.advance s a
  all_goals simp

theorem reports_iff (ok : e.safe) (hs : e.valid s) :
    e.reports d s nt = true ↔ Report e.control d s nt := by
  simp only [reports, List.any_eq_true, List.mem_range, explore_iff ok hs, Report]
  apply exists_congr
  intro k
  apply and_congr_right
  intro _
  constructor
  · rintro ⟨v, p, h⟩
    cases v with
    | shifted =>
      contradiction
    | visit =>
      exact ⟨_, p, h⟩
  · rintro ⟨v, p, h⟩
    exact ⟨(Outcome.visit v), p, h⟩

theorem shift_iff (ok : e.safe) (ready : e.Ready x) :
    e.canShift d x a = true ↔ Shiftable e.control d x a := by
  simp only [canShift, List.any_eq_true, live_iff ok ready, Shiftable]
  exact exists_congr fun _ => and_congr_right fun h => shifts_iff ok (current_valid ok ready h)

theorem expected_iff (ok : e.safe) (ready : e.Ready x) :
    a ∈ (e.expected d x).1 ↔ d.Visible a ∧ Shiftable e.control d x a := by
  simp only [expected, List.mem_filter, List.mem_range, Bool.and_eq_true, bne_iff_ne,
    Symbols.Visible, ← shift_iff ok ready, canShift, and_assoc]

theorem report_iff (ok : e.safe) (ready : e.Ready x) :
    nt ∈ (e.expected d x).2 ↔ nt < d.nts ∧
      ∃ s, Current e.control d.err x s ∧ Report e.control d s nt := by
  simp only [expected, List.mem_filter, List.mem_range, List.any_eq_true, live_iff ok ready]
  exact and_congr_right fun _ => exists_congr fun _ =>
    and_congr_right fun h => reports_iff ok (current_valid ok ready h)

theorem normalized (e : Engine) (d : Symbols) (x : Snapshot) :
    Sorted (expected e d x).1 ∧ Sorted (expected e d x).2 :=
  ⟨sorted (d.terms + 2) _, sorted d.nts _⟩

theorem feed_iff {c : Classifier.Evidence} {g : Values.Snapshot} {other n : Nat} (ok : e.safe)
    (ready : e.Ready x)
    (cls : Classifier.Valid c g other n) (nts : Nat)
    {input : Classifier.Input} (legal : Classifier.Input.legal g input = true) :
    let d : Symbols := ⟨n, nts, c.empty⟩
    let k := Handles.classify g (Classifier.Input.id c other input)
    (e.canFeed d x c input = true ↔ Shiftable e.control d x k) ∧
    (k ∈ (e.expected d x).1 ↔ e.canFeed d x c input = true) := by
  obtain ⟨_, eq, bound, visible⟩ := cls.input legal
  dsimp only
  rw [← eq, canFeed, expected_iff ok ready, shift_iff ok ready]
  exact ⟨Iff.rfl, and_iff_right ⟨Nat.lt_trans bound (by simp), visible⟩⟩

theorem ordinary_iff {c : Classifier.Evidence} {g : Values.Snapshot} {other n : Nat}
    (ok : e.safe) (ready : e.Ready x)
    (cls : Classifier.Valid c g other n) (nts : Nat) (ha : a < n) :
    let d : Symbols := ⟨n, nts, c.empty⟩
    a ∈ (e.expected d x).1 ↔ ∃ token, Classifier.Input.legal g token = true ∧
      Classifier.Input.classOf c token = a ∧ e.canFeed d x c token = true := by
  dsimp only
  rw [expected_iff ok ready]
  constructor
  · rintro ⟨⟨_, vis⟩, yes⟩
    obtain ⟨token, legal, eq⟩ := (cls.witness a).mp ⟨ha, vis⟩
    exact ⟨token, legal, eq, by
        rw [canFeed, eq, shift_iff ok ready]
        exact yes⟩
  · rintro ⟨token, legal, rfl, yes⟩
    exact ⟨⟨Nat.lt_trans ha (by simp), (cls.input legal).2.2.2⟩, (shift_iff ok ready).mp yes⟩

/-- All and only the inhabited literal classes meeting the shift test.
    In particular, a merged fallback with an explicit range stays visible. -/
theorem literal_iff {c : Classifier.Evidence} {g : Values.Snapshot} {other n : Nat}
    (ok : e.safe) (ready : e.Ready x)
    (cls : Classifier.Valid c g other n) (nts : Nat) (lit : Classifier.literal g = true)
    (ha : a < n) :
    let d : Symbols := ⟨n, nts, c.empty⟩
    a ∈ (e.expected d x).1 ↔
      ∃ i, Classifier.scalar (g.tokenType == "u8") i = true ∧
        Classifier.lookup c i = a ∧ e.canFeed d x c (.code i) = true := by
  dsimp only
  refine Iff.trans (ordinary_iff ok ready cls nts ha) ?_
  constructor
  · rintro ⟨i | test, valid, eq, yes⟩
    · exact ⟨i, (Bool.and_eq_true_iff.mp valid).2, eq, yes⟩
    · simp [Classifier.Input.legal, lit] at valid
  · rintro ⟨i, inside, eq, yes⟩
    exact ⟨.code i, Bool.and_eq_true_iff.mpr ⟨lit, inside⟩, eq, yes⟩

theorem accept_iff (ok : e.safe) (ready : e.Ready x) :
    e.canAccept d x = true ↔
      ∃ s, Current e.control d.err x s ∧ Succeeds e.control ⟨s, [d.eof], []⟩ := by
  rw [canAccept, shift_iff ok ready, Shiftable]
  exact exists_congr fun _ => and_congr_right fun h => (one_iff ok (current_valid ok ready h) d.eof).symm

theorem special {c : Classifier.Evidence} {g : Values.Snapshot} {other n : Nat} (ok : e.safe)
    (ready : e.Ready x)
    (cls : Classifier.Valid c g other n) (nts : Nat) :
    let d : Symbols := ⟨n, nts, c.empty⟩
    (d.err ∈ (e.expected d x).1 ↔ Shiftable e.control d x d.err) ∧
    (d.eof ∈ (e.expected d x).1 ↔ e.canAccept d x = true) := by
  obtain ⟨_, _, _, bound, hidden, _⟩ := cls
  dsimp only [Symbols.err, Symbols.eof]
  rw [expected_iff ok ready, expected_iff ok ready, canAccept, shift_iff ok ready]
  constructor
  all_goals apply and_iff_right
  all_goals rcases hidden with h | h
  all_goals simp [Symbols.Visible, h]
  all_goals omega

theorem invalid (e : Engine) (d : Symbols) (inactive : x.active = none) :
    expected e d x = ([], []) ∧ canAccept e d x = false ∧ ∀ a, canShift e d x a = false := by
  simp [expected, canAccept, canShift, live, inactive]

theorem completion_requires_shift (ok : e.safe) (ready : e.Ready x)
    {tail : List Nat} (complete : Completion e.control d x a tail) : e.canShift d x a = true := by
  obtain ⟨s, current, run⟩ := complete
  obtain ⟨_, p⟩ := (succeeds ok (current_valid ok ready current) (a :: (tail ++ [d.eof])) []).mp run
  cases p with
  | cons first =>
    exact (shift_iff ok ready).mpr ⟨s, current, _, first⟩

theorem absent (e : Engine) (d : Symbols) (log : List Failure) (i : Nat) :
    diagnostic e d log i = none ↔
    ¬ ∃ f ∈ log, f.index = i ∧ f.noAction.isSome = true := by
  have h : failed log i = [] ↔ ¬ ∃ f ∈ log, f.index = i ∧ f.noAction.isSome = true := by
    rw [List.eq_nil_iff_forall_not_mem]
    simp only [failed_iff, Option.isSome_iff_exists]
    grind
  rw [← h]
  simp [diagnostic]

theorem diagnostic_iff {log : List Failure} {i : Nat} {classes : List Nat} (ok : e.safe)
    (ready : ∀ s ∈ failed log i, e.valid s)
    (out : e.diagnostic d log i = some classes) :
    Sorted classes ∧ ∀ a, a ∈ classes ↔
      d.Visible a ∧ a ≠ d.err ∧ ∃ f ∈ log, f.index = i ∧ ∃ s, f.noAction = some s ∧
        ∃ u, Takes e.control s a u := by
  unfold diagnostic at out
  dsimp only at out
  split at out
  · contradiction
  obtain rfl := Option.some.inj out
  refine ⟨sorted (d.terms + 2) _, ?_⟩
  intro a
  simp only [List.mem_filter, List.mem_range, Bool.and_eq_true, bne_iff_ne, List.any_eq_true,
    Symbols.Visible]
  constructor
  · rintro ⟨bound, ⟨ne, vis⟩, s, hs, yes⟩
    obtain ⟨f, hf, idx, node⟩ := failed_iff.mp hs
    exact ⟨⟨bound, vis⟩, ne, f, hf, idx, s, node, (shifts_iff ok (ready s hs)).mp yes⟩
  · rintro ⟨⟨bound, vis⟩, ne, f, hf, idx, s, node, yes⟩
    have hs := failed_iff.mpr ⟨f, hf, idx, node⟩
    exact ⟨bound, ⟨ne, vis⟩, s, hs, (shifts_iff ok (ready s hs)).mpr yes⟩

theorem compact (e : Engine) (d : Symbols) {n : Nat} (h : x.canDrop n = true) (base : Nat) :
    let y := x.compact n base
    e.expected d y = e.expected d x ∧ e.canAccept d y = e.canAccept d x ∧
      ∀ c token, e.canFeed d y c token = e.canFeed d x c token := by
  simp [expected, canAccept, canShift, canFeed, live_compact e d.err h base]

/-- With identical stack membership, differences in order and multiplicity
    do not matter. Only the synthetic error column is removed. A real log
    can have a different scope, for example after an action rejection. -/
theorem same_scope (e : Engine) (d : Symbols) {log : List Failure} {i : Nat}
    (active : x.active.isSome = true)
    (same : ∀ u, u ∈ failed log i ↔ u ∈ e.live d.err x) :
    e.diagnostic d log i = some ((e.expected d x).1.filter (· != d.err)) := by
  obtain ⟨u, head⟩ := Option.isSome_iff_exists.mp active
  have mem := (same u).mpr (by simp [live, head])
  have nonempty := List.ne_nil_of_mem mem
  have equal (k : Nat) :
      (failed log i).any (fun s => e.shifts s k) = (e.live d.err x).any (fun s => e.shifts s k) := by
    rw [Bool.eq_iff_iff]
    simp only [List.any_eq_true, same]
  simp [diagnostic, expected, nonempty, equal, List.filter_filter, Bool.and_assoc]

end Engine
end RustyLR.Queries
