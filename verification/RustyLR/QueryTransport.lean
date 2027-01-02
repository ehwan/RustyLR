import RustyLR.QueryAnswers

/-! A criterion for carrying all query observations through a state map.
    No injectivity is required, including at intermediate chain offsets.
    The saved first move and the complete stack below it both matter. -/
namespace RustyLR.Queries
open DFS

inductive Origin (t : Machine) (limit : Nat) : Stack → Prop
  | root : Origin t limit [(0, 0)]
  | step {s : Stack} {a : Nat} {m : Move} : Origin t limit s → a < limit → m ∈ choices t s a →
      Origin t limit (next t s a m)
  | pop {q b : Position} {xs : List Position} : Origin t limit (q :: b :: xs) → Origin t limit (b :: xs)

variable {t y z : Machine} {n a : Nat} {s u : Stack} {d : Symbols} {f g : Position → Position}

theorem Origin.path (h : Origin t n s) (lt : a < n) {v : Outcome} (p : Path t a s v) :
    Origin t n v.stack := by
  induction p with
  | here =>
    exact h
  | shift hit =>
    exact .step h lt hit
  | reduce hit _ ih =>
    exact ih (.step h lt hit)

theorem Origin.takes (h : Origin t n s) (lt : a < n) (p : Takes t s a u) : Origin t n u :=
  h.path lt p

theorem Origin.unwind (h : Origin t n s) (lt : a < n) (p : Unwind t a s u) : Origin t n u := by
  induction p with
  | found hit =>
    exact h.takes lt hit
  | pop _ _ ih =>
    exact ih (.pop h)

theorem Origin.retry (h : Origin t n s) (lt : a < n) (p : Retry t s a u) : Origin t n u := by
  rcases p with hit | ⟨_, rfl⟩
  · exact h.takes lt hit
  · exact h

def Maps (f : Position → Position) (p q : Stack → Prop) :=
  ∀ v, q v ↔ ∃ u, p u ∧ u.map f = v

namespace Maps
variable {p q r : Stack → Prop}

-- Transport a known witness without unpacking the reverse implication.
private theorem forward (m : Maps f p q) (hu : p u) : q (u.map f) := by
  apply (m (u.map f)).mpr
  exact ⟨u, hu, rfl⟩

theorem trans (ab : Maps f p q) (bc : Maps g q r) : Maps (g ∘ f) p r := by
  intro v
  rw [bc]
  constructor
  · rintro ⟨b, h, rfl⟩
    obtain ⟨u, hu, rfl⟩ := (ab b).mp h
    exact ⟨u, hu, (List.map_map ..).symm⟩
  · rintro ⟨u, h, rfl⟩
    exact ⟨u.map f, ab.forward h, List.map_map ..⟩

theorem exists_iff (m : Maps f p q) : (∃ v, q v) ↔ ∃ u, p u := by
  unfold Maps at m
  simp only [m]
  constructor
  · rintro ⟨_, u, h, _⟩
    exact ⟨u, h⟩
  · rintro ⟨u, h⟩
    exact ⟨u.map f, u, h, rfl⟩

theorem bind {l r : Stack → Stack → Prop} (m : Maps f p q)
    (next : ∀ u, p u → Maps f (l u) (r (u.map f))) :
    Maps f (fun v => ∃ u, p u ∧ l u v) (fun v => ∃ u, q u ∧ r u v) := by
  intro v
  constructor
  · rintro ⟨b, h, tail⟩
    obtain ⟨u, hu, rfl⟩ := (m b).mp h
    obtain ⟨w, path, rfl⟩ := (next u hu v).mp tail
    exact ⟨w, ⟨u, hu, path⟩, rfl⟩
  · rintro ⟨w, ⟨u, h, path⟩, rfl⟩
    exact ⟨u.map f, m.forward h, (next u h).forward path⟩

end Maps

structure Preserves (t y : Machine) (n : Nat) (d : Symbols) (f : Position → Position) : Prop where
  root : f (0, 0) = (0, 0)
  step : ∀ {s a m}, Origin t n s → a < n → m ∈ choices t s a →
    m ∈ choices y (s.map f) a ∧ (next t s a m).map f = next y (s.map f) a m
  selected : ∀ {s a}, Origin t n s → a < n → ∀ ms,
    Maps f (Selected t s a ms) (Selected y (s.map f) a ms)
  reports : ∀ {s}, Origin t n s → ∀ k, k < d.nts → (Report y d (s.map f) k ↔ Report t d s k)

namespace Preserves

theorem origin (p : Preserves t y n d f) (h : Origin t n s) : Origin y n (s.map f) := by
  induction h with
  | root =>
    simp only [List.map_cons, List.map_nil, p.root]
    exact .root
  | step prev lt m ih =>
    obtain ⟨hit, eq⟩ := p.step prev lt m
    rw [eq]
    exact .step ih lt hit
  | pop _ ih =>
    exact .pop ih

theorem trans (p : Preserves t y n d f) (q : Preserves y z n d g) :
    Preserves t z n d (g ∘ f) where
  root := by simp [p.root, q.root]
  step := by
    intro s a m h lt hit
    obtain ⟨first, eq⟩ := p.step h lt hit
    obtain ⟨second, eq'⟩ := q.step (p.origin h) lt first
    rw [← List.map_map, ← List.map_map, eq]
    exact ⟨second, eq'⟩
  selected := by
    intro s a h lt ms
    rw [← List.map_map]
    exact (p.selected h lt ms).trans (q.selected (p.origin h) lt ms)
  reports := by
    intro s h k lt
    rw [← List.map_map, q.reports (p.origin h) k lt, p.reports h k lt]

private theorem first (t : Machine) (s : Stack) (a : Nat) (u : Stack) :
    Takes t s a u ↔ ∃ m, Selected t s a [m] u := by
  constructor
  · intro h
    obtain ⟨m, _, hit, via⟩ := (all_choices ..).mpr h
    exact ⟨m, m, List.mem_singleton.mpr rfl, hit, via⟩
  · exact fun ⟨_, h⟩ => h.takes

theorem takes (p : Preserves t y n d f) (h : Origin t n s) (lt : a < n) :
    Maps f (Takes t s a) (Takes y (s.map f) a) := by
  intro v
  simp only [first]
  constructor
  · rintro ⟨m, step⟩
    obtain ⟨u, chosen, eq⟩ := (p.selected h lt [m] v).mp step
    exact ⟨u, ⟨m, chosen⟩, eq⟩
  · rintro ⟨u, ⟨m, chosen⟩, eq⟩
    exact ⟨m, (p.selected h lt [m] v).mpr ⟨u, chosen, eq⟩⟩

theorem reads (p : Preserves t y n d f) (h : Origin t n s) {xs : List Nat} (input : Alphabet n xs) :
    Maps f (Reads t s xs) (Reads y (s.map f) xs) := by
  induction xs generalizing s with
  | nil =>
    intro v
    constructor
    · intro run
      cases run
      exact ⟨s, .nil s, rfl⟩
    · rintro ⟨_, run, rfl⟩
      cases run
      exact .nil (List.map f s)
  | cons a xs ih =>
    have lt := input a (by simp)
    have rest : Alphabet n xs := by
      intro k m
      exact input k (List.mem_cons_of_mem a m)
    intro v
    constructor
    · intro run
      cases run with
      | cons step tail =>
        obtain ⟨b, hit, eq⟩ := (p.takes h lt _).mp step
        subst_vars
        obtain ⟨u, r, rfl⟩ := (ih (h.takes lt hit) rest v).mp tail
        exact ⟨u, .cons hit r, rfl⟩
    · rintro ⟨_, r, rfl⟩
      cases r with
      | cons hit tail =>
        exact .cons ((p.takes h lt _).mpr ⟨_, hit, rfl⟩) ((ih (h.takes lt hit) rest _).mpr ⟨_, tail, rfl⟩)

private theorem unwind_cons {q b : Position} {xs : List Position} :
    Unwind t a (q :: b :: xs) u ↔ Takes t (q :: b :: xs) a u ∨
      (¬ ∃ v, Takes t (q :: b :: xs) a v) ∧ Unwind t a (b :: xs) u := by
  constructor
  · intro run
    cases run with
    | found p =>
      exact .inl p
    | pop dead p =>
      exact .inr ⟨dead, p⟩
  · rintro (p | ⟨dead, p⟩)
    · exact .found p
    · exact .pop dead p

theorem unwind (p : Preserves t y n d f) (h : Origin t n s) (lt : a < n) :
    Maps f (Unwind t a s) (Unwind y a (s.map f)) := by
  intro v
  induction s with
  | nil =>
    constructor
    · intro r
      cases r
    · rintro ⟨_, r, _⟩
      cases r
  | cons q xs ih =>
    cases xs with
    | nil =>
      constructor
      · intro r
        cases r
      · rintro ⟨_, r, _⟩
        cases r
    | cons b xs =>
      -- Only a stack with a predecessor can unwind another frame.
      have step := p.takes h lt
      simp only [List.map_cons] at step ih
      simp only [List.map_cons, unwind_cons]
      rw [step, step.exists_iff, ih (.pop h)]
      simp only [or_and_right, exists_or, and_assoc, exists_and_left]

theorem retry (p : Preserves t y n d f) (h : Origin t n s) (lt : a < n) :
    Maps f (Retry t s a) (Retry y (s.map f) a) := by
  intro v
  have step := p.takes h lt
  simp only [Retry, step.exists_iff, step v, or_and_right, exists_or, and_assoc, exists_and_left,
    exists_eq_left', eq_comm]

end Preserves

def Checkpoint.rename (f : Position → Position) (c : Checkpoint) :=
  {c with stack := c.stack.map f}

def Snapshot.rename (f : Position → Position) (x : Snapshot) :=
  {x with active := x.active.map (List.map f), saved := x.saved.map (Checkpoint.rename f)}

def Snapshot.Supported (t : Machine) (n : Nat) (x : Snapshot) :=
  Alphabet n x.buffer ∧ (∀ s ∈ x.active, Origin t n s) ∧ ∀ c ∈ x.saved, Origin t n c.stack

theorem Origin.start {c : Checkpoint} (h : Origin t n c.stack) (lt : a < n)
    {err : Nat} (error : err < n) (p : Start t err c a u) : Origin t n u := by
  unfold Start at p
  split at p
  · exact h.takes lt p.takes
  · obtain ⟨_, path, r⟩ := p
    exact (h.takes error path.takes).retry lt r
  · obtain ⟨_, path, r⟩ := p
    exact (h.unwind error path).retry lt r

theorem Origin.read (h : Origin t n s) {xs : List Nat} (legal : Alphabet n xs)
    (p : Reads t s xs u) :
    Origin t n u := by
  induction p with
  | nil =>
    exact h
  | cons step _ ih =>
    exact ih (h.takes (legal _ List.mem_cons_self) step)
      (fun k mem => legal k (List.mem_cons_of_mem _ mem))

variable {x : Snapshot} {c : Checkpoint}

private theorem legal_tail {pre xs : List Nat} (input : Alphabet n x.buffer)
    (eq : x.buffer = pre ++ a :: xs) :
    a < n ∧ Alphabet n xs := by
  rw [eq] at input
  exact ⟨input a (by simp), fun k h => input k (by simp [h])⟩

theorem Snapshot.Supported.current (h : Snapshot.Supported t n x) (error : d.err < n)
    (live : Current t d.err x s) : Origin t n s := by
  obtain ⟨_, active, rfl | ⟨c, hc, _, _, _, _, eq, _, first, path⟩⟩ := live
  · exact h.2.1 s active
  · obtain ⟨lt, rest⟩ := legal_tail h.1 eq
    exact ((h.2.2 c hc).start lt error first).read rest path

namespace Preserves

theorem start (p : Preserves t y n d f) (h : Origin t n c.stack)
    (error : d.err < n) (lt : a < n) :
    Maps f (Start t d.err c a) (Start y d.err (c.rename f) a) := by
  rcases c with ⟨s, i, saved | saved | _⟩
  · exact p.selected h lt (rest saved)
  · exact Maps.bind (l := fun b => Retry t b a) (r := fun b => Retry y b a)
      (p.selected h error (rest saved)) (fun _ step => p.retry (h.takes error step.takes) lt)
  · exact Maps.bind (l := fun b => Retry t b a) (r := fun b => Retry y b a)
      (p.unwind h error) (fun _ step => p.retry (h.unwind error step) lt)

theorem resumed (p : Preserves t y n d f) (h : Origin t n c.stack)
    (error : d.err < n) (legal : Alphabet n x.buffer) :
    Maps f (Resumed t d.err x c) (Resumed y d.err (x.rename f) (c.rename f)) := by
  intro v
  constructor
  · rintro ⟨pre, a, tail, b, eq, idx, first, path⟩
    obtain ⟨lt, rest⟩ := legal_tail (x := x) legal eq
    obtain ⟨u, step, rfl⟩ := (p.start h error lt b).mp first
    obtain ⟨w, run, rfl⟩ := (p.reads (h.start lt error step) rest v).mp path
    exact ⟨w, ⟨pre, a, tail, u, eq, idx, step, run⟩, rfl⟩
  · rintro ⟨w, ⟨pre, a, tail, b, eq, idx, first, path⟩, rfl⟩
    obtain ⟨lt, rest⟩ := legal_tail legal eq
    refine ⟨pre, a, tail, b.map f, eq, idx, ?_, ?_⟩
    · exact (p.start h error lt).forward first
    · exact (p.reads (h.start lt error first) rest).forward path

theorem current (p : Preserves t y n d f) (h : Snapshot.Supported t n x)
    (error : d.err < n) :
    Maps f (Current t d.err x) (Current y d.err (x.rename f)) := by
  intro v
  simp only [Current, Snapshot.rename, Option.map_eq_some_iff, List.mem_map]
  constructor
  · rintro ⟨_, ⟨a, active, rfl⟩, rfl | ⟨_, ⟨c, hc, rfl⟩, hit⟩⟩
    · exact ⟨a, ⟨a, active, .inl rfl⟩, rfl⟩
    obtain ⟨u, r, rfl⟩ := (p.resumed (h.2.2 c hc) error h.1 v).mp hit
    exact ⟨u, ⟨a, active, .inr ⟨c, hc, r⟩⟩, rfl⟩
  · rintro ⟨u, ⟨a, active, rfl | ⟨c, hc, r⟩⟩, rfl⟩
    · exact ⟨u.map f, ⟨u, active, rfl⟩, .inl rfl⟩
    refine ⟨a.map f, ⟨a, active, rfl⟩, .inr ?_⟩
    exact ⟨c.rename f, ⟨c, hc, rfl⟩, (p.resumed (h.2.2 c hc) error h.1).forward r⟩

theorem shift (p : Preserves t y n d f) (h : Snapshot.Supported t n x)
    (error : d.err < n) (lt : a < n) :
    Shiftable y d (x.rename f) a ↔ Shiftable t d x a := by
  unfold Shiftable
  constructor
  · rintro ⟨v, live, yes⟩
    obtain ⟨u, r, rfl⟩ := (p.current h error v).mp live
    exact ⟨u, r, (p.takes (h.current error r) lt).exists_iff.mp yes⟩
  · rintro ⟨u, live, yes⟩
    refine ⟨u.map f, (p.current h error).forward live, ?_⟩
    exact (p.takes (h.current error live) lt).exists_iff.mpr yes

theorem report (p : Preserves t y n d f) (h : Snapshot.Supported t n x)
    (error : d.err < n) (lt : a < d.nts) :
    (∃ v, Current y d.err (x.rename f) v ∧ Report y d v a) ↔
    ∃ u, Current t d.err x u ∧ Report t d u a := by
  constructor
  · rintro ⟨v, live, yes⟩
    obtain ⟨u, r, rfl⟩ := (p.current h error v).mp live
    exact ⟨u, r, (p.reports (h.current error r) a lt).mp yes⟩
  · rintro ⟨u, live, yes⟩
    refine ⟨u.map f, (p.current h error).forward live, ?_⟩
    exact (p.reports (h.current error live) a lt).mpr yes

/-- Keep every successful endpoint for a proposed continuation, including
    the special case in which its last letter is EOF. -/
theorem continuation (p : Preserves t y n d f) (h : Snapshot.Supported t n x)
    (error : d.err < n) {xs : List Nat} (input : Alphabet n xs) :
    Maps f (fun v => ∃ u, Current t d.err x u ∧ Reads t u xs v)
      (fun v => ∃ u, Current y d.err (x.rename f) u ∧ Reads y u xs v) :=
  (p.current h error).bind fun _ live => p.reads (h.current error live) input

end Preserves

def Failure.rename (f : Position → Position) (entry : Failure) :=
  {entry with noAction := entry.noAction.map (List.map f)}

theorem failed_map (f : Position → Position) (log : List Failure) (i : Nat) :
    failed (log.map (Failure.rename f)) i = (failed log i).map (List.map f) := by
  induction log with
  | nil =>
    rfl
  | cons a log ih =>
    simp only [failed, List.map_cons, List.filterMap_cons, Failure.rename] at ih ⊢
    by_cases atIndex : a.index = i
    all_goals cases a.noAction
    all_goals simp [ih, atIndex]

def Diagnostic (t : Machine) (d : Symbols) (log : List Failure) (i : Nat)
    (out : Option (List Nat)) :=
  (out = none ↔ failed log i = []) ∧
  ∀ classes, out = some classes → Sorted classes ∧ ∀ k, k ∈ classes ↔
    d.Visible k ∧ k ≠ d.err ∧ ∃ u ∈ failed log i, ∃ v, Takes t u k v

theorem Engine.diagnostic_spec {e : Engine} (ok : e.safe) {log : List Failure} {i : Nat}
    (ready : ∀ u ∈ failed log i, e.valid u) :
    Diagnostic e.control d log i (e.diagnostic d log i) := by
  refine ⟨by simp [diagnostic], ?_⟩
  intro classes out
  obtain ⟨sorted, membership⟩ := diagnostic_iff ok ready out
  refine ⟨sorted, fun k => (membership k).trans ?_⟩
  simp only [failed_iff]
  grind

namespace Preserves

/-- For a given log, renaming positions commutes with selecting the
    reported index. No assumption about which action errors occur is needed. -/
theorem diagnostic (p : Preserves t y n d f) {log : List Failure} {i : Nat}
    {out : Option (List Nat)}
    (h : ∀ u ∈ failed log i, Origin t n u) (bound : d.terms + 2 ≤ n) :
    Diagnostic y d (log.map (Failure.rename f)) i out ↔ Diagnostic t d log i out := by
  simp only [Diagnostic, failed_map, List.map_eq_nil_iff]
  apply and_congr_right
  intro _
  refine forall_congr' fun _ => forall_congr' fun _ => and_congr_right fun _ =>
    forall_congr' fun k => iff_congr Iff.rfl (and_congr_right fun visible =>
      and_congr_right fun _ => ?_)
  have lt := Nat.lt_of_lt_of_le visible.1 bound
  constructor
  · rintro ⟨v, mem, path⟩
    obtain ⟨u, hit, rfl⟩ := List.mem_map.mp mem
    exact ⟨u, hit, (p.takes (h u hit) lt).exists_iff.mp path⟩
  · rintro ⟨u, hit, path⟩
    exact ⟨u.map f, List.mem_map_of_mem hit, (p.takes (h u hit) lt).exists_iff.mpr path⟩

end Preserves
end RustyLR.Queries
