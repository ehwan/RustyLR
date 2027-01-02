import RustyLR.Queries

/-! Only untried choices in the supplied DFS snapshot participate in a
    live query. Resume all of them against one immutable input buffer. -/
namespace RustyLR.Queries
open DFS

inductive Kind where
  | pending (saved : Saved)
  | pendingError (saved : Saved)
  | panic
  deriving Repr

structure Checkpoint where
  stack : Stack
  index : Nat
  kind : Kind
  deriving Repr

structure Snapshot where
  active : Option Stack
  saved : List Checkpoint
  base : Nat
  buffer : List Nat
  deriving Repr

/-- Finish only the recovery already recorded by a checkpoint. Once
    a prefix can shift error, a later replay miss cannot justify a pop.
    The last frame is the implicit bottom, outside the recovery loop. -/
inductive Unwind (t : Machine) (err : Nat) : Stack → Stack → Prop
  | found {q b : Position} {xs : List Position} {u : Stack} :
      Takes t (q :: b :: xs) err u → Unwind t err (q :: b :: xs) u
  | pop {q b : Position} {xs : List Position} {u : Stack} : (¬ ∃ v, Takes t (q :: b :: xs) err v) →
      Unwind t err (b :: xs) u → Unwind t err (q :: b :: xs) u

def Retry (t : Machine) (s : Stack) (a : Nat) (u : Stack) :=
  Takes t s a u ∨ (¬ ∃ v, Takes t s a v) ∧ u = s

def Start (t : Machine) (err : Nat) (c : Checkpoint) (a : Nat) (u : Stack) :=
  match c.kind with
  | .pending p => Selected t c.stack a (rest p) u
  | .pendingError p => ∃ b, Selected t c.stack err (rest p) b ∧ Retry t b a u
  | .panic => ∃ b, Unwind t err c.stack b ∧ Retry t b a u

def Resumed (t : Machine) (err : Nat) (x : Snapshot) (c : Checkpoint) (s : Stack) : Prop :=
  ∃ pre a tail u, x.buffer = pre ++ a :: tail ∧ c.index = x.base + pre.length ∧
    Start t err c a u ∧ Reads t u tail s

def Current (t : Machine) (err : Nat) (x : Snapshot) (s : Stack) :=
  ∃ a, x.active = some a ∧ (s = a ∨ ∃ c ∈ x.saved, Resumed t err x c s)

/-- A saved cursor only exposes the remaining suffix of the cell's order. -/
theorem pending_suffix {p : Plan} {m : Move} {todo : Saved} (h : enter p = some (m, todo)) :
    order p = m :: rest todo := by
  rw [← enter_order, h]
  rfl

theorem discard_first {p : Saved} {m : Move} {todo : Saved} (h : resume p = some (m, todo)) :
    rest p = m :: rest todo := by
  rw [← resume_order, h]
  rfl

namespace Engine

def unwind (e : Engine) (err : Nat) : Stack → List Stack
  | q :: b :: xs =>
    let out := e.advance (q :: b :: xs) err
    if out.isEmpty then unwind e err (b :: xs) else out
  | _ => []

def retry (e : Engine) (a : Nat) (s : Stack) : List Stack :=
  let out := e.advance s a
  if out.isEmpty then [s] else out

def start (e : Engine) (err : Nat) (c : Checkpoint) (a : Nat) : List Stack :=
  match c.kind with
  | .pending p => e.select c.stack a (expose (DFS.resume p))
  | .pendingError p => (e.select c.stack err (expose (DFS.resume p))).flatMap (e.retry a)
  | .panic => (e.unwind err c.stack).flatMap (e.retry a)

def remaining (x : Snapshot) (i : Nat) :=
  if i < x.base then [] else x.buffer.drop (i - x.base)

def restore (e : Engine) (err : Nat) (x : Snapshot) (c : Checkpoint) : List Stack :=
  match remaining x c.index with
  | [] => []
  | a :: tail => (e.start err c a).flatMap (e.replay tail)

def live (e : Engine) (err : Nat) (x : Snapshot) : List Stack :=
  match x.active with
  | none => []
  | some s => s :: x.saved.reverse.flatMap (e.restore err x)

def Ready (e : Engine) (x : Snapshot) :=
  (∀ s ∈ x.active, e.valid s) ∧ ∀ c ∈ x.saved, e.valid c.stack

variable {e : Engine} {s u : Stack} {a err : Nat} {x : Snapshot} {c : Checkpoint}

private theorem miss (ok : e.safe) (hs : e.valid s) :
    (e.advance s a).isEmpty = true ↔ ¬ ∃ v, Takes e.control s a v := by
  simp only [← advance_iff ok hs, List.isEmpty_iff]
  cases e.advance s a
  all_goals simp

private theorem pop_valid {q b : Position} {xs : List Position} (hs : e.valid (q :: b :: xs)) :
    e.valid (b :: xs) := by
  cases hs with
  | push h =>
    exact h

theorem unwind_iff (ok : e.safe) (hs : e.valid s) :
    u ∈ e.unwind err s ↔ Unwind e.control err s u := by
  induction s with
  | nil =>
    exact ⟨by simp [unwind], by
      intro h
      cases h⟩
  | cons q xs ih =>
    cases xs with
    | nil =>
      exact ⟨by simp [unwind], by
        intro h
        cases h⟩
    | cons b xs =>
      rw [unwind]
      dsimp only
      split
      · rename_i dead
        rw [miss ok hs] at dead
        rw [ih (pop_valid hs)]
        refine ⟨Unwind.pop dead, ?_⟩
        intro h
        cases h with
        | found step =>
          exact absurd ⟨u, step⟩ dead
        | pop _ p =>
          exact p
      · rename_i live
        rw [miss ok hs] at live
        rw [advance_iff ok hs]
        refine ⟨Unwind.found, ?_⟩
        intro h
        cases h with
        | found step =>
          exact step
        | pop dead =>
          contradiction

theorem unwind_valid (ok : e.safe) (hs : e.valid s) (h : Unwind e.control err s u) :
    e.valid u := by
  induction h with
  | found p =>
    exact taken ok hs p
  | pop _ _ ih =>
    exact ih (pop_valid hs)

theorem retry_iff (ok : e.safe) (hs : e.valid s) :
    u ∈ e.retry a s ↔ Retry e.control s a u := by
  simp only [retry, Retry]
  split
  · rename_i dead
    rw [miss ok hs] at dead
    rw [List.mem_singleton]
    exact ⟨fun eq => .inr ⟨dead, eq⟩, fun h => (h.resolve_left (fun p => dead ⟨u, p⟩)).2⟩
  · rename_i live
    rw [miss ok hs] at live
    rw [advance_iff ok hs]
    exact ⟨Or.inl, fun h => h.resolve_right (fun p => live p.1)⟩

theorem retry_valid (ok : e.safe) (hs : e.valid s) (h : Retry e.control s a u) :
    e.valid u := by
  rcases h with step | ⟨_, rfl⟩
  · exact taken ok hs step
  · exact hs

theorem start_iff (ok : e.safe) (hs : e.valid c.stack) :
    u ∈ e.start err c a ↔ Start e.control err c a u := by
  unfold start Start
  cases c.kind with
  | pending =>
    simp only [resume_order, select_iff ok hs]
  | pendingError =>
    simp only [List.mem_flatMap, resume_order, select_iff ok hs]
    exact exists_congr fun _ => and_congr_right fun p => retry_iff ok (taken ok hs p.takes)
  | panic =>
    simp only [List.mem_flatMap, unwind_iff ok hs]
    exact exists_congr fun _ => and_congr_right fun p => retry_iff ok (unwind_valid ok hs p)

theorem start_valid (ok : e.safe) (hs : e.valid c.stack) (p : Start e.control err c a u) :
    e.valid u := by
  unfold Start at p
  split at p
  · exact taken ok hs p.takes
  · obtain ⟨_, h, p⟩ := p
    exact retry_valid ok (taken ok hs h.takes) p
  · obtain ⟨_, h, p⟩ := p
    exact retry_valid ok (unwind_valid ok hs h) p

theorem remaining_iff (x : Snapshot) (i a : Nat) (tail : List Nat) :
    remaining x i = a :: tail ↔ ∃ pre, x.buffer = pre ++ a :: tail ∧ i = x.base + pre.length := by
  unfold remaining
  constructor
  · split
    · simp
    rename_i le
    intro eq
    have lt : i - x.base < x.buffer.length := by
      have len := congrArg List.length eq
      rw [List.length_drop, List.length_cons] at len
      omega
    exists x.buffer.take (i - x.base)
    constructor
    · rw [← eq, List.take_append_drop]
    · rw [List.length_take, Nat.min_eq_left (Nat.le_of_lt lt)]
      omega
  · rintro ⟨pre, buf, rfl⟩
    simp [buf]

theorem restore_iff (ok : e.safe) (hs : e.valid c.stack) :
    u ∈ e.restore err x c ↔ Resumed e.control err x c u := by
  constructor
  · unfold restore
    split
    · simp
    rename_i a tail input
    obtain ⟨pre, buf, idx⟩ := (remaining_iff x c.index a tail).mp input
    simp only [List.mem_flatMap, start_iff ok hs]
    rintro ⟨b, start, run⟩
    exact ⟨pre, a, tail, b, buf, idx, start, (replay_iff ok (start_valid ok hs start)).mp run⟩
  · rintro ⟨pre, a, tail, b, buf, idx, start, run⟩
    have input := (remaining_iff x c.index a tail).mpr ⟨pre, buf, idx⟩
    simp only [restore, input, List.mem_flatMap, start_iff ok hs]
    exact ⟨b, start, (replay_iff ok (start_valid ok hs start)).mpr run⟩

theorem live_iff (ok : e.safe) (ready : e.Ready x) :
    s ∈ e.live err x ↔ Current e.control err x s := by
  cases active : x.active with
  | none =>
    simp [live, Current, active]
  | some a =>
    simp only [live, Current, active, Option.some.injEq, exists_eq_left', List.mem_cons,
      List.mem_flatMap, List.mem_reverse]
    exact or_congr_right (exists_congr fun c =>
      and_congr_right fun h => restore_iff ok (ready.2 c h))

theorem current_valid (ok : e.safe) (ready : e.Ready x) (h : Current e.control err x s) :
    e.valid s := by
  obtain ⟨a, active, rfl | ⟨c, hc, _, _, _, _, _, _, start, run⟩⟩ := h
  · exact ready.1 s active
  · exact read_valid ok (start_valid ok (ready.2 c hc) start) run

end Engine
def Checkpoint.pending (c : Checkpoint) : Bool :=
  match c.kind with
  | .pending p | .pendingError p => !(rest p).isEmpty
  | .panic => true

/-- The logical DFS buffer includes the virtual start. Removing it and
    setting the new base to zero gives ordinary input indices. Later,
    trimming up to the oldest live checkpoint can keep absolute indices. -/
def Snapshot.compact (x : Snapshot) (n base : Nat) : Snapshot :=
  {x with
    base := base
    buffer := x.buffer.drop n
    saved := (x.saved.filter Checkpoint.pending).map fun c =>
      {c with index := base + (c.index - (x.base + n))}}

def Snapshot.canDrop (x : Snapshot) (n : Nat) :=
  x.saved.all fun c => !c.pending || x.base + n ≤ c.index

theorem Engine.Ready.compact {e : Engine} {x : Snapshot} (h : e.Ready x) (n base : Nat) :
    e.Ready (x.compact n base) := by
  refine ⟨h.1, ?_⟩
  intro c mem
  obtain ⟨k, hk, rfl⟩ := List.mem_map.mp mem
  exact h.2 k (List.mem_filter.mp hk).1

private theorem Engine.exhausted (e : Engine) (err : Nat) (x : Snapshot) {c : Checkpoint}
    (h : c.pending = false) : e.restore err x c = [] := by
  unfold restore
  split
  · rfl
  rcases c with ⟨stack, i, p | p | _⟩
  all_goals simp [Checkpoint.pending] at h
  all_goals simp [start, DFS.resume_order, h, select]

theorem Engine.live_compact (e : Engine) (err : Nat) {x : Snapshot} {n : Nat}
    (ok : x.canDrop n = true) (base : Nat) :
    e.live err (x.compact n base) = e.live err x := by
  let y := x.compact n base
  let move := fun c : Checkpoint => {c with index := base + (c.index - (x.base + n))}
  have one (c : Checkpoint) (mem : c ∈ x.saved) (has : c.pending = true) :
      e.restore err y (move c) = e.restore err x c := by
    have valid := List.all_eq_true.mp ok c mem
    simp only [has, Bool.not_true, Bool.false_or, decide_eq_true_eq] at valid
    have eq : remaining y (move c).index = remaining x c.index := by
      simp [remaining, y, move, Snapshot.compact, show ¬c.index < x.base by omega,
        show ¬base + (c.index - (x.base + n)) < base by omega,
        List.drop_drop, show n + (c.index - (x.base + n)) = c.index - x.base by omega]
    unfold restore
    rw [eq]
    rfl
  have all (cs : List Checkpoint) (sub : cs ⊆ x.saved) :
      ((cs.filter Checkpoint.pending).map move).reverse.flatMap (e.restore err y) =
      cs.reverse.flatMap (e.restore err x) := by
    induction cs with
    | nil =>
      rfl
    | cons c cs ih =>
      have rest := ih (fun _ h => sub (List.mem_cons_of_mem c h))
      cases has : c.pending with
      | false =>
        simp [has, rest, exhausted e err x has]
      | true =>
        simp [has, rest, one c (sub List.mem_cons_self) has]
  unfold live
  rw [show (x.compact n base).active = x.active from rfl]
  cases x.active with
  | none =>
    rfl
  | some s =>
    exact congrArg (s :: ·) (all x.saved fun _ h => h)

end RustyLR.Queries
