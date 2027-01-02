import RustyLR.Postorder
import RustyLR.Progress

/-! One lookahead at a time, on the same pushdown machine as DFS. A
    reduction prefix may expose gotos even if it never reaches a shift.
    Only a completed shift contributes a stack to replay. -/
namespace RustyLR.Queries
open DFS

abbrev Stack := List Position

theorem reduce_in_order {p : Plan} {i : Nat} :
    .reduce i ∈ order p ↔ i ∈ p.rules := by
  rcases p with ⟨rs, a, b⟩
  cases a
  all_goals cases b
  all_goals simp [order]

theorem shift_in_order {p : Plan} : .shift ∈ order p ↔ p.shift = true := by
  rcases p with ⟨rs, a, b⟩
  cases a
  all_goals cases b
  all_goals simp [order]

def choices (t : Machine) (s : Stack) (a : Nat) :=
  order (moves t ⟨s, [a], []⟩)

def next (t : Machine) (s : Stack) (a : Nat) (m : Move) :=
  (child t ⟨s, [a], []⟩ m).stack

inductive Outcome where
  | visit (s : Stack)
  | shifted (s : Stack)
  deriving DecidableEq, Repr

def Outcome.stack : Outcome → Stack
  | .visit s | .shifted s => s

/-- No bound on the number of reductions. The lookahead is a parameter,
    so no reduction can silently change it. -/
inductive Path (t : Machine) (a : Nat) : Stack → Outcome → Prop
  | here (s : Stack) : Path t a s (.visit s)
  | shift {s : Stack} : .shift ∈ choices t s a → Path t a s (.shifted (next t s a .shift))
  | reduce {s : Stack} {i : Nat} {v : Outcome} : .reduce i ∈ choices t s a →
      Path t a (next t s a (.reduce i)) v → Path t a s v

def Via (t : Machine) (s : Stack) (a : Nat) (v : Outcome) : Move → Prop
  | .shift => v = .shifted (next t s a .shift)
  | .reduce i => Path t a (next t s a (.reduce i)) v

/-- A saved choice constrains the first move only. -/
def Selected (t : Machine) (s : Stack) (a : Nat) (ms : List Move) (u : Stack) :=
  ∃ m ∈ ms, m ∈ choices t s a ∧ Via t s a (.shifted u) m

abbrev Takes (t : Machine) (s : Stack) (a : Nat) (u : Stack) :=
  Path t a s (.shifted u)

theorem Selected.takes {t : Machine} {s : Stack} {a : Nat} {ms : List Move} {u : Stack}
    (h : Selected t s a ms u) : Takes t s a u := by
  obtain ⟨m, _, enabled, via⟩ := h
  cases m with
  | reduce =>
    exact .reduce enabled via
  | shift =>
    obtain rfl := Outcome.shifted.inj via
    exact .shift enabled

theorem all_choices (t : Machine) (s : Stack) (a : Nat) (u : Stack) :
    Selected t s a (choices t s a) u ↔ Takes t s a u := by
  refine ⟨Selected.takes, ?_⟩
  intro h
  cases h with
  | shift enabled =>
    exact ⟨Move.shift, enabled, enabled, rfl⟩
  | reduce enabled p =>
    exact ⟨_, enabled, enabled, p⟩

structure Engine where
  table : Table
  rank : Ranking

namespace Engine
abbrev control (e : Engine) := e.table.machine
abbrev safe (e : Engine) := e.rank.checks e.table = true
abbrev valid (e : Engine) := e.rank.Valid

def height (e : Engine) (s : Stack) (a : Nat) :=
  (e.rank.measure ⟨s, [a], []⟩).2

def follow (t : Machine) (s : Stack) (a : Nat) (more : Stack → List Outcome) :
    Move → List Outcome
  | .shift => [.shifted (next t s a .shift)]
  | .reduce i => more (next t s a (.reduce i))

def scan (t : Machine) (a : Nat) : Nat → Stack → List Outcome
  | 0, _ => []
  | n + 1, s => .visit s :: (choices t s a).flatMap (follow t s a (scan t a n))

def explore (e : Engine) (s : Stack) (a : Nat) :=
  scan e.control a (e.height s a + 1) s

def shifted : Outcome → Option Stack
  | .shifted u => some u
  | .visit _ => none

def advance (e : Engine) (s : Stack) (a : Nat) : List Stack :=
  (e.explore s a).filterMap shifted

def select (e : Engine) (s : Stack) (a : Nat) (ms : List Move) : List Stack :=
  let allowed := ms.filter (fun m => (choices e.control s a).contains m)
  (allowed.flatMap (follow e.control s a (fun u => e.explore u a))).filterMap shifted

variable {e : Engine} {s u : Stack} {a : Nat} {m : Move}

theorem step (ok : e.safe) (hs : e.valid s) (enabled : m ∈ choices e.control s a) :
    (transition e.control ⟨s, [a], []⟩ m).isSome = true ∧ e.valid (next e.control s a m) ∧
    Ranking.Smaller (e.rank.measure (child e.control ⟨s, [a], []⟩ m))
      (e.rank.measure ⟨s, [a], []⟩) :=
  Ranking.step (c := ⟨s, [a], []⟩) ok hs enabled

/-- A nonempty input suffix and an action history change neither the
    available moves nor the stack effect of the first move. -/
theorem transfer {t : Machine} (ready : (transition t ⟨s, [a], []⟩ m).isSome = true)
    (tail : List Nat) (h : Trace) :
    child t ⟨s, a :: tail, h⟩ m =
      ⟨next t s a m, if m = .shift then tail else a :: tail, m :: h⟩ := by
  cases s with
  | nil =>
    simp [transition] at ready
  | cons q qs =>
    cases m with
    | reduce i =>
      cases rule : t.rule i with
      | none =>
        simp [transition, rule] at ready
      | some r =>
        cases base : (q :: qs).drop r.2 with
        | nil =>
          simp [transition, rule, base] at ready
        | cons b bs =>
          obtain ⟨b, _ | off⟩ := b
          · cases go : t.goto b r.1
            all_goals simp [next, child, transition, rule, base, go] at ready ⊢
          · simp [transition, rule, base] at ready
    | shift =>
      cases edge : (t.lookup q a).edge with
      | none =>
        simp [transition, edge] at ready
      | some f =>
        cases pop : f.append with
        | none =>
          simp [next, child, transition, edge, pop]
        | some n =>
          simp [next, child, transition, edge, pop, guard] at ready ⊢
          split
          · simp
          · rename_i bad
            rw [ite_eq_right bad] at ready
            contradiction

theorem shorter {i : Nat} (ok : e.safe) (hs : e.valid s)
    (enabled : .reduce i ∈ choices e.control s a) :
    e.height (next e.control s a (.reduce i)) a < e.height s a := by
  obtain ⟨ready, _, less⟩ := step ok hs enabled
  rw [transfer ready [] []] at less
  simp only [reduceCtorEq, ↓reduceIte, Ranking.measure] at less
  cases less with
  | left _ _ bad =>
    exact absurd bad (Nat.lt_irrefl _)
  | right _ lt =>
    exact lt

theorem path_valid {v : Outcome} (ok : e.safe) (hs : e.valid s) (p : Path e.control a s v) :
    e.valid v.stack := by
  induction p with
  | here =>
    exact hs
  | shift hit =>
    exact (step ok hs hit).2.1
  | reduce hit _ ih =>
    exact ih (step ok hs hit).2.1

theorem scan_iff (ok : e.safe) {n : Nat} (hs : e.valid s) (bound : e.height s a < n) (v : Outcome) :
    v ∈ scan e.control a n s ↔ Path e.control a s v := by
  induction n generalizing s with
  | zero =>
    omega
  | succ n ih =>
    rw [scan, List.mem_cons, List.mem_flatMap]
    constructor
    · rintro (rfl | ⟨m, hit, h⟩)
      · exact .here s
      cases m with
      | shift =>
        obtain rfl := List.mem_singleton.mp h
        exact .shift hit
      | reduce i =>
        have less := shorter ok hs hit
        exact .reduce hit ((ih (step ok hs hit).2.1 (by omega)).mp h)
    · intro p
      cases p with
      | here =>
        exact .inl rfl
      | shift hit =>
        exact .inr ⟨Move.shift, hit, List.mem_singleton.mpr rfl⟩
      | reduce hit p =>
        have less := shorter ok hs hit
        exact .inr ⟨_, hit, (ih (step ok hs hit).2.1 (by omega)).mpr p⟩

theorem explore_iff (ok : e.safe) (hs : e.valid s) (a : Nat) (v : Outcome) :
    v ∈ e.explore s a ↔ Path e.control a s v :=
  scan_iff ok hs (Nat.lt_succ_self (e.height s a)) v

theorem shifted_iff (xs : List Outcome) :
    u ∈ xs.filterMap shifted ↔ Outcome.shifted u ∈ xs := by
  rw [List.mem_filterMap]
  constructor
  · rintro ⟨v, h, yes⟩
    cases v with
    | visit =>
      contradiction
    | shifted =>
      obtain rfl := Option.some.inj yes
      exact h
  · exact fun h => ⟨(Outcome.shifted u), h, rfl⟩

theorem advance_iff (ok : e.safe) (hs : e.valid s) :
    u ∈ e.advance s a ↔ Takes e.control s a u := by
  rw [advance, shifted_iff, explore_iff ok hs]

theorem select_iff (ok : e.safe) (hs : e.valid s) (ms : List Move) :
    u ∈ e.select s a ms ↔ Selected e.control s a ms u := by
  simp only [select, shifted_iff, List.mem_flatMap, List.mem_filter, List.contains_iff_mem,
    Selected, and_assoc]
  apply exists_congr
  intro m
  apply and_congr_right
  intro _
  apply and_congr_right
  intro hit
  cases m with
  | shift =>
    exact List.mem_singleton
  | reduce i =>
    exact explore_iff ok (step ok hs hit).2.1 a (Outcome.shifted u)

theorem taken (ok : e.safe) (hs : e.valid s) (p : Takes e.control s a u) :
    e.valid u := path_valid ok hs p

end Engine

inductive Reads (t : Machine) : Stack → List Nat → Stack → Prop
  | nil (s : Stack) : Reads t s [] s
  | cons {s : Stack} {a : Nat} {u : Stack} {xs : List Nat} {v : Stack} :
      Takes t s a u → Reads t u xs v → Reads t s (a :: xs) v

theorem Reads.append {t : Machine} {s u v : Stack} {xs ys : List Nat}
    (first : Reads t s xs u) (rest : Reads t u ys v) : Reads t s (xs ++ ys) v := by
  induction first with
  | nil =>
    exact rest
  | cons p _ ih =>
    exact .cons p (ih rest)

namespace Engine
variable {e : Engine} {s u : Stack} {xs : List Nat}

def replay (e : Engine) : List Nat → Stack → List Stack
  | [], s => [s]
  | a :: as, s => (e.advance s a).flatMap (e.replay as)

theorem replay_iff (ok : e.safe) (hs : e.valid s) :
    u ∈ e.replay xs s ↔ Reads e.control s xs u := by
  induction xs generalizing s with
  | nil =>
    rw [replay, List.mem_singleton]
    exact ⟨by
        rintro rfl
        exact .nil u, by
        intro p
        cases p
        rfl⟩
  | cons a as ih =>
    simp only [replay, List.mem_flatMap, advance_iff ok hs]
    constructor
    · rintro ⟨b, step, rest⟩
      exact .cons step ((ih (taken ok hs step)).mp rest)
    · intro run
      cases run with
      | cons step rest =>
        exact ⟨_, step, (ih (taken ok hs step)).mpr rest⟩

theorem read_valid (ok : e.safe) (hs : e.valid s) (p : Reads e.control s xs u) :
    e.valid u := by
  induction p with
  | nil =>
    exact hs
  | cons step _ ih =>
    exact ih (taken ok hs step)

theorem enabled (t : Machine) (s : List Position) (a : Nat) (as : List Nat) (h : Trace) :
    order (moves t ⟨s, a :: as, h⟩) = choices t s a := by
  cases s
  all_goals rfl

private theorem from_exec (ok : e.safe) (hs : e.valid s) {tr h : Trace}
    (run : Exec e.control ⟨s, xs, h⟩ tr) : ∃ u, Reads e.control s xs u := by
  induction tr generalizing s xs h with
  | nil =>
    cases run with
    | done done =>
      cases xs with
      | nil =>
        exact ⟨s, .nil s⟩
      | cons =>
        simp [accepted] at done
  | cons m tr ih =>
    cases run with
    | step hit rest =>
      cases xs with
      | nil =>
        cases s
        all_goals simp [moves, order] at hit
      | cons a as =>
        rw [enabled] at hit
        obtain ⟨ready, valid, _⟩ := step ok hs hit
        rw [transfer ready] at rest
        cases m with
        | shift =>
          obtain ⟨v, run⟩ := ih valid rest
          exact ⟨v, .cons (.shift hit) run⟩
        | reduce i =>
          obtain ⟨v, run⟩ := ih (xs := a :: as) valid rest
          cases run with
          | cons first rest =>
            exact ⟨v, .cons (.reduce hit first) rest⟩

private theorem prepend (ok : e.safe) (hs : e.valid s) {a : Nat} (p : Takes e.control s a u)
    (rest : ∀ h, Succeeds e.control ⟨u, xs, h⟩) (h : Trace) :
    Succeeds e.control ⟨s, a :: xs, h⟩ := by
  unfold Takes at p
  generalize eq : Outcome.shifted u = v at p
  induction p generalizing h with
  | here =>
    contradiction
  | shift hit =>
    obtain rfl := Outcome.shifted.inj eq
    obtain ⟨tr, ex⟩ := succeeds_iff.mp (rest (.shift :: h))
    apply Exec.succeeds (tr := .shift :: tr)
    refine .step ?_ ?_
    · rw [enabled]
      exact hit
    rw [transfer (step ok hs hit).1]
    exact ex
  | @reduce s i _ hit _ ih =>
    obtain ⟨ready, valid, _⟩ := step ok hs hit
    obtain ⟨tr, ex⟩ := succeeds_iff.mp (ih valid (.reduce i :: h) eq)
    apply Exec.succeeds (tr := .reduce i :: tr)
    refine .step ?_ ?_
    · rw [enabled]
      exact hit
    rw [transfer ready]
    exact ex

/-- The same DFS acceptance predicate works for any suffix. Empty input
    here means all requested shifts have completed. Only the caller with
    an explicit final EOF is asking about acceptance of a word. -/
theorem succeeds (ok : e.safe) (hs : e.valid s) (xs : List Nat) (h : Trace) :
    Succeeds e.control ⟨s, xs, h⟩ ↔ ∃ u, Reads e.control s xs u := by
  constructor
  · intro live
    obtain ⟨_, ex⟩ := succeeds_iff.mp live
    exact from_exec ok hs ex
  rintro ⟨u, run⟩
  induction run generalizing h with
  | nil =>
    refine Exec.succeeds (.done ?_)
    cases hs
    all_goals rfl
  | cons p _ ih =>
    exact prepend ok hs p (ih (taken ok hs p)) h

theorem one_iff (ok : e.safe) (hs : e.valid s) (a : Nat) :
    Succeeds e.control ⟨s, [a], []⟩ ↔ ∃ u, Takes e.control s a u := by
  rw [succeeds ok hs]
  constructor
  · rintro ⟨_, run⟩
    cases run with
    | cons p =>
      exact ⟨_, p⟩
  · rintro ⟨_, p⟩
    exact ⟨_, .cons p (.nil _)⟩

end Engine
end RustyLR.Queries
