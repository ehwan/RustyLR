import RustyLR.QueryAnswers
import RustyLR.QueryLayout

/-! Enumerate only occupied action keys. Reduction-free keys (including
    the single step at a chain offset) need no stack simulation. A goto
    report, in contrast, must inspect every reduction prefix. -/
namespace RustyLR.Queries.Enumeration
open DFS

def keys (t : Table) (q : Position) :=
  (t.entries.toList.filter (fun e => e.src == q)).map Entry.term

def pureShift (e : Engine) (q : Position) (a : Nat) :=
  (e.table.lookup q a).plan.rules.isEmpty

def terminals (e : Engine) (s : Stack) : List Nat :=
  match s with
  | [] => []
  | q :: _ => (keys e.table q).filter fun a => pureShift e q a || e.shifts s a

def goto (e : Engine) (d : Symbols) (s : Stack) (nt : Nat) : Bool :=
  match s with
  | [] => false
  | q :: _ => offers e.control s nt || (keys e.table q).any fun a =>
    a < d.terms + 2 && !pureShift e q a && (e.explore s a).any fun
      | .visit v => offers e.control v nt
      | .shifted _ => false

def expected (e : Engine) (d : Symbols) (x : Snapshot) :=
  let states := e.live d.err x
  let collected := states.flatMap (terminals e)
  ((List.range (d.terms + 2)).filter (fun a => d.empty != some a && collected.contains a),
   (List.range d.nts).filter (fun nt => states.any fun s => goto e d s nt))

def diagnostic (e : Engine) (d : Symbols) (log : List Failure) (i : Nat) :=
  let states := failed log i
  if states.isEmpty then none else
    let collected := states.flatMap (terminals e)
    some ((List.range (d.terms + 2)).filter fun a =>
      a != d.err && d.empty != some a && collected.contains a)

def Coherent (e : Engine) := ∀ row ∈ e.table.entries, Layout.coherent row.cell = true

variable {e : Engine} {s : Stack} {a nt : Nat} {q : Position} {d : Symbols}

theorem keys_iff (cells : Coherent e) :
    a ∈ keys e.table q ↔ e.table.lookup q a ≠ {} := by
  rw [(Layout.lookup cells q a).1]
  simp [keys, List.mem_map, and_assoc]

private theorem occupied (cells : Coherent e) {m : Move}
    (hit : m ∈ choices e.control (q :: s) a) : a ∈ keys e.table q := by
  rw [keys_iff cells]
  intro empty
  change m ∈ order (e.table.lookup q a).plan at hit
  simp [empty, order] at hit

theorem terminals_iff (cells : Coherent e) (ok : e.safe) (hs : e.valid s) :
    a ∈ terminals e s ↔ e.shifts s a = true := by
  cases s with
  | nil =>
    cases hs
  | cons q s =>
    rw [terminals, List.mem_filter, Bool.or_eq_true, Engine.shifts_iff ok hs]
    constructor
    · rintro ⟨mem, yes | yes⟩
      · have shift := (Layout.lookup cells q a).2.1 ((keys_iff cells).mp mem)
          (List.isEmpty_iff.mp yes)
        exact ⟨_, .shift (shift_in_order.mpr shift)⟩
      · exact yes
    · rintro ⟨v, p⟩
      refine ⟨?_, .inr ⟨v, p⟩⟩
      cases p with
      | shift h | reduce h =>
        exact occupied cells h

theorem goto_iff (cells : Coherent e) (ok : e.safe) (hs : e.valid s) :
    goto e d s nt = true ↔ e.reports d s nt = true := by
  cases s with
  | nil =>
    cases hs
  | cons q s =>
    rw [Engine.reports_iff ok hs, goto]
    simp only [Bool.or_eq_true, List.any_eq_true, Bool.and_eq_true, decide_eq_true_eq,
      Bool.not_eq_true', Engine.explore_iff ok hs]
    constructor
    · rintro (here | ⟨k, _, ⟨lt, _⟩, v, path, visible⟩)
      · exact ⟨0, by omega, (q :: s), .here (q :: s), here⟩
      cases v with
      | shifted =>
        contradiction
      | visit =>
        exact ⟨k, lt, _, path, visible⟩
    · rintro ⟨k, lt, v, path, visible⟩
      cases path with
      | here =>
        exact .inl visible
      | @reduce _ i _ hit p =>
        refine .inr ⟨k, occupied cells hit, ⟨lt, ?_⟩, (Outcome.visit v), .reduce hit p, visible⟩
        change Move.reduce i ∈ order (e.table.lookup q k).plan at hit
        have mem := reduce_in_order.mp hit
        simpa [pureShift] using List.ne_nil_of_mem mem

private theorem union (cells : Coherent e) (ok : e.safe) {ss : List Stack}
    (valid : ∀ s ∈ ss, e.valid s) (a : Nat) :
    (ss.flatMap (terminals e)).contains a = ss.any (fun s => e.shifts s a) := by
  rw [Bool.eq_iff_iff, List.contains_iff_mem, List.mem_flatMap, List.any_eq_true]
  exact exists_congr fun s => and_congr_right fun h => terminals_iff cells ok (valid s h)

theorem expected_eq (cells : Coherent e) (ok : e.safe) {x : Snapshot} (ready : e.Ready x) :
    expected e d x = e.expected d x := by
  have valid : ∀ s ∈ e.live d.err x, e.valid s :=
    fun _ h => Engine.current_valid ok ready ((Engine.live_iff ok ready).mp h)
  simp only [expected, Engine.expected, union cells ok valid, Prod.mk.injEq, true_and]
  have eq : ∀ k, (e.live d.err x).any (fun s => goto e d s k) =
      (e.live d.err x).any (fun s => e.reports d s k) := by
    intro k
    rw [Bool.eq_iff_iff, List.any_eq_true, List.any_eq_true]
    exact exists_congr fun s => and_congr_right fun h => goto_iff cells ok (valid s h)
  simp only [eq]

theorem diagnostic_eq (cells : Coherent e) (ok : e.safe) {log : List Failure} {i : Nat}
    (valid : ∀ s ∈ failed log i, e.valid s) :
    diagnostic e d log i = e.diagnostic d log i := by
  simp only [diagnostic, Engine.diagnostic, union cells ok valid]

-- A checkpoint stores the state alone, without a fold or chain offset.
def pendingShift (e : Engine) (s : Stack) (a : Nat) : List Stack :=
  match s with
  | [] => []
  | q :: _ => (e.table.lookup q a).edge.toList.map fun edge => (edge.target.1, 0) :: s

/-- A competing shift needs only its target state, even with folds
    and compressed chains elsewhere in the table. -/
theorem saved_shift (cells : Coherent e) (ok : e.safe) (hs : e.valid s)
    (hit : Move.shift ∈ choices e.control s a) (long : 2 ≤ (choices e.control s a).length) :
    pendingShift e s a = [next e.control s a .shift] := by
  cases s with
  | nil =>
    cases hs
  | cons q xs =>
    have ready := (Engine.step ok hs hit).1
    have rule : (e.table.lookup q a).plan.rules ≠ [] := by
      intro empty
      change 2 ≤ (order (e.table.lookup q a).plan).length at long
      have sh := shift_in_order.mp hit
      change (e.table.lookup q a).plan.shift = true at sh
      simp [order, empty, sh] at long
    cases edge : (e.table.lookup q a).edge with
    | none =>
      simp [transition, Engine.control, Table.machine, edge] at ready
    | some d =>
      obtain ⟨noPop, zero⟩ := (Layout.lookup cells q a).2.2 d edge rule
      simp [pendingShift, next, child, transition, Engine.control, Table.machine, edge, noPop]
      exact Prod.ext rfl zero.symm

-- The runtime enumerates keys without a special filter for virtual starts.
-- It enters a query after at least the start shift. An append can pop
-- several frames, so check the newly exposed target in this case too.
def Started (u : Stack) := u.head? ≠ some (0, 0)

abbrev Bounded (e : Engine) (d : Symbols) := Layout.Columns e.table d.terms d.nts

variable {u : Stack}

private theorem afterShift (bounds : Bounded e d) (s : Stack) (a : Nat) :
    Started (next e.control s a .shift) := by
  cases s with
  | nil =>
    simp [Started, next, child, transition]
  | cons q xs =>
    cases he : (e.table.lookup q a).edge with
    | none =>
      simp [Started, next, child, transition, Engine.control, Table.machine, he]
    | some edge =>
      have proper := bounds.target q a edge he
      cases hn : edge.append with
      | none =>
        simpa [Started, next, child, transition, Engine.control, Table.machine, he, hn] using proper
      | some n =>
        by_cases found : ((q :: xs).drop n).head? = some edge.target
        all_goals simp [Started, next, child, transition, Engine.control, Table.machine, he, hn, guard,
            found, -List.head?_drop, proper, failure]

theorem started_takes (bounds : Bounded e d) (hit : Takes e.control s a u) : Started u := by
  unfold Takes at hit
  generalize eq : Outcome.shifted u = v at hit
  induction hit with
  | here =>
    contradiction
  | shift =>
    cases eq
    exact afterShift bounds _ a
  | reduce _ _ ih =>
    exact ih eq

theorem started_reads (bounds : Bounded e d) {xs : List Nat} (path : Reads e.control s xs u)
    (begun : xs ≠ [] ∨ Started s) : Started u := by
  induction path with
  | nil =>
    exact begun.resolve_left (by simp)
  | cons hit _ ih =>
    exact ih (.inr (started_takes bounds hit))

private theorem started_unwind (bounds : Bounded e d) (p : Unwind e.control a s u) :
    Started u := by
  induction p with
  | found hit =>
    exact started_takes bounds hit
  | pop _ _ ih =>
    exact ih

theorem started_current (bounds : Bounded e d) {x : Snapshot}
    (active : ∀ s ∈ x.active, Started s) (live : Current e.control d.err x u) : Started u := by
  obtain ⟨s, h, rfl | ⟨cp, _, _, _, _, _, _, _, start, more⟩⟩ := live
  · exact active u h
  apply started_reads bounds more
  right
  unfold Start at start
  split at start
  · exact started_takes bounds start.takes
  · obtain ⟨_, first, retry | ⟨_, rfl⟩⟩ := start
    · exact started_takes bounds retry
    · exact started_takes bounds first.takes
  · obtain ⟨_, first, retry | ⟨_, rfl⟩⟩ := start
    · exact started_takes bounds retry
    · exact started_unwind bounds first

theorem terminal_bound (bounds : Bounded e d) (cells : Coherent e)
    (begun : Started s) (hit : a ∈ terminals e s) : a < d.terms + 2 := by
  cases s with
  | nil =>
    simp [terminals] at hit
  | cons q xs =>
    simp [Started] at begun
    have occupied := (keys_iff cells).mp (List.mem_filter.mp hit).1
    exact Nat.lt_of_not_ge fun ge => occupied (bounds.privateStart q a ge begun)

/-- No out-of-range key in either vector is suppressed by the
    specification's range. Only the empty fallback requires filtering. -/
def Public (e : Engine) (d : Symbols) (x : Snapshot) :=
  (∀ k, k ∈ (e.expected d x).1 ↔ d.empty ≠ some k ∧
    k ∈ (e.live d.err x).flatMap (terminals e)) ∧
  ∀ k, k ∈ (e.expected d x).2 ↔ ∃ s, Current e.control d.err x s ∧ Report e.control d s k

theorem public_keys (bounds : Bounded e d) (cells : Coherent e) (ok : e.safe) {x : Snapshot}
    (ready : e.Ready x) (active : ∀ s ∈ x.active, Started s) : Public e d x := by
  constructor
  · intro k
    rw [← expected_eq cells ok ready]
    simp only [expected, List.mem_filter, List.mem_range, Bool.and_eq_true, bne_iff_ne,
      List.contains_iff_mem]
    refine and_iff_right_of_imp fun h => ?_
    obtain ⟨s, live, hit⟩ := List.mem_flatMap.mp h.2
    exact terminal_bound bounds cells (started_current bounds active ((Engine.live_iff ok ready).mp live)) hit
  · intro k
    rw [Engine.report_iff ok ready]
    refine and_iff_right_of_imp fun h => ?_
    obtain ⟨_, _, _, _, v, _, offer⟩ := h
    cases v with
    | nil =>
      contradiction
    | cons q _ =>
      exact bounds.nonterminal q.1 k offer

theorem diagnostic_keys (bounds : Bounded e d) (cells : Coherent e) (ok : e.safe)
    {log : List Failure} {i : Nat} {out : List Nat}
    (valid : ∀ s ∈ failed log i, e.valid s ∧ Started s)
    (result : e.diagnostic d log i = some out) (k : Nat) :
    k ∈ out ↔ (k ≠ d.err ∧ d.empty ≠ some k) ∧ k ∈ (failed log i).flatMap (terminals e) := by
  rw [← diagnostic_eq cells ok (fun s mem => (valid s mem).1)] at result
  unfold diagnostic at result
  dsimp only at result
  split at result
  · contradiction
  obtain rfl := Option.some.inj result
  simp only [List.mem_filter, List.mem_range, Bool.and_eq_true, bne_iff_ne, List.contains_iff_mem]
  refine and_iff_right_of_imp fun h => ?_
  obtain ⟨s, mem, hit⟩ := List.mem_flatMap.mp h.2
  exact terminal_bound bounds cells (valid s mem).2 hit

end RustyLR.Queries.Enumeration
