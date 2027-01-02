import RustyLR.QueryMemo
import RustyLR.QueryOnline

/-! Derive the scope of a failed syntax-only attempt from a fresh traversal
    of the prefix. A plan that cannot shift leaves its input stack intact.
    Failures on shorter prefixes never enter this collection. -/
namespace RustyLR.Queries
open DFS

def misses (e : Engine) (reuse : Memo.Cache) (buf : List Nat) (i a : Nat) : List Failure :=
  ((Memo.replay e reuse [[(0, 0)]] buf).filter fun s => !e.shifts s a).map fun s =>
    ⟨i, some s⟩

variable {e : Engine} {x : Snapshot} {buf : List Nat} {d : Symbols}

theorem misses_iff (ok : e.safe) (reuse : Memo.Cache) (buf : List Nat) (i a j : Nat) (s : Stack) :
    s ∈ failed (misses e reuse buf i a) j ↔
      i = j ∧ Reads e.control [(0, 0)] buf s ∧ ¬ Succeeds e.control ⟨s, [a], []⟩ := by
  have root : ∀ u ∈ [[(0, 0)]], e.valid u := by
    exact List.forall_mem_singleton.mpr .root
  simp only [failed_iff, misses, List.mem_map, List.mem_filter, Memo.replay_iff ok root,
    List.mem_singleton, exists_eq_left]
  constructor
  · rintro ⟨_, ⟨v, ⟨read, no⟩, rfl⟩, rfl, eq⟩
    cases eq
    have valid := Engine.read_valid ok .root read
    exact ⟨rfl, read, by simpa [Engine.one_iff ok valid, ← Engine.shifts_iff ok valid] using no⟩
  · rintro ⟨rfl, read, no⟩
    have valid := Engine.read_valid ok .root read
    exact ⟨_, ⟨s, ⟨read, by simpa [Engine.one_iff ok valid, ← Engine.shifts_iff ok valid] using no⟩,
      rfl⟩, rfl, rfl⟩

/-- When no stack can shift, exhaustive syntax-only failure reports
    exactly the current stacks. Earlier failures and action rejections
    can be present in the log without contributing to this index. -/
def Exhausted (e : Engine) (d : Symbols) (x : Snapshot) (buf : List Nat) (i : Nat) :=
  ∀ reuse a, e.canShift d x a = false →
    (∀ tail, ¬ Succeeds e.control ⟨[(0, 0)], buf ++ a :: tail, []⟩) ∧
    ∀ prior, failed prior i = [] →
      let log := prior ++ misses e reuse buf i a
      (∀ s, s ∈ failed log i ↔ Current e.control d.err x s) ∧
      e.diagnostic d log i =
        if x.active.isSome then some ((e.expected d x).1.filter (· != d.err)) else none

theorem exhausted (ok : e.safe) (ready : e.Ready x)
    (all : ∀ s, Current e.control d.err x s ↔ Reads e.control [(0, 0)] buf s) (i : Nat) :
    Exhausted e d x buf i := by
  intro reuse a no
  have dead : ∀ s, Current e.control d.err x s → ¬ ∃ v, Takes e.control s a v := by
    intro s live shift
    exact Bool.noConfusion (no.symm.trans ((Engine.shift_iff ok ready).mpr ⟨s, live, shift⟩))
  constructor
  · intro tail run
    obtain ⟨s, live, yes⟩ := (Online.continuation ok ready all (a :: tail)).mpr run
    obtain ⟨_, path⟩ := (Engine.succeeds ok (Engine.current_valid ok ready live) (a :: tail) []).mp yes
    cases path with
    | cons shift =>
      exact dead s live ⟨_, shift⟩
  intro prior earlier log
  have scope (s) : s ∈ failed log i ↔ Current e.control d.err x s := by
    rw [show failed log i = failed (misses e reuse buf i a) i by
      simp only [log, failed, List.filterMap_append]
      unfold failed at earlier
      simp [earlier]]
    rw [misses_iff ok, ← all]
    refine ⟨fun h => h.2.1, fun live => ⟨rfl, live, ?_⟩⟩
    exact fun run => dead s live ((Engine.one_iff ok (Engine.current_valid ok ready live) a).mp run)
  refine ⟨scope, ?_⟩
  split
  · rename_i active
    exact Engine.same_scope e d active fun s => (scope s).trans (Engine.live_iff ok ready).symm
  · rename_i inactive
    have empty : failed log i = [] := by
      apply List.eq_nil_iff_forall_not_mem.mpr
      intro s h
      obtain ⟨_, someStack, _⟩ := (scope s).mp h
      simp [someStack] at inactive
    simp [Engine.diagnostic, empty]

end RustyLR.Queries
