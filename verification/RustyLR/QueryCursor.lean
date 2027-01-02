import RustyLR.QueryEnumeration
import RustyLR.QueryOnline

/-! Replay the stored reduction IDs directly, then push the saved state.
    The checked interpreter also handles arbitrary invalid cursors. The
    direct form needs evidence that the saved choices belong to the cell. -/
namespace RustyLR.Queries.SavedActions
open DFS Enumeration

def Enabled (t : Machine) (s : Stack) (a : Nat) (p : Saved) :=
  rest p ⊆ choices t s a ∧ (p.late = true → 2 ≤ (choices t s a).length)

def Fits (t : Machine) (err : Nat) (cp : Checkpoint) (a : Nat) :=
  match cp.kind with
  | .pending p => Enabled t cp.stack a p
  | .pendingError p => Enabled t cp.stack err p
  | .panic => True

def Buffered (t : Machine) (err : Nat) (x : Snapshot) :=
  ∀ cp ∈ x.saved, ∃ a tail, Engine.remaining x cp.index = a :: tail ∧ Fits t err cp a

def dispatch (e : Engine) (s : Stack) (a : Nat) (p : Saved) :=
  let reduced := p.ids.reverse.flatMap fun i => e.advance (next e.control s a (.reduce i)) a
  reduced ++ (if p.late then pendingShift e s a else [])

def start (e : Engine) (err : Nat) (cp : Checkpoint) (a : Nat) :=
  match cp.kind with
  | .pending p => dispatch e cp.stack a p
  | .pendingError p => (dispatch e cp.stack err p).flatMap (e.retry a)
  | .panic => (e.unwind err cp.stack).flatMap (e.retry a)

def restore (e : Engine) (err : Nat) (x : Snapshot) (cp : Checkpoint) :=
  match Engine.remaining x cp.index with
  | [] => []
  | a :: tail => (start e err cp a).flatMap (e.replay tail)

def live (e : Engine) (err : Nat) (x : Snapshot) :=
  match x.active with
  | none => []
  | some s => s :: x.saved.reverse.flatMap (restore e err x)

variable {e : Engine} {t : Machine} {x : Snapshot} {s : Stack} {p : Saved}
  {a err : Nat} {cp : Checkpoint}

theorem of_suffix {before : List Move} {m : Move} (suffix : choices t s a = before ++ m :: rest p) :
    Enabled t s a p := by
  constructor
  · rw [suffix]
    exact fun _ hit => List.mem_append_right before (List.mem_cons_of_mem m hit)
  · intro late
    rw [suffix]
    simp [rest, late]
    omega

theorem buffered (stored : Online.Stored t x) (err : Nat) : Buffered t err x := by
  intro cp mem
  obtain ⟨pre, k, tail, p, before, m, input, idx, kind, suffix⟩ := stored cp mem
  refine ⟨k, tail, (Engine.remaining_iff ..).mpr ⟨pre, input, idx⟩, ?_⟩
  rw [Fits, kind]
  exact of_suffix suffix

theorem dispatch_eq (cells : Coherent e) (ok : e.safe) (hs : e.valid s)
    (valid : Enabled e.control s a p) :
    dispatch e s a p = e.select s a (rest p) := by
  have keep := List.filter_eq_self.mpr fun m h => List.contains_iff_mem.mpr (valid.1 h)
  simp only [Engine.select, keep]
  rw [rest, List.flatMap_append, List.filterMap_append]
  have reductions (ids : List Nat) :
      ids.flatMap (fun i => e.advance (next e.control s a (.reduce i)) a) =
        ((ids.map Move.reduce).flatMap (Engine.follow e.control s a
          (fun u => e.explore u a))).filterMap Engine.shifted := by
    induction ids with
    | nil =>
      rfl
    | cons i ids ih =>
      simp only [List.map_cons, List.flatMap_cons, List.filterMap_append, ih]
      rfl
  simp only [dispatch, reductions]
  cases late : p.late with
  | false =>
    rfl
  | true =>
    have hit := valid.1 (show Move.shift ∈ rest p by simp [rest, late])
    simp [saved_shift cells ok hs hit (valid.2 late), Engine.follow, Engine.shifted]

theorem start_eq (cells : Coherent e) (ok : e.safe) (hs : e.valid cp.stack)
    (valid : Fits e.control err cp a) :
    start e err cp a = e.start err cp a := by
  unfold Fits at valid
  unfold start Engine.start
  cases kind : cp.kind
  all_goals simp only [kind] at valid ⊢
  all_goals simp only [resume_order, dispatch_eq cells ok hs valid]

theorem live_eq (cells : Coherent e) (ok : e.safe) (ready : e.Ready x)
    (valid : Buffered e.control err x) :
    live e err x = e.live err x := by
  have eq : x.saved.reverse.map (restore e err x) =
      x.saved.reverse.map (e.restore err x) := by
    apply List.map_congr_left
    intro c h
    have mem := List.mem_reverse.mp h
    obtain ⟨k, tail, input, enabled⟩ := valid c mem
    simp only [restore, Engine.restore, input, start_eq cells ok (ready.2 c mem) enabled]
  cases act : x.active
  all_goals simp only [live, Engine.live, act, List.flatMap_def, eq]

end RustyLR.Queries.SavedActions
