import RustyLR.QueryReplay
import RustyLR.StackDepth

/-! A syntactic query can visit reductions on a dead branch. Lift every
    such visit to a finite prefix, without assuming a successful shift or
    an accepting continuation. -/
namespace RustyLR.Queries
open DFS Encoding

variable {e : Engine} {s u : Stack} {a : Nat} {root : Config} {tail : List Nat} {h : Trace}

private theorem path_prefix {v : Outcome} (ok : e.safe) (hs : e.valid s)
    (p : Path e.control a s v) (atS : Prefix e.control root ⟨s, a :: tail, h⟩) :
    ∃ tr, Prefix e.control root ⟨v.stack, match v with
      | .visit _ => a :: tail
      | .shifted _ => tail, tr⟩ := by
  induction p generalizing h with
  | here =>
    exact ⟨h, atS⟩
  | @shift s hit =>
    have ready := (Engine.step ok hs hit).1
    rw [← Engine.enabled e.control s a tail h] at hit
    have run := atS.next hit
    rw [Engine.transfer ready] at run
    exact ⟨Move.shift :: h, run⟩
  | @reduce s i _ hit _ ih =>
    obtain ⟨ready, valid, _⟩ := Engine.step ok hs hit
    rw [← Engine.enabled e.control s a tail h] at hit
    have run := atS.next hit
    rw [Engine.transfer ready] at run
    exact ih valid run

private theorem reads_prefix {xs : List Nat} (ok : e.safe) (hs : e.valid s)
    (p : Reads e.control s xs u) (atS : Prefix e.control root ⟨s, xs ++ tail, h⟩) :
    ∃ tr, Prefix e.control root ⟨u, tail, tr⟩ := by
  induction p generalizing h with
  | nil =>
    exact ⟨h, atS⟩
  | cons step _ ih =>
    rw [List.cons_append] at atS
    obtain ⟨_, run⟩ := path_prefix ok hs step atS
    exact ih (Engine.taken ok hs step) run

/-- A separate bound for any valid starting stack. The actual sequence
    of columns can include synthetic error probes after recovery. -/
def LocalDepth (e : Engine) : Prop :=
  ∀ s, e.valid s → ∀ xs u, u ∈ e.replay xs s →
    u.length ≤ s.length + e.rank.cost e.table xs ∧
    ∀ a v, v ∈ e.explore u a →
      v.stack.length ≤ s.length + e.rank.cost e.table (xs ++ [a])

theorem local_depth (ok : e.safe) : LocalDepth e := by
  intro s valid xs u mem
  have read := (Engine.replay_iff ok valid).mp mem
  have extend (ys : List Nat) :=
    reads_prefix (root := ⟨s, xs ++ ys, []⟩) (h := []) (tail := ys) ok valid read .start
  constructor
  · obtain ⟨_, run⟩ := extend []
    simpa only [List.append_nil] using Ranking.path_bound ok valid run
  intro a v hit
  have good := Engine.read_valid ok valid read
  obtain ⟨_, run⟩ := extend [a]
  obtain ⟨_, walk⟩ := path_prefix ok good ((Engine.explore_iff ok good a v).mp hit) run
  exact Ranking.path_bound ok valid walk

/-- The prefix hypothesis follows from `Recognizes` at every exhaustive
    pause. A subset of these stacks suffices. Only ordinary classes and
    EOF are budgeted by the depth report, never a synthetic error probe. -/
def Depth (e : Engine) (src : Source) (d : StackDepth) : Prop :=
  ∀ i (xs : List Nat), i < src.starts → xs.all (· < src.terminals) = true →
  ∀ x, e.Ready x →
    (∀ u, Current e.control src.terminals x u →
      Reads e.control [(0, 0)] ((src.terminals + 2 + i) :: xs) u) →
    ∀ u ∈ e.live src.terminals x,
      u.length ≤ d.bound xs.length ∧
      (∀ v ∈ e.explore u (src.terminals + 1), v.stack.length ≤ d.bound xs.length) ∧
      (∀ a, a < src.terminals →
        ∀ v ∈ e.explore u a, v.stack.length ≤ d.bound (xs.length + 1))

theorem depth {p : Payload} {m : Logical} {rows : Program} {d : StackDepth} (ok : e.safe)
    (logicalOK : logical p = .ok m)
    (program : decodeProgram p m = .ok rows) (eq : e.control = machine p.source rows)
    (budget : DFS.Bounded p d) : Depth e p.source d := by
  obtain ⟨_, _, hm, _, decode, bound⟩ := budget
  rw [logicalOK] at hm
  cases hm
  rw [program] at decode
  cases decode
  rw [← eq] at bound
  intro i xs start legal x ready origin u live
  have read := origin u ((Engine.live_iff ok ready).mp live)
  have valid := Engine.read_valid ok .root read
  let eof := p.source.terminals + 1
  have check (a : Nat) (extra tail : List Nat)
      (more : extra.all (· < p.source.terminals) = true) (last : extra ++ [eof] = a :: tail) :
      u.length ≤ d.bound (xs ++ extra).length ∧
      ∀ v ∈ e.explore u a, v.stack.length ≤ d.bound (xs ++ extra).length := by
    let root : Config := ⟨[(0, 0)], ((p.source.terminals + 2 + i) :: xs) ++ (a :: tail), []⟩
    have init : initial p.source i (xs ++ extra) = some root := by
      simp [initial, start, legal, more, root, List.append_assoc, ← last, eof]
    obtain ⟨_, run⟩ := reads_prefix (root := root) (h := []) (tail := a :: tail) ok .root read .start
    refine ⟨bound i (xs ++ extra) root _ init run, ?_⟩
    intro v mem
    obtain ⟨_, walk⟩ := path_prefix ok valid ((Engine.explore_iff ok valid a v).mp mem) run
    exact bound i (xs ++ extra) root _ init walk
  have now := check eof [] [] rfl rfl
  simp only [List.append_nil] at now
  refine ⟨now.1, now.2, fun a ha => ?_⟩
  simpa only [List.length_append, List.length_singleton] using
    (check a [a] [eof] (by simp [ha]) rfl).2

end RustyLR.Queries
