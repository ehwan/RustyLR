import RustyLR.Queries

/-! At a fixed lookahead, different reduction paths can reach the same
    stack. A traversal may suppress any such repeated visit. The cache is
    local to the lookahead and compares entire stacks, including offsets. -/
namespace RustyLR.Queries.Memo
open DFS

abbrev Cache := Stack → Bool

def rules (t : Machine) (a : Nat) (s : Stack) := (moves t ⟨s, [a], []⟩).rules
def descend (t : Machine) (a : Nat) (s : Stack) (i : Nat) := next t s a (.reduce i)

def visit (t : Machine) (a : Nat) (reuse : Cache) : Nat → Stack → List Stack → List Stack
  | 0, _, seen => seen
  | n + 1, s, seen =>
    if reuse s && seen.contains s then seen
    else (rules t a s).foldl (fun acc i => visit t a reuse n (descend t a s i) acc) (s :: seen)

def emit (t : Machine) (a : Nat) (s : Stack) : List Outcome :=
  .visit s :: if (choices t s a).contains .shift then [.shifted (next t s a .shift)] else []

def explore (e : Engine) (s : Stack) (a : Nat) (reuse : Cache) :=
  (visit e.control a reuse (e.height s a + 1) s []).flatMap (emit e.control a)

variable {t : Machine} {a : Nat} {s u : Stack} {old mid out : List Stack}

/-- Previously seen stacks stay in the cache. Newly inserted stacks are
    reachable, and every reduction out of a new stack has been explored. -/
private structure Added (t : Machine) (a : Nat) (s : Stack) (old out : List Stack) : Prop where
  keep : old ⊆ out
  reached : ∀ v ∈ out, v ∈ old ∨ Path t a s (.visit v)
  closed : ∀ v ∈ out, v ∈ old ∨ ∀ i ∈ rules t a v, descend t a v i ∈ out

private theorem unchanged (t : Machine) (a : Nat) (s : Stack) (old : List Stack) :
    Added t a s old old :=
  ⟨fun _ h => h, fun _ h => .inl h, fun _ h => .inl h⟩

private theorem Added.thenVisit (left : Added t a s old mid)
    (right : Added t a u mid out)
    (link : ∀ v, Path t a u (.visit v) → Path t a s (.visit v)) :
    Added t a s old out where
  keep _ h := right.keep (left.keep h)
  reached v hv := (right.reached v hv).elim (left.reached v) (fun h => .inr (link v h))
  closed v hv := by
    rcases right.closed v hv with h | h
    · exact (left.closed v h).imp_right fun closed i hit => right.keep (closed i hit)
    · exact .inr h

private theorem siblings (t : Machine) (a : Nat) (s : Stack) (f : Stack → List Stack → List Stack)
    (rs : List Nat) (enabled : rs ⊆ rules t a s)
    (one : ∀ i ∈ rs, ∀ seen, let u := descend t a s i
      u ∈ f u seen ∧ Added t a u seen (f u seen)) (old : List Stack) :
    let out := rs.foldl (fun acc i => f (descend t a s i) acc) old
    Added t a s old out ∧ ∀ i ∈ rs, descend t a s i ∈ out := by
  induction rs generalizing old with
  | nil =>
    exact ⟨unchanged .., by simp⟩
  | cons i rs ih =>
    have hit := enabled List.mem_cons_self
    obtain ⟨mem, first⟩ := one i List.mem_cons_self old
    obtain ⟨later, all⟩ := ih (fun _ h => enabled (List.mem_cons_of_mem i h))
      (fun j h => one j (List.mem_cons_of_mem i h)) (f (descend t a s i) old)
    have first' := (unchanged t a s old).thenVisit first
      (fun _ h => .reduce (reduce_in_order.mpr hit) h)
    refine ⟨first'.thenVisit later (fun _ h => h), ?_⟩
    exact List.forall_mem_cons.mpr ⟨later.keep mem, all⟩

variable {e : Engine} {reuse : Cache}

private theorem full (ok : e.safe) (hs : e.valid s) {n : Nat} (depth : e.height s a < n)
    (seen : List Stack) :
    let out := visit e.control a reuse n s seen
    s ∈ out ∧ Added e.control a s seen out := by
  induction n generalizing s seen with
  | zero =>
    omega
  | succ n ih =>
    rw [visit]
    split
    · rename_i hit
      exact ⟨List.contains_iff_mem.mp (Bool.and_eq_true_iff.mp hit).2, unchanged ..⟩
    obtain ⟨all, done⟩ := siblings e.control a s (visit e.control a reuse n)
      (rules e.control a s) (fun _ h => h) (fun _ hr =>
        let hit := reduce_in_order.mpr hr
        ih (Engine.step ok hs hit).2.1 (Nat.lt_of_lt_of_le (Engine.shorter ok hs hit)
          (Nat.le_of_lt_succ depth))) (s :: seen)
    refine ⟨all.keep List.mem_cons_self, ⟨fun _ h => all.keep (List.mem_cons_of_mem s h), ?_, ?_⟩⟩
    · intro v hv
      rcases all.reached v hv with h | h
      · rcases List.mem_cons.mp h with rfl | h
        · exact .inr (.here v)
        · exact .inl h
      · exact .inr h
    · intro v hv
      rcases all.closed v hv with h | h
      · rcases List.mem_cons.mp h with rfl | h
        · exact .inr done
        · exact .inl h
      · exact .inr h

private theorem extend {v : Outcome} (p : Path t a s (.visit u)) (q : Path t a u v) :
    Path t a s v := by
  generalize eq : Outcome.visit u = w at p
  induction p with
  | here =>
    cases eq
    exact q
  | shift =>
    contradiction
  | reduce hit _ ih =>
    exact .reduce hit (ih eq)

/-- Reuse only forks, every stack or no stacks. Membership of both
    shift endpoints and intermediate visits is independent of that choice. -/
theorem explore_iff (ok : e.safe) (hs : e.valid s) (a : Nat) (reuse : Cache) (v : Outcome) :
    v ∈ explore e s a reuse ↔ Path e.control a s v := by
  obtain ⟨start, all⟩ := full (a := a) (reuse := reuse) ok hs (Nat.lt_succ_self (e.height s a)) []
  rw [explore, List.mem_flatMap]
  constructor
  · rintro ⟨u, mem, out⟩
    have reached := (all.reached u mem).resolve_left (by simp)
    rw [emit, List.mem_cons] at out
    rcases out with rfl | out
    · exact reached
    split at out
    · rename_i hit
      obtain rfl := List.mem_singleton.mp out
      exact extend reached (.shift (List.contains_iff_mem.mp hit))
    · contradiction
  · intro run
    suffices ∀ u ∈ visit e.control a reuse (e.height s a + 1) s [], ∀ w, Path e.control a u w →
        ∃ r ∈ visit e.control a reuse (e.height s a + 1) s [], w ∈ emit e.control a r from
      this s start v run
    intro u h w p
    induction p with
    | here =>
      exact ⟨_, h, List.mem_cons_self⟩
    | shift hit =>
      exact ⟨_, h, by simp [emit, hit]⟩
    | reduce hit _ ih =>
      exact ih (((all.closed _ h).resolve_left (by simp)) _ (reduce_in_order.mp hit))

/-- Replay uses another, independent set of shifted stacks after each
    buffered symbol. Duplicate derivations are irrelevant to a query. -/
def frontier (e : Engine) (reuse : Cache) (ss : List Stack) (a : Nat) : List Stack :=
  (Std.HashSet.ofList (ss.flatMap fun s => (explore e s a reuse).filterMap Engine.shifted)).toList

theorem frontier_iff (ok : e.safe) {ss : List Stack}
    (valid : ∀ s ∈ ss, e.valid s) (reuse : Cache) :
    u ∈ frontier e reuse ss a ↔ ∃ s ∈ ss, Takes e.control s a u := by
  simp only [frontier, Std.HashSet.mem_toList, Std.HashSet.mem_ofList, List.contains_iff_mem,
    List.mem_flatMap, Engine.shifted_iff]
  exact exists_congr fun s => and_congr_right fun h => explore_iff ok (valid s h) a reuse (Outcome.shifted u)

def replay (e : Engine) (reuse : Cache) (ss : List Stack) (xs : List Nat) :=
  xs.foldl (frontier e reuse) ss

theorem replay_iff (ok : e.safe) {ss : List Stack}
    (valid : ∀ s ∈ ss, e.valid s) (reuse : Cache) (xs : List Nat) :
    u ∈ replay e reuse ss xs ↔ ∃ s ∈ ss, Reads e.control s xs u := by
  induction xs generalizing ss with
  | nil =>
    constructor
    · exact fun h => ⟨u, h, .nil u⟩
    · rintro ⟨_, h, run⟩
      cases run
      exact h
  | cons a xs ih =>
    have live : ∀ s ∈ frontier e reuse ss a, e.valid s := by
      intro s h
      obtain ⟨v, mem, p⟩ := (frontier_iff ok valid reuse).mp h
      exact Engine.taken ok (valid v mem) p
    change u ∈ replay e reuse (frontier e reuse ss a) xs ↔ _
    rw [ih live]
    constructor
    · rintro ⟨_, h, run⟩
      obtain ⟨v, mem, p⟩ := (frontier_iff ok valid reuse).mp h
      exact ⟨v, mem, .cons p run⟩
    · rintro ⟨v, mem, run⟩
      cases run with
      | cons p rest =>
        exact ⟨_, (frontier_iff ok valid reuse).mpr ⟨v, mem, p⟩, rest⟩

end RustyLR.Queries.Memo
