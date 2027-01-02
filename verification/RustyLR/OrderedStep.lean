import RustyLR.OrderedGraph

/-! Relate two parser configurations by their stacks, inputs and visible
    histories. Show how a pair of moves preserves the relation, then handle
    silent unary reductions that advance just one of the two parsers. -/
namespace RustyLR.OrderedGraph
open DFS

inductive Inputs (m : Model) : List Nat → List Nat → Prop
  | endOfInput : Inputs m [] []
  | cons {a b : Nat} {xs ys : List Nat} :
      (a, b) ∈ m.alphabet → Inputs m xs ys → Inputs m (a :: xs) (b :: ys)

structure Related (m : Model) (g : Graph) (c d : Config) : Prop where
  stacks : Joined g c.stack d.stack
  input : Inputs m c.input d.input
  history : m.left.view c.history = m.right.view d.history

abbrev Enabled (t : Machine) (c : Config) (x : Move) :=
  (transition t c x).isSome = true

theorem reduce_step {t : Machine} {q : Position} {qs : List Position} {a : Nat}
    {as : List Nat} {h : Trace} {i u n : Nat}
    (rule : t.rule i = some (u, n))
    (ok : Enabled t ⟨q :: qs, a :: as, h⟩ (.reduce i)) :
    ∃ b bs k, (q :: qs).drop n = (b, 0) :: bs ∧ t.goto b u = some k ∧
      child t ⟨q :: qs, a :: as, h⟩ (.reduce i) =
        ⟨(k, 0) :: (b, 0) :: bs, a :: as, .reduce i :: h⟩ := by
  cases hd : (q :: qs).drop n with
  | nil =>
    simp [Enabled, transition, hd, rule] at ok
  | cons v bs =>
    obtain ⟨b, _ | off⟩ := v
    · cases hg : t.goto b u with
      | none =>
        simp [Enabled, transition, hd, rule, hg] at ok
      | some k =>
        exact ⟨b, bs, k, rfl, hg, by simp [child, transition, hd, rule, hg]⟩
    · simp [Enabled, transition, hd, rule] at ok

theorem Side.shift_step {m : Side} {q a b : Nat} (ok : m.target q a = some b)
    (qs : List Position) (as : List Nat) (h : Trace) : child m.machine ⟨(q, 0) :: qs, a :: as, h⟩ .shift =
      ⟨(b, 0) :: (q, 0) :: qs, as, .shift :: h⟩ := by
  unfold target cell at ok
  split at ok
  all_goals try contradiction
  rename_i x edge
  cases ok
  simp [child, transition, edge]

theorem Model.paired {m : Model} {g : Graph} {q p : Nat} {xs ys : List Position} {a b : Nat}
    {as bs : List Nat} {h k : Trace} {x y : Move}
    (ok : m.check g = true)
    (before : Related m g ⟨(q, 0) :: xs, a :: as, h⟩ ⟨(p, 0) :: ys, b :: bs, k⟩)
    (pair : m.action g (q, p) (a, b) x y = true)
    (left : Enabled m.left.machine ⟨(q, 0) :: xs, a :: as, h⟩ x)
    (right : Enabled m.right.machine ⟨(p, 0) :: ys, b :: bs, k⟩ y) :
    Related m g (child m.left.machine ⟨(q, 0) :: xs, a :: as, h⟩ x)
      (child m.right.machine ⟨(p, 0) :: ys, b :: bs, k⟩ y) := by
  obtain ⟨stack, input, history⟩ := before
  change m.left.view h = m.right.view k at history
  cases x
  all_goals cases y
  all_goals simp only [action] at pair
  all_goals try contradiction
  · split at pair
    all_goals try contradiction
    rename_i u n v l hr hs
    simp only [Bool.and_eq_true, List.contains_iff_mem, beq_iff_eq] at pair
    obtain ⟨⟨⟨⟨rfl, uv⟩, tags⟩, _⟩, _⟩ := pair
    obtain ⟨i, is, z, di, gi, ci⟩ := reduce_step hr left
    obtain ⟨j, js, w, dj, gj, cj⟩ := reduce_step hs right
    have nonempty : ((q, 0) :: xs).drop n ≠ [] := by
      rw [di]
      simp
    have rest := Joined.pop stack n nonempty
    rw [di, dj] at rest
    rw [ci, cj]
    refine ⟨.push (z, w) (i, j) (closed ok rest uv gi gj) rest, input, ?_⟩
    unfold Side.view at history
    simp only [Side.view, List.filterMap_cons, Side.event, tags, history]
  · split at pair
    all_goals try contradiction
    rename_i i j hi hj
    rw [Side.shift_step hi, Side.shift_step hj]
    cases input with
    | cons _ tail =>
      refine ⟨.push (i, j) (q, p) (by simpa using pair) stack, tail, ?_⟩
      simpa [Side.view, Side.event] using history

theorem Side.silent_spec {m : Side} {xs : List Move} {i : Nat} (h : m.silent xs = some i) :
    xs = [.reduce i] ∧ m.label i = none := by
  unfold silent at h
  split at h
  all_goals try contradiction
  split at h
  all_goals simp_all

theorem Side.unary {m : Side} {q : Nat} {xs : Stack} {a : Nat} {as : List Nat} {h : Trace}
    {i dst : Nat}
    (skip : m.skip (prev xs) i = some dst)
    (live : Enabled m.machine ⟨(q, 0) :: xs, a :: as, h⟩ (.reduce i)) :
    xs ≠ [] ∧ child m.machine ⟨(q, 0) :: xs, a :: as, h⟩ (.reduce i) =
      ⟨(dst, 0) :: xs, a :: as, .reduce i :: h⟩ := by
  unfold Side.skip at skip
  simp only [bind, Option.bind_eq_some_iff] at skip
  obtain ⟨⟨u, n⟩, rule, hit⟩ := skip
  split at hit
  all_goals try contradiction
  rename_i v eq
  cases eq
  obtain ⟨b, bs, j, base, goto, step⟩ := reduce_step rule live
  change xs = (b, 0) :: bs at base
  subst xs
  simp [prev, goto] at hit
  simp [step, hit]

theorem Joined.nonempty {g : Graph} {xs ys : Stack} (h : Joined g xs ys) :
    ∃ x y as bs, xs = (x, 0) :: as ∧ ys = (y, 0) :: bs := by
  cases h
  all_goals exact ⟨_, _, _, _, rfl, rfl⟩

theorem Joined.replace {g : Graph} {q p : Nat} {xs ys : List Position} {i j : Nat}
    (h : Joined g ((q, 0) :: xs) ((p, 0) :: ys)) (nonempty : xs ≠ [] ∨ ys ≠ [])
    (edge : ((i, j), (prev xs, prev ys)) ∈ g) : Joined g ((i, 0) :: xs) ((j, 0) :: ys) := by
  cases h with
  | root =>
    simp at nonempty
  | push _ b _ tail =>
    exact .push (i, j) b edge tail

theorem Model.skip_left {m : Model} {g : Graph} {q p : Nat} {xs ys : List Position}
    {a b : Nat} {as bs : List Nat} {h k : Trace} {i : Nat}
    (before : Related m g ⟨(q, 0) :: xs, a :: as, h⟩ ⟨(p, 0) :: ys, b :: bs, k⟩)
    (silent : m.left.label i = none)
    (edge : ((m.left.skip (prev xs) i).any fun z => g.contains ((z, p), (prev xs, prev ys))) = true)
    (live : Enabled m.left.machine ⟨(q, 0) :: xs, a :: as, h⟩ (.reduce i)) :
    Related m g (child m.left.machine ⟨(q, 0) :: xs, a :: as, h⟩ (.reduce i))
      ⟨(p, 0) :: ys, b :: bs, k⟩ := by
  cases hit : m.left.skip (prev xs) i
  all_goals simp [hit] at edge
  obtain ⟨more, step⟩ := Side.unary hit live
  rw [step]
  refine ⟨before.stacks.replace (.inl more) edge, before.input, ?_⟩
  simpa only [Side.view, List.filterMap_cons, Side.event, silent, Option.map_none] using before.history

theorem Model.skip_right {m : Model} {g : Graph} {q p : Nat} {xs ys : List Position}
    {a b : Nat} {as bs : List Nat} {h k : Trace} {i : Nat}
    (before : Related m g ⟨(q, 0) :: xs, a :: as, h⟩ ⟨(p, 0) :: ys, b :: bs, k⟩)
    (silent : m.right.label i = none)
    (edge : ((m.right.skip (prev ys) i).any fun z => g.contains ((q, z), (prev xs, prev ys))) = true)
    (live : Enabled m.right.machine ⟨(p, 0) :: ys, b :: bs, k⟩ (.reduce i)) :
    Related m g ⟨(q, 0) :: xs, a :: as, h⟩
      (child m.right.machine ⟨(p, 0) :: ys, b :: bs, k⟩ (.reduce i)) := by
  cases hit : m.right.skip (prev ys) i
  all_goals simp [hit] at edge
  obtain ⟨more, step⟩ := Side.unary hit live
  rw [step]
  refine ⟨before.stacks.replace (.inr more) edge, before.input, ?_⟩
  simpa only [Side.view, List.filterMap_cons, Side.event, silent, Option.map_none] using before.history

end RustyLR.OrderedGraph
