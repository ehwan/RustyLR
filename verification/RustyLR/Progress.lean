import RustyLR.DFS

/-! A finite certificate for all stacks and all inputs of an LR machine.
    A stack is a path in a proposed predecessor graph. For each lookahead,
    assign natural numbers to the top position and to every stack edge.
    A shift shortens the input. A reduction must decrease the sum of the
    numbers, even if it pushes an extra frame. -/
namespace RustyLR.DFS

structure Entry where
  src : Position
  term : Nat
  cell : Cell
  deriving Inhabited

structure Table where
  entries : Array Entry
  rule : Nat → Option (Nat × Nat)
  goto : Nat → Nat → Option Nat

def Table.lookup (t : Table) (q : Position) (a : Nat) : Cell :=
  match t.entries.find? (fun e => e.src == q && e.term == a) with
  | some e => e.cell
  | none => {}

def Table.machine (t : Table) : Machine := ⟨t.lookup, t.rule, t.goto⟩

/-- A missing table entry has no enabled move. -/
theorem Table.entry_of_move {t : Table} {q : Position} {a : Nat} {m : Move}
    (enabled : m ∈ order (t.lookup q a).plan) :
    ⟨q, a, t.lookup q a⟩ ∈ t.entries := by
  unfold Table.lookup at enabled ⊢
  split at enabled
  · rename_i e h
    have matched := Array.find?_some h
    simp only [Bool.and_eq_true, beq_iff_eq] at matched
    obtain ⟨rfl, rfl⟩ := matched
    exact Array.mem_of_find?_eq_some h
  · simp [order] at enabled

/-- Neither construction of the graph nor synthesis of a rank is trusted.
    Every push must belong to the graph, even after a reduction. -/
structure Ranking where
  pred : Position → List Position
  top : Nat → Position → Nat
  edge : Nat → Position → Position → Nat

namespace Ranking
variable {t : Table} {r : Ranking}

/-- Includes the implicit bottom frame at state zero. -/
inductive Valid (r : Ranking) : List Position → Prop
  | root : Valid r [(0, 0)]
  | push {q b : Position} {tail : List Position} :
      Valid r (b :: tail) → b ∈ r.pred q → Valid r (q :: b :: tail)

def weight (r : Ranking) (a : Nat) : List Position → Nat
  | q :: b :: tail => r.edge a b q + weight r a (b :: tail)
  | _ => 0

def measure (r : Ranking) (c : Config) : Nat × Nat :=
  (c.input.length, match c.input, c.stack with
    | a :: _, q :: _ => r.top a q + r.weight a c.stack
    | _, _ => 0)

abbrev Layer := List (Position × Nat)
private abbrev Minima := Std.HashMap Position Nat

private def update (acc : Minima) (x : Position × Nat) : Minima :=
  let (b, w) := x
  acc.insert b (min w (acc.getD b w))

private def compress (xs : Layer) : Layer :=
  (xs.foldl update ∅).toList

/-- If paths meet, check the smallest sum. A proof for this sum suffices
    for the same base with any larger cost, including a different stack. -/
private theorem compress_le {q : Position} {w : Nat} {xs : Layer} (h : (q, w) ∈ xs) :
    ∃ v, (q, v) ∈ compress xs ∧ v ≤ w := by
  have aux : ∀ (ys : Layer) (acc : Minima),
      (q, w) ∈ ys ∨ (∃ v, acc[q]? = some v ∧ v ≤ w) →
      ∃ v, (ys.foldl update acc)[q]? = some v ∧ v ≤ w := by
    intro ys
    induction ys with
    | nil =>
      simp
    | cons x ys ih =>
      obtain ⟨b, c⟩ := x
      intro acc seen
      apply ih
      rcases seen with here | ⟨v, hv, le⟩
      · rcases List.mem_cons.mp here with eqn | rest
        · cases eqn
          exact .inr ⟨_, Std.HashMap.getElem?_insert_self, Nat.min_le_left w (Std.HashMap.getD acc q w)⟩
        · exact .inl rest
      · right
        simp only [update, Std.HashMap.getElem?_insert, beq_iff_eq]
        split
        · subst b
          exact ⟨_, rfl, by simpa [Std.HashMap.getD_eq_getD_getElem?, hv]
            using Nat.le_trans (Nat.min_le_right c v) le⟩
        · exact ⟨v, hv, le⟩
  simpa only [compress, Std.HashMap.mem_toList_iff_getElem?_eq_some] using
    aux xs ∅ (.inl h)

private def advance (r : Ranking) (a : Nat) (xs : Layer) : Layer :=
  compress (xs.flatMap fun (q, w) => (r.pred q).map fun b => (b, w + r.edge a b q))

/-- One layer per frame, at most one minimum per position. Stop on a pop
    of the bottom even when that path has no predecessor in the graph. -/
private def walk (r : Ranking) (a : Nat) (f : Position → Nat → Bool) : Nat → Layer → Bool
  | 0, xs => xs.all fun (q, w) => f q w
  | n + 1, xs =>
    xs.all (fun x => x.1 != (0, 0)) && walk r a f n (r.advance a xs)

def pop (r : Ranking) (a n : Nat) (q : Position) (f : Position → Nat → Bool) : Bool :=
  r.walk a f n [(q, 0)]

private theorem walk_sound {a n : Nat} {q : Position} {tail : List Position}
    {f : Position → Nat → Bool} {xs : Layer} {w : Nat}
    (stack : Valid r (q :: tail)) (seen : (q, w) ∈ xs)
    (ok : r.walk a f n xs = true) :
    ∃ b rest cost, (q :: tail).drop n = b :: rest ∧ Valid r (b :: rest) ∧
      cost + r.weight a (b :: rest) ≤ w + r.weight a (q :: tail) ∧ f b cost = true := by
  induction n generalizing q tail xs w with
  | zero =>
    exact ⟨q, tail, w, rfl, stack, Nat.le_refl (w + r.weight a (q :: tail)), List.all_eq_true.mp ok (q, w) seen⟩
  | succ n ih =>
    rw [walk, Bool.and_eq_true, List.all_eq_true] at ok
    cases stack with
    | root =>
      simpa using ok.1 ((0, 0), w) seen
    | @push _ b rest base edge =>
      have reach : ∃ v, (b, v) ∈ r.advance a xs ∧ v ≤ w + r.edge a b q :=
        compress_le (List.mem_flatMap.mpr ⟨_, seen, List.mem_map.mpr ⟨b, edge, rfl⟩⟩)
      obtain ⟨v, mem, le⟩ := reach
      obtain ⟨p, ys, cost, h, valid, le', yes⟩ := ih base mem ok.2
      exact ⟨p, ys, cost, h, valid, by
          rw [weight]
          omega, yes⟩

theorem pop_sound {a n : Nat} {q : Position} {tail : List Position}
    {f : Position → Nat → Bool} (stack : Valid r (q :: tail))
    (ok : r.pop a n q f = true) :
    ∃ b rest cost, (q :: tail).drop n = b :: rest ∧ Valid r (b :: rest) ∧
      cost + r.weight a (b :: rest) ≤ r.weight a (q :: tail) ∧ f b cost = true := by
  simpa using walk_sound stack (show (q, 0) ∈ [(q, 0)] from by simp) ok

def permits (r : Ranking) (t : Table) (q : Position) (a : Nat) (cell : Cell) : Move → Bool
  | .shift =>
    match cell.edge with
    | none => false
    | some e =>
      match e.append with
      | none => (r.pred e.target).contains q
      | some n => r.pop a n q (fun b _ => b == e.target)
  | .reduce id =>
    match t.rule id with
    | none => false
    | some (lhs, n) =>
      r.pop a n q fun b w =>
        match t.goto b.1 lhs with
        | none => false
        | some dst =>
          let d := (dst, 0)
          b.2 == 0 && (r.pred d).contains b &&
            r.top a d + r.edge a b d < r.top a q + w

def active (r : Ranking) (q : Position) : Bool :=
  q == (0, 0) || !(r.pred q).isEmpty

theorem valid_active {q : Position} {tail : List Position} (stack : Valid r (q :: tail)) :
    r.active q = true := by
  cases stack with
  | root =>
    simp [active]
  | push _ edge =>
    simp [active, List.ne_nil_of_mem edge]

def checks (r : Ranking) (t : Table) : Bool :=
  t.entries.all fun e => !r.active e.src ||
    (order e.cell.plan).all (r.permits t e.src e.term e.cell)

private theorem at_cell (ok : r.checks t = true) {q : Position} {a : Nat} {m : Move}
    {tail : List Position} (stack : Valid r (q :: tail))
    (enabled : m ∈ order (t.lookup q a).plan) :
    r.permits t q a (t.lookup q a) m = true := by
  have valid := Array.all_eq_true_iff_forall_mem.mp ok _ (Table.entry_of_move enabled)
  simp only [valid_active stack, Bool.not_true, Bool.false_or, List.all_eq_true] at valid
  exact valid m enabled

abbrev Smaller := Prod.Lex (· < · : Nat → Nat → Prop) (· < · : Nat → Nat → Prop)

/-- No branch can encounter a missing goto, underflow, or an invalid
    append. A reduction cannot return to the same configuration. -/
theorem step (ok : r.checks t = true) {c : Config} (stack : Valid r c.stack)
    {m : Move} (enabled : m ∈ order (moves t.machine c)) :
    (transition t.machine c m).isSome = true ∧
    Valid r (child t.machine c m).stack ∧
    Smaller (r.measure (child t.machine c m)) (r.measure c) := by
  rcases c with ⟨_ | ⟨q, qs⟩, _ | ⟨a, as⟩, h⟩
  · simp [moves, order] at enabled
  · simp [moves, order] at enabled
  · simp [moves, order] at enabled
  have p := at_cell (q := q) (a := a) (m := m) ok stack enabled
  cases m with
  | shift =>
    -- Both ordinary shifts and appends consume exactly one token.
    cases he : (t.lookup q a).edge with
    | none =>
      simp [permits, he] at p
    | some e =>
      cases hn : e.append with
      | none =>
        simp [permits, he, hn] at p
        simp [child, transition, Table.machine, he, hn]
        refine ⟨.push stack p, ?_⟩
        apply Prod.Lex.left
        exact Nat.lt_succ_self as.length
      | some n =>
        simp only [permits, he, hn] at p
        obtain ⟨b, ys, _, drop, valid, _, same⟩ := pop_sound stack p
        have eqn : b = e.target := by
          exact eq_of_beq same
        subst b
        simp [child, transition, Table.machine, he, hn, drop, guard, -List.head?_drop]
        refine ⟨valid, ?_⟩
        apply Prod.Lex.left
        exact Nat.lt_succ_self as.length
  | reduce id =>
    -- A reduction keeps the input, so the combined state and stack rank must fall.
    cases hr : t.rule id with
    | none =>
      simp [permits, hr] at p
    | some x =>
      obtain ⟨lhs, n⟩ := x
      simp only [permits, hr] at p
      obtain ⟨⟨b, off⟩, ys, w, drop, valid, eqn, good⟩ := pop_sound stack p
      cases hg : t.goto b lhs with
      | none =>
        simp [hg] at good
      | some d =>
        simp only [hg, Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem,
          decide_eq_true_eq] at good
        obtain ⟨⟨rfl, mem⟩, less⟩ := good
        simp [child, transition, Table.machine, hr, drop, hg]
        refine ⟨.push valid mem, ?_⟩
        apply Prod.Lex.right
        simp only [weight]
        omega

private theorem covered_mono {m : Machine} {c : Config} {n k : Nat}
    (ok : covered m n c = true) (le : n ≤ k) : covered m k c = true := by
  induction n generalizing c k with
  | zero =>
    simp [covered] at ok
  | succ n ih =>
    cases k with
    | zero =>
      omega
    | succ k =>
      simp only [covered, Bool.or_eq_true, List.all_eq_true, Bool.and_eq_true] at ok ⊢
      exact ok.imp_right fun all a h => ⟨(all a h).1, ih (all a h).2 (by omega)⟩

private theorem common_depth {m : Machine} {c : Config} {ms : List Move}
    (each : ∀ a ∈ ms, ∃ n, covered m n (child m c a) = true) :
    ∃ n, ∀ a ∈ ms, covered m n (child m c a) = true := by
  induction ms with
  | nil =>
    exact ⟨0, by simp⟩
  | cons a ms ih =>
    obtain ⟨i, hi⟩ := each a (by simp)
    obtain ⟨j, hj⟩ := ih (fun b h => each b (by simp [h]))
    refine ⟨max i j, ?_⟩
    intro b h
    rcases List.mem_cons.mp h with rfl | rest
    · exact covered_mono hi (Nat.le_max_left i j)
    · exact covered_mono (hj b rest) (Nat.le_max_right i j)

/-- Well-founded descent covers each child. Finite branching gives a
    single depth covering the entire tree, including failing siblings. -/
theorem complete (ok : r.checks t = true) (c : Config) (stack : Valid r c.stack) :
    ∃ n, covered t.machine n c = true := by
  have each := fun a h => step (m := a) ok stack h
  obtain ⟨n, all⟩ := common_depth (m := t.machine) (c := c) (ms := order (moves t.machine c))
    (fun a h => complete ok (child t.machine c a) (each a h).2.1)
  refine ⟨n + 1, ?_⟩
  simp only [covered, Bool.or_eq_true, List.all_eq_true, Bool.and_eq_true]
  exact .inr (fun a h => ⟨(each a h).1, all a h⟩)
termination_by r.measure c
decreasing_by exact (step ok stack h).2.2

end Ranking
end RustyLR.DFS
