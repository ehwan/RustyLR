import RustyLR.OrderedStep
import RustyLR.Enumeration

/-! Keep every occurrence and its full address before table shortcuts.
    One-sided steps are allowed only when that side has no other option.
    Induction uses both complete search depths. The depths and numbers
    of reductions may differ. -/
namespace RustyLR.OrderedGraph
open DFS Enumeration

abbrev Observation := List Nat × List Event

def Side.observe (s : Side) (answer : Enumeration.Answer) : Observation :=
  (answer.slots, s.view answer.trace)

def Side.subtree (s : Side) (n : Nat) (j : Enumeration.Task) :=
  (Enumeration.reference s.machine n j).map s.observe

def Side.results (s : Side) (n : Nat) (c : Config) (rev : List Nat := []) :=
  s.subtree n ⟨c, rev⟩

private def schedule (s : Side) (c : Config) (rev : List Nat) : List Move → List Enumeration.Task
  | [x] => [⟨child s.machine c x, rev⟩]
  | xs => number s.machine ⟨c, rev⟩ 0 xs

private theorem join {test : Move → Move → Bool} {xs ys : List Move} {a b : Side}
    {c d : Config} {n k : Nat} {rev : List Nat}
    (zipped : together test xs ys = true)
    (each : ∀ x ∈ xs, ∀ y ∈ ys, test x y = true → ∀ slots,
      a.results n (child a.machine c x) slots = b.results k (child b.machine d y) slots) :
    (schedule a c rev xs).flatMap (a.subtree n) =
    (schedule b d rev ys).flatMap (b.subtree k) := by
  have many (i : Nat) :
      (number a.machine ⟨c, rev⟩ i xs).flatMap (a.subtree n) =
      (number b.machine ⟨d, rev⟩ i ys).flatMap (b.subtree k) := by
    induction xs generalizing i ys with
    | nil =>
      cases ys
      all_goals simp_all [together, number]
    | cons x xs ih =>
      cases ys with
      | nil =>
        contradiction
      | cons y ys =>
        obtain ⟨head, tail⟩ := Bool.and_eq_true_iff.mp zipped
        rw [number, number, List.flatMap_cons, List.flatMap_cons]
        exact congr (congrArg (fun l : List Observation => (l ++ ·))
          (each x List.mem_cons_self y List.mem_cons_self head (i :: rev)))
          (ih tail (fun p hp q hq =>
            each p (List.mem_cons_of_mem x hp) q (List.mem_cons_of_mem y hq)) (i + 1))
  match xs, ys with
  | [x], [y] =>
    rw [schedule, schedule, List.flatMap_singleton, List.flatMap_singleton]
    exact each x List.mem_cons_self y List.mem_cons_self (Bool.and_eq_true_iff.mp zipped).1 rev
  | [_], [] | [], [_] =>
    contradiction
  | [_], _ :: _ :: _ | _ :: _ :: _, [_] =>
    simp [together] at zipped
  | [], [] | [], _ :: _ :: _ | _ :: _ :: _, [] | _ :: _ :: _, _ :: _ :: _ =>
    exact many 0

theorem Side.branch {s : Side} {n q : Nat} {xs : List Position} {a : Nat} {as : List Nat}
    {h : Trace}
    (ok : covered s.machine (n + 1) ⟨(q, 0) :: xs, a :: as, h⟩ = true)
    {x : Move} (mem : x ∈ s.options q a) :
    let c := Config.mk ((q, 0) :: xs) (a :: as) h
    Enabled s.machine c x ∧ covered s.machine n (child s.machine c x) = true := by
  rw [covered, show accepted _ = false from rfl, Bool.false_or] at ok
  exact Bool.and_eq_true_iff.mp (List.all_eq_true.mp ok x mem)

theorem Side.split (s : Side) (n q : Nat) (xs : List Position) (a : Nat) (as : List Nat)
    (h : Trace) (rev : List Nat) :
    let c := Config.mk ((q, 0) :: xs) (a :: as) h
    s.results (n + 1) c rev =
      (schedule s c rev (s.options q a)).flatMap (s.subtree n) := by
  simp only [results, subtree, Enumeration.reference, accepted, List.isEmpty_cons,
    Bool.and_false, Bool.false_eq_true, ↓reduceIte, List.map_flatMap, children]
  unfold schedule
  rfl

theorem Model.results {m : Model} {g : Graph} {c d : Config} {n k : Nat} (ok : m.check g = true)
    (related : Related m g c d)
    (left : covered m.left.machine n c = true)
    (right : covered m.right.machine k d = true) :
    m.left.results n c = m.right.results k d := by
  suffices full : ∀ budget n k c d, n + k ≤ budget →
      Related m g c d → covered m.left.machine n c = true →
      covered m.right.machine k d = true → ∀ rev, m.left.results n c rev = m.right.results k d rev from
    full (n + k) n k c d (Nat.le_refl (n + k)) related left right []
  clear related left right n k c d
  intro budget
  induction budget with
  | zero =>
    rintro (_ | n) k c d size _ live _
    · contradiction
    · omega
  | succ bound ih =>
    rintro (_ | n) (_ | k) ⟨xs, as, h⟩ ⟨ys, bs, l⟩ size rel live other rev
    · contradiction
    · contradiction
    · contradiction
    obtain ⟨x, y, ps, qs, rfl, rfl⟩ := Joined.nonempty rel.stacks
    have hist : m.left.view h = m.right.view l := by
      exact rel.history
    have ins : Inputs m as bs := by
      exact rel.input
    cases ins with
    | endOfInput =>
      simpa [Side.results, Side.subtree, Enumeration.reference, accepted, Side.observe,
        Enumeration.Task.answer, Side.view, List.filterMap_reverse] using hist
    | @cons a b as bs letter rest =>
      have rule := (Model.row ok rel.stacks.here).2 (a, b) letter
      simp only [cell] at rule

      -- Only a forced silent reduction may advance one side on its own.
      split at rule
      · rename_i i silent
        obtain ⟨single, hidden⟩ := Side.silent_spec silent
        have chosen : Move.reduce i ∈ m.left.options x a := by
          rw [single]
          exact List.mem_cons_self
        obtain ⟨enabled, done⟩ := Side.branch live chosen
        rw [Side.split, single, schedule, List.flatMap_singleton]
        apply ih n (k + 1)
        · omega
        · exact skip_left rel hidden rule enabled
        · exact done
        · exact other
      · rename_i j silent _
        obtain ⟨single, hidden⟩ := Side.silent_spec silent
        have chosen : Move.reduce j ∈ m.right.options y b := by
          rw [single]
          exact List.mem_cons_self
        obtain ⟨enabled, done⟩ := Side.branch other chosen
        rw [Side.split m.right, single, schedule, List.flatMap_singleton]
        apply ih (n + 1) k
        · omega
        · exact skip_right rel hidden rule enabled
        · exact live
        · exact done

      -- Otherwise pair the branches in their original order.
      · rw [Side.split, Side.split]
        apply join rule
        intro x hx y hy pair
        obtain ⟨first, next⟩ := Side.branch (s := m.left) live hx
        obtain ⟨second, last⟩ := Side.branch (s := m.right) other hy
        apply ih n k
        · omega
        · exact paired ok rel pair first second
        · exact next
        · exact last

end RustyLR.OrderedGraph
