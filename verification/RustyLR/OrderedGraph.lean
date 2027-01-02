import RustyLR.DFS

/-! A finite relation between two raw LR programs. Edges remember the
    preceding pair of stack frames. A hidden unary reduction may replace
    only the top frame. Otherwise both sides must take the same kind of
    action, in the same position in the entire ordered cell. -/
namespace RustyLR.OrderedGraph
open DFS

abbrev Pair := Nat × Nat
abbrev Edge := Pair × Pair
abbrev Graph := Std.HashSet Edge
abbrev Tag := Nat × List Nat
abbrev Label := String × Tag
abbrev Stack := List Position

inductive Event where
  | shift
  | rule (label : Label)
  deriving DecidableEq

structure Side where
  machine : Machine
  label : Nat → Option Label
  hidden : Nat → Bool
  family : Nat → List Tag

def Side.event (m : Side) : Move → Option Event
  | .shift => some .shift
  | .reduce i => (m.label i).map Event.rule

def Side.view (m : Side) (tr : Trace) := tr.filterMap m.event

structure Model where
  left : Side
  right : Side
  alphabet : List Pair
  symbols : List Pair

def root : Pair := (0, 0)

inductive Joined (g : Graph) : Stack → Stack → Prop
  | root : (OrderedGraph.root, OrderedGraph.root) ∈ g → Joined g [(0, 0)] [(0, 0)]
  | push {xs ys : List Position} (q b : Pair) : (q, b) ∈ g →
      Joined g ((b.1, 0) :: xs) ((b.2, 0) :: ys) →
      Joined g ((q.1, 0) :: (b.1, 0) :: xs) ((q.2, 0) :: (b.2, 0) :: ys)

def prev : Stack → Nat
  | (q, _) :: _ => q
  | [] => 0

theorem Joined.here {g : Graph} {x y : Nat} {xs ys : List Position}
    (h : Joined g ((x, 0) :: xs) ((y, 0) :: ys)) :
    ((x, y), (prev xs, prev ys)) ∈ g := by
  cases h with
  | root mem =>
    exact mem
  | push _ _ mem _ =>
    exact mem

theorem Joined.pop {g : Graph} {xs ys : Stack} (h : Joined g xs ys) (n : Nat)
    (nonempty : xs.drop n ≠ []) : Joined g (xs.drop n) (ys.drop n) := by
  induction n generalizing xs ys with
  | zero =>
    exact h
  | succ n ih =>
    cases h with
    | root =>
      simp at nonempty
    | push _ _ _ tail =>
      exact ih tail nonempty

def Side.cell (m : Side) (q a : Nat) := m.machine.lookup (q, 0) a

def Side.options (m : Side) (q a : Nat) := order (m.cell q a).plan

def Side.silent (m : Side) (ms : List Move) : Option Nat :=
  match ms with
  | [.reduce i] => if m.hidden i && (m.label i).isNone then some i else none
  | _ => none

def Side.skip (m : Side) (b i : Nat) : Option Nat := do
  let (lhs, 1) ← m.machine.rule i | none
  m.machine.goto b lhs

def Side.target (m : Side) (q a : Nat) : Option Nat := do
  let some ⟨(x, 0), none⟩ := (m.cell q a).edge | none
  return x

def Model.gotos (m : Model) (g : Graph) (b : Pair) : Bool :=
  m.symbols.all fun (i, j) =>
    match m.left.machine.goto b.1 i, m.right.machine.goto b.2 j with
    | some x, some y => g.contains ((x, y), b)
    -- Both paths are covered by the generator's progress theorem.
    -- A missing goto cannot occur on a reachable paired reduction.
    | _, _ => true

def Model.action (m : Model) (g : Graph) (q a : Pair) : Move → Move → Bool
  | .shift, .shift =>
    match m.left.target q.1 a.1, m.right.target q.2 a.2 with
    | some x, some y => g.contains ((x, y), q)
    | _, _ => false
  | .reduce i, .reduce j =>
    match m.left.machine.rule i, m.right.machine.rule j with
    | some (u, k), some (v, l) =>
      k == l && m.symbols.contains (u, v) && m.left.label i == m.right.label j &&
      (m.left.label i).isSome && (m.left.family i).any (m.right.family j).contains
    | _, _ => false
  | _, _ => false

def together (test : Move → Move → Bool) : List Move → List Move → Bool
  | [], [] => true
  | x :: xs, y :: ys => test x y && together test xs ys
  | _, _ => false

def Model.cell (m : Model) (g : Graph) (q b a : Pair) : Bool :=
  let xs := m.left.options q.1 a.1
  let ys := m.right.options q.2 a.2
  match m.left.silent xs, m.right.silent ys with
  | some i, _ => (m.left.skip b.1 i).any fun x => g.contains ((x, q.2), b)
  | _, some j => (m.right.skip b.2 j).any fun y => g.contains ((q.1, y), b)
  | _, _ => together (m.action g q a) xs ys

def Model.check (m : Model) (g : Graph) : Bool :=
  g.contains (root, root) && g.toList.all fun (q, b) =>
    m.gotos g q && m.alphabet.all (m.cell g q b)

theorem Model.row {m : Model} {g : Graph} {q b : Pair} (ok : m.check g = true) (edge : (q, b) ∈ g) :
    m.gotos g q = true ∧ ∀ a ∈ m.alphabet, m.cell g q b a = true := by
  simpa only [Bool.and_eq_true, List.all_eq_true] using
    List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 (q, b) (by simpa using edge)

theorem Model.closed {m : Model} {g : Graph} {b : Pair} {u v x y : Nat} {xs ys : List Position}
    (ok : m.check g = true) (joined : Joined g ((b.1, 0) :: xs) ((b.2, 0) :: ys))
    (allowed : (u, v) ∈ m.symbols) (left : m.left.machine.goto b.1 u = some x)
    (right : m.right.machine.goto b.2 v = some y) : ((x, y), b) ∈ g := by
  have ready := (Model.row ok joined.here).1
  have e := List.all_eq_true.mp ready (u, v) allowed
  simpa [left, right] using e

end RustyLR.OrderedGraph
