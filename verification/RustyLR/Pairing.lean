import RustyLR.Effective
import RustyLR.Quotient

/-! Propose a shared system of equations for the two marked grammars.
    The proposal may inline a unit or a take marker, split variables by
    caller, merge terminal families and rotate a repetition. All of these
    changes require independent inclusion proofs in both directions. -/
namespace RustyLR.Marked
open Language

structure Side where
  view : View
  inlineStep : Method
  names : Array String
  reversed : Array Bool

private def emptyView : View := ⟨#[], []⟩

private def simplify (a b : Instance) (v : View) (initial : Nat) : Side := Id.run do
  let mut names := #[]
  let mut reversed := #[]
  let mut hidden := #[]
  for (_, i) in a.sites do
    let some n := a.g.ir.nts[i]? | return ⟨emptyView, .unchanged, #[], #[]⟩
    let other := b.g.ir.nts.find? (·.name == n.name)
    names := names.push n.name
    reversed := reversed.push (n.pattern == some "PlusRight")
    -- A chain of deleted units can carry several lookahead tests.
    -- Expand only linear definitions with at most one alternative.
    -- A branching definition cannot block unrelated substitutions.
    let ps := rules v.body hidden.size
    hidden := hidden.push ((i >= initial || other.isNone) && linear ps)
  if !(hidden.contains true) then return ⟨v, .unchanged, names, reversed⟩
  let hide := fun i => hidden[i]?.getD false
  let depth := hidden.count true
  let rename := localBindings hide
  let env := image v.body rename depth
  let body := v.body.mapIdx fun i ps => if hide i then [] else substitute env ps
  let how := Method.equations {rename, depth} {rename := .keep, hide, depth}
  return ⟨⟨body, v.starts⟩, how, names, reversed⟩

private abbrev Classes := Array Nat
private abbrev Key := Nat × String × Family

/-- Only for guessing colors. The quotient check later uses the full
    terminal sets, and can reject a missing off-diagonal alternative. -/
private def key (a : Side) (owners classes : Classes) (i : Nat) : Key :=
  let token := fun x : Nat =>
    if x % 4 == 1 then 4 * (owners[x/4]?.getD (x/4)) + 1 else x
  let label := fun x : Atom =>
    match x with
    | .nt k => Atom.nt (classes[k]?.getD 0)
    | .tokens (y :: _) => .tokens [token y]
    | _ => x
  let right := a.reversed[i]?.getD false
  let family := (rules a.view.body i).map fun p => (if right then p.reverse else p).map label
  (classes[i]?.getD 0, a.names[i]?.getD "", family.eraseDups.mergeSort (fun x y => compare x y != .gt))

private def refine (side : Side) (owners classes : Classes)
    (known : Std.HashMap Key Nat) : Classes × Std.HashMap Key Nat := Id.run do
  let mut ids := #[]
  let mut known := known
  for i in [:side.view.body.size] do
    let k := key side owners classes i
    let id := known.getD k known.size
    known := known.insert k id
    ids := ids.push id
  return (ids, known)

private def partition (a b : Side) (owners : Classes) : Classes × Classes × Nat := Id.run do
  let mut left := #[]
  let mut right := #[]
  let mut count := 0
  for _ in [:a.view.body.size + b.view.body.size + 1] do
    let (l, s) := refine a owners left {}
    let (r, t) := refine b owners right s
    if l == left && r == right then break
    left := l
    right := r
    count := t.size
  return (left, right, count)

private def label (m : Classes) (i : Nat) := m[i]?.getD m.size

private def representatives (a : Side) (m : Classes) (size : Nat) :
    Array (Option (Family × Bool)) := Id.run do
  let mut out := Array.replicate size none
  for i in [:m.size] do
    let ps := relabel (label m) (rules a.view.body i)
    out := out.set! m[i]! (some (ps, a.reversed[i]?.getD false))
  return out

structure Pairing where
  a : Side
  b : Side
  left : Classes
  right : Classes
  x : View
  y : View
  how : Method

def pair (l r : Side) (owners : Array Nat) : Pairing :=
  let (ml, mr, n) := partition l r owners
  let pairs := (representatives l ml n).zip (representatives r mr n)
  let ys := pairs.map fun (x, y) => (y.getD (x.getD ([], false))).1
  let xs := pairs.mapIdx fun i pair =>
    match pair with
    | (some (p, true), some (_, false)) => p
    | _ => ys[i]!
  let left := View.mk xs (l.view.starts.map (label ml))
  let right := View.mk ys (r.view.starts.map (label mr))
  ⟨l, r, ml, mr, left, right, if left == right then .unchanged else rotations xs ys⟩

def propose (a b : Instance) (u v : View) (before after : Nat) : Pairing :=
  pair (simplify a b u before) (simplify b a v after) b.g.ir.owners

def Pairing.check (p : Pairing) (u v : View) : Bool :=
  connects u p.a.view p.a.inlineStep && connects v p.b.view p.b.inlineStep &&
  quotient p.a.view p.x (label p.left) && quotient p.b.view p.y (label p.right) &&
  connects p.x p.y p.how

theorem Pairing.sound {p : Pairing} {u v : View} (ok : p.check u v = true) :
    languages u = languages v := by
  simp only [check, Bool.and_eq_true] at ok
  obtain ⟨⟨⟨⟨a, b⟩, x⟩, y⟩, shared⟩ := ok
  rw [connects_sound a, connects_sound b, quotient_sound x, quotient_sound y, connects_sound shared]

end RustyLR.Marked
