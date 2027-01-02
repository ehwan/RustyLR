import RustyLR.Effective

/-! Use LR control before grammar optimization as the reference
    for every generated parser. Rebuild mandatory optional expansions
    from the original grammar. Stop before adding any preference
    markers, even for parsers generated with optimization disabled. -/
namespace RustyLR.Marked
open Normalization

def instanceFor (g : Values.Snapshot) (rows : Contexts) (vs : List LR.Veto) : Instance :=
  let rs := (productions g.ir).map builderRule
  let states := rows.cells.map fun c => Encoding.State.mk
    (c.shifts.map fun (t, d) => ⟨t, d, false, #[0, 0, 0]⟩)
    (c.gotos.map fun (i, d) => ⟨i, d, false, #[0, 0, 0]⟩)
    (c.reductions.map fun (t, ids) => ⟨t, ids, false⟩) #[] none
  let src : Encoding.Source := ⟨g.ir.classes.size, g.starts.size, g.ir.nts.size, states,
    rs.map (fun r => (r.lhs, r.rhs.size))⟩
  ⟨g, src, ⟨rs, states, rows.cells.map (·.items), rows.resolved⟩, vs⟩

structure Plan where
  ref : Instance
  path : List Language.Step

private abbrev IR := GrammarEvidence.Snapshot
private abbrev History := Array (Nat × IR)

private def build (a : Values.Snapshot) (p : LR.Policy) (s : IR) :=
  LR.build p a ((productions s).map builderRule)

/-- The unmarked grammar keeps any unused marker definitions, so rule
    numbers agree with the plain LR trial and no occurrence can introduce
    a new decision. -/
private def finish (a : Values.Snapshot) (p : LR.Policy) (plain : IR)
    (expanded : History) (ctx : Contexts) (vs : List LR.Veto) : Plan :=
  let g := {a with ir := plain}
  let initial := {a with ir := a.ir.lowerEmptySets}
  let path := Language.normalize ⟨initial, #[], none, none, g, p⟩ ⟨#[], expanded, plain⟩
  let steps := if a.ir.hasEmptySets then Language.emptySets a initial :: path.toList else path.toList
  ⟨instanceFor g ctx vs, steps⟩

private def explore (a : Values.Snapshot) (p : LR.Policy) (budget : Option Nat) :
    Nat → IR → History → Except String Plan
  | 0, _, _ => .error "optional expansion did not converge in reference grammar"
  | k + 1, s, xs =>
    let plain := if s.nts.size == a.ir.nts.size then s else filterTakes s a.ir.nts.size false (fun _ _ _ => false)
    match build a p plain with
    | .error e => .error e
    | .ok (ctx, vs) =>
      match optionalCycle plain ctx with
      | none => .ok (finish a p plain xs ctx vs)
      | some i =>
        let n := expansionSize s i
        if budget.any (· < n) then
          .error s!"reference optional expansion needs {n} productions, budget {budget.getD 0}"
        else match expandOptional s i n with
          | .error e => .error e
          | .ok t => explore a p budget k t (xs.push (i, t))

/-- Only earlier expansions can expose another occurrence. This is the
    same nesting bound as for checking the recorded optimization trace. -/
def reconstruct (a : Values.Snapshot) (p : LR.Policy) (budget : Option Nat) : Except String Plan :=
  let n := (a.ir.nts.filter (·.pattern == some "Optional")).size
  explore a p budget (n^2 + 1) a.ir.lowerEmptySets #[]

/-- The reference depends only on the original grammar and declarations.
    The bound used to reject oversized proposals has no part in it. -/
def reference (a : Values.Snapshot) (p : LR.Policy) : Except String Instance :=
  (·.ref) <$> reconstruct a p none

/-- Without empty sets or an optional cycle the reference is the LR
    construction on the original rules, before any optimization. -/
theorem reference_direct {a : Values.Snapshot} {p : LR.Policy} {rows : Contexts} {vs : List LR.Veto}
    (defined : a.ir.hasEmptySets = false)
    (built : LR.build p a ((productions a.ir).map builderRule) = .ok (rows, vs))
    (plain : optionalCycle a.ir rows = none) :
    reference a p = .ok (instanceFor a rows vs) := by
  unfold reference reconstruct
  simp only [GrammarEvidence.Snapshot.lowerEmptySets, defined, Bool.false_eq_true, ↓reduceIte]
  rw [explore]
  simp only [beq_self_eq_true, ↓reduceIte, build, built, plain]
  rfl

private theorem unbounded {a : Values.Snapshot} {p : LR.Policy} {cap : Option Nat} {k : Nat}
    {s : IR} {xs : History} {r : Plan}
    (ok : explore a p cap k s xs = .ok r) : explore a p none k s xs = .ok r := by
  induction k generalizing s xs with
  | zero =>
    contradiction
  | succ k ih =>
    simp only [explore, Option.any_none, Bool.false_eq_true, ↓reduceIte] at ok ⊢
    split at ok
    · contradiction
    split at ok
    · exact ok
    · split at ok
      · contradiction
      split at ok
      · contradiction
      exact ih ok

theorem reference_sound {a : Values.Snapshot} {p : LR.Policy} {cap : Option Nat} {r : Plan}
    (ok : reconstruct a p cap = .ok r) :
    reference a p = .ok r.ref := by
  have same : reconstruct a p none = .ok r := by
    exact unbounded ok
  unfold reference
  rw [same]
  rfl

/-- Every veto belongs to the LR build on the final unmarked grammar.
    The original snapshot supplies the declarations and marker boundary.
    The very same rows supply the reference control program. -/
def Origin (a : Values.Snapshot) (p : LR.Policy) (ref : Instance) : Prop :=
  ∃ rows, LR.build p a ((productions ref.g.ir).map builderRule) = .ok (rows, ref.vetoes) ∧
    ref = instanceFor ref.g rows ref.vetoes

private theorem origin {a : Values.Snapshot} {p : LR.Policy} {cap : Option Nat} {k : Nat}
    {s : IR} {xs : History} {r : Plan}
    (ok : explore a p cap k s xs = .ok r) : Origin a p r.ref := by
  induction k generalizing s xs with
  | zero =>
    contradiction
  | succ k ih =>
    rw [explore] at ok
    dsimp only at ok
    split at ok
    · contradiction
    rename_i ctx vs built
    split at ok
    · cases ok
      exact ⟨ctx, built, rfl⟩
    · split at ok
      · contradiction
      split at ok
      · contradiction
      exact ih ok

theorem reference_origin {a : Values.Snapshot} {p : LR.Policy} {ref : Instance}
    (built : reference a p = .ok ref) : Origin a p ref := by
  cases h : reconstruct a p none with
  | error =>
    unfold reference at built
    rw [h] at built
    contradiction
  | ok r =>
    rw [reference_sound h] at built
    cases built
    exact origin h

end RustyLR.Marked
