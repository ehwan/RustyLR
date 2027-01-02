import RustyLR.Semantics
import RustyLR.Grammar
import RustyLR.ActionReads

/-! Track which inputs each action needs by walking its helpers backwards.
    Prove that evaluating the retained steps preserves demanded values,
    then check the symbol and production data of the two snapshots. -/
namespace RustyLR.Values
open Lean

open GrammarEvidence

structure Snapshot where
  tokenType : String
  tokenBoxed : Bool
  starts : Array Nat
  ir : GrammarEvidence.Snapshot
  localMerge : Array Bool
  terminals : Array Bool
  deriving FromJson, ToJson, BEq

def reads (h : Helper) : Bool := h.input.isSome

/-- A source step can be dropped only if its value is dead and its
    execution is optional. Kept steps demand exactly their original input.
    Lists run from consumer back to producer. -/
inductive Preserves (hs : Array Helper) : List Nat → List Nat → Bool → Bool → Prop
  | done (needed : Bool) : Preserves hs [] [] needed needed
  | keep {i : Nat} {xs ys : List Nat} {need src : Bool} {h : Helper} : hs[i]? = some h →
      Preserves hs xs ys (reads h) src → Preserves hs (i :: xs) (i :: ys) need src
  | drop {i : Nat} {xs ys : List Nat} {src : Bool} {h : Helper} :
      hs[i]? = some h → h.required = false →
      Preserves hs xs ys false src → Preserves hs (i :: xs) ys false src

def demandSteps (hs : Array Helper) : List Nat → List Nat → Bool → Option Bool
  | [], [], need => some need
  | [], _ :: _, _ => none
  | i :: xs, ys, need =>
    match hs[i]? with
    | none => none
    | some h =>
      if ys.head? = some i then demandSteps hs xs ys.tail (reads h)
      else if need || h.required then none
      else demandSteps hs xs ys false

theorem demandSteps_sound {hs : Array Helper} {xs ys : List Nat} {need src : Bool}
    (ok : demandSteps hs xs ys need = some src) : Preserves hs xs ys need src := by
  induction xs generalizing need ys with
  | nil =>
    cases ys
    all_goals simp [demandSteps] at ok
    subst src
    exact .done need
  | cons i xs ih =>
    rw [demandSteps] at ok
    cases found : hs[i]? with
    | none =>
      simp [found] at ok
    | some h =>
      simp only [found] at ok
      split at ok
      next eq =>
        cases ys with
        | nil =>
          simp at eq
        | cons j ys =>
          simp at eq
          subst j
          exact .keep found (ih ok)
      next =>
        split at ok
        next => contradiction
        next dead =>
          simp at dead
          rw [dead.1]
          exact .drop found dead.2 (ih ok)

def liveAction (p q : Production) (needed : Bool) : Bool :=
  p.required || needed || q.action != "None"

def acceptsAction (p q : Production) (needed : Bool) : Bool :=
  !(liveAction p q needed) || (p.action == q.action && p.inputs == q.inputs &&
    p.required == q.required && p.reads == q.reads)

open Semantics

/-- The demand walk visits the last helper first. Evaluation runs the
    suffix first and propagates a child rejection without calling its parent. -/
def evalSteps {V E : Type} (run : Nat → V → Except E V) :
    List Nat → Except E V → Except E V
  | [], x => x
  | i :: is, x => (evalSteps run is x).bind (run i)

/-- Under sound input and effect summaries, deleting any number of dead
    helpers preserves the first rejection and every demanded result.
    Fix the location at this occurrence in the interpreter `run`. -/
theorem helpers_sound {V E : Type} (run : Nat → V → Except E V)
    {hs : Array Helper} {xs ys : List Nat} {need src : Bool}
    (ok : demandSteps hs xs ys need = some src)
    (uses : ∀ i h, hs[i]? = some h → reads h = false → ∀ a b, run i a = run i b)
    (total : ∀ i h, hs[i]? = some h → h.required = false → ∀ a, ∃ b, run i a = .ok b)
    {x y : Except E V} (same : observe src x = observe src y) :
    observe need (evalSteps run xs x) = observe need (evalSteps run ys y) := by
  have proof := demandSteps_sound ok
  clear ok
  induction proof with
  | done =>
    exact same
  | @keep i as bs need src h found _ ih =>
    have agree := ih same
    simp only [evalSteps]
    cases a : evalSteps run as x
    all_goals cases b : evalSteps run bs y
    all_goals simp [a, b, observe] at agree
    · rw [agree]
    · rename_i v w
      change observe need (run i v) = observe need (run i w)
      cases r : reads h with
      | false =>
        rw [uses i h found r v w]
      | true =>
        simp [r] at agree
        rw [agree]
  | @drop i as bs src h found dead _ ih =>
    refine Eq.trans ?_ (ih same)
    simp only [evalSteps]
    cases a : evalSteps run as x with
    | error =>
      rfl
    | ok v =>
      obtain ⟨w, eq⟩ := total i h found dead v
      change observe false (run i v) = .ok none
      rw [eq]
      rfl


/-- A local theorem at one reduction, including the zero-child case. A
    sound skippability summary entails success on every input. This is a
    premise on the Rust front end, not a purity proof about user code. -/
theorem action_sound {I E V : Type} (run : String → I → Except E V)
    {p q : Production} {needed : Bool} (ok : acceptsAction p q needed = true)
    (skippable : p.required = false → ∀ i, ∃ v, run p.action i = .ok v)
    (empty : ∀ i, ∃ v, run "None" i = .ok v) (i : I) :
    observe needed (run p.action i) = observe needed (run q.action i) := by
  unfold acceptsAction at ok
  cases h : liveAction p q needed with
  | true =>
    simp [h] at ok
    rw [ok.1.1.1]
  | false =>
    simp [liveAction] at h
    obtain ⟨v, hv⟩ := skippable h.1.1 i
    obtain ⟨w, hw⟩ := empty i
    rw [hv, h.2, hw, h.1.2]
    rfl

/-- The retained action may see different representations of dead child
    values. All positions and all demanded child values must still agree. -/
def agrees {L V : Type} (inputs : Array Nat) (xs ys : List (Child L V)) : Prop :=
  xs.map Child.location = ys.map Child.location ∧
    ∀ i ∈ inputs, xs[i]? = ys[i]?

theorem reduction_sound {L E V : Type} (run : String → Action L V E)
    {p q : Production} {needed : Bool} (ok : acceptsAction p q needed = true)
    (skip : p.required = false → ∀ xs pos, ∃ v, run p.action xs pos = .ok v)
    (empty : ∀ xs pos, ∃ v, run "None" xs pos = .ok v)
    (reads : ∀ xs ys pos, agrees p.inputs xs ys → run p.action xs pos = run p.action ys pos)
    (pos : L) (xs ys : List (Child L V))
    (same : liveAction p q needed = true → agrees p.inputs xs ys) :
    observe needed (reduce (run p.action) pos (.ok xs)) =
      observe needed (reduce (run q.action) pos (.ok ys)) := by
  change observe needed (run p.action xs pos) = observe needed (run q.action ys pos)
  cases live : liveAction p q needed with
  | true =>
    rw [reads xs ys pos (same live)]
    exact action_sound (fun name zs => run name zs pos) ok
      (fun h zs => skip h zs pos) (fun zs => empty zs pos) ys
  | false =>
    simp [liveAction] at live
    obtain ⟨_, ha⟩ := skip live.1.1 xs pos
    obtain ⟨_, hb⟩ := empty ys pos
    rw [ha, live.2, hb, live.1.2]
    rfl

/-- Local implications suffice even for cycles. Every retained producer
    keeps all the inputs needed by its own computation. -/
def check (a b : Snapshot) : Except String Unit := do
  let u := a.ir
  let v := b.ir
  unless a.tokenType == b.tokenType && a.tokenBoxed == b.tokenBoxed &&
      u.nts.size == v.nts.size && a.starts == b.starts && u.helpers == v.helpers &&
      u.classes == v.classes && u.owners == v.owners && u.other == v.other &&
      a.localMerge.size == u.nts.size && b.localMerge.size == u.nts.size &&
      a.terminals.size == u.classes.size && b.terminals.size == u.classes.size do
    throw "changed symbol domain"
  let demand := fun (i : Nat) => i < u.nts.size && u.nts[i]!.ty == v.nts[i]!.ty &&
    !b.localMerge[i]!
  unless a.starts.all demand do throw "lost start result"
  for n in [:u.nts.size] do
    let x := u.nts[n]!
    let y := v.nts[n]!
    unless x.name == y.name && x.pattern == y.pattern && x.merge == y.merge && x.root == y.root &&
        x.rules.size == y.rules.size && (!b.localMerge[n]! || y.merge.isSome) &&
        ((y.ty.isNone && y.merge.isNone) || (x.ty == y.ty && x.boxed == y.boxed)) do
      throw s!"changed productions, result or merge of {n}"
    for r in [:x.rules.size] do
      let p := x.rules[r]!
      let q := y.rules[r]!
      let needed := y.merge.isSome || y.ty.isSome || a.starts.contains n
      let live := liveAction p q needed
      -- A matching pair of incomplete summaries can otherwise justify
      -- dropping a child used by both actions. A live action keeps the
      -- same body, names and inputs by acceptsAction below.
      unless ActionReads.check p && (live || ActionReads.check q) do
        throw s!"inconsistent action inputs or execution requirement at {n}.{r}"
      unless p.rhs.size == q.rhs.size && p.prec == q.prec && p.dprec == q.dprec &&
          p.order == q.order do throw "changed production"
      unless acceptsAction p q needed do throw s!"changed action {n}.{r}"
      if live && p.action.startsWith "custom:" then
        unless (x.ty.orElse fun _ => p.discarded) == (y.ty.orElse fun _ => q.discarded) do
          throw s!"changed action result type {n}.{r}"
      for k in [:p.rhs.size] do
        let old := p.rhs[k]!
        let new := q.rhs[k]!
        unless old.sym == new.sym && old.binding == new.binding do
          throw s!"changed binding {n}.{r}.{k}"
        let some used := demandSteps u.helpers old.steps.toList.reverse new.steps.toList.reverse
            (live && p.inputs.contains k) | throw s!"changed required helpers at {n}.{r}.{k}"
        if used then
          let i := old.sym / 4
          if old.sym % 4 == 0 && !demand i then throw s!"lost result {i} used by {n}.{r}"
          if old.sym % 4 == 1 && b.terminals[i]? != some true then
            throw s!"lost terminal {i} used by {n}.{r}"

end RustyLR.Values
