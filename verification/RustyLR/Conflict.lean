import RustyLR.Completeness

/-! Test fragments for ambiguities on the resolved builder rows. The
    reported sites and the accepting traces are collected independently. -/
namespace RustyLR.Conflict
open DFS Completeness

structure Site where
  state : Nat
  term : Encoding.Symbol
  a : Option Nat
  b : Option Nat
  deriving Lean.FromJson, Lean.ToJson, DecidableEq

structure Witness where
  start : Nat
  tokens : List Nat
  history : List (Option Nat)
  left : List (Option Nat)
  right : List (Option Nat)
  deriving Lean.FromJson, Lean.ToJson

def source (b : LR.Builder) : Encoding.Source :=
  let g := b.trace.target
  ⟨g.ir.classes.size,g.starts.size,g.ir.nts.size,b.raw.states,
    b.raw.rules.map fun r => (r.lhs,r.rhs.size)⟩

-- DFS.child alone does not check that a reduction is offered on this token.
def follow (t : Machine) : Config → Trace → Option Config
  | c, [] => some c
  | c, m::ms => if m ∈ order (moves t c) then follow t (child t c m) ms else none

def AtSite (s : Encoding.Source) (p : Site) (c : Config) (x y : Trace) : Prop :=
  c.stack.head? = some (p.state,0) ∧ c.input.head?.map (symbol s) = some p.term ∧
  moveOf p.a ≠ moveOf p.b ∧ x.head? = some (moveOf p.a) ∧ y.head? = some (moveOf p.b)

instance (s p c x y) : Decidable (AtSite s p c x y) := by unfold AtSite; infer_instance

-- One framed word supplies the virtual start and the only EOF. A reduction
-- in the shared history leaves the lookahead in place for both branches.
def replay (s : Encoding.Source) (t : Machine) (p : Site) (w : Witness) : Bool :=
  match (initial s w.start w.tokens).bind (follow t · (w.history.map moveOf)) with
  | none => false
  | some c =>
    let x := w.left.map moveOf
    let y := w.right.map moveOf
    decide (AtSite s p c x y) && (follow t c x).any accepted && (follow t c y).any accepted

def check (b : LR.Builder) (sites : List Site) (runs : List Witness) : Bool :=
  let s := source b
  let t := control s s.states
  !sites.isEmpty && decide sites.Nodup && sites.length == runs.length &&
    (sites.zip runs).all fun (p,w) => replay s t p w

variable {t : Machine} {c d : Config} {xs ys : Trace}

private theorem prepend (h : follow t c xs = some d) (run : Exec t d ys) :
    Exec t c (xs ++ ys) := by
  induction xs generalizing c with
  | nil => simp [follow] at h; subst c; exact run
  | cons m ms ih =>
    simp only [follow] at h
    split at h
    · exact .step (by assumption) (ih h)
    · contradiction

private theorem finish (ok : (follow t c xs).any accepted = true) : Exec t c xs := by
  cases h : follow t c xs with
  | none => simp [h] at ok
  | some d =>
    have done : accepted d = true := by simpa [h] using ok
    simpa using prepend h (.done done)

/-- The two complete traces on the original machine are distinct and
    diverge at the specified actions on exactly the same configuration. -/
def Valid (s : Encoding.Source) (p : Site) (w : Witness) : Prop :=
  let t := control s s.states
  let h := w.history.map moveOf
  let x := w.left.map moveOf
  let y := w.right.map moveOf
  ∃ root fork, initial s w.start w.tokens = some root ∧ follow t root h = some fork ∧
    AtSite s p fork x y ∧ Exec t fork x ∧ Exec t fork y ∧
    h ++ x ≠ h ++ y ∧ Exec t root (h ++ x) ∧ Exec t root (h ++ y)

theorem replay_sound {s p w} (ok : replay s (control s s.states) p w = true) : Valid s p w := by
  unfold replay at ok
  cases st : initial s w.start w.tokens with
  | none => simp [st] at ok
  | some root =>
    cases h : follow (control s s.states) root (w.history.map moveOf) with
    | none => simp [st,h] at ok
    | some fork =>
      simp only [st,Option.bind_some,h,Bool.and_eq_true,decide_eq_true_eq] at ok
      obtain ⟨⟨site,x⟩,y⟩ := ok
      have left := finish x
      have right := finish y
      refine ⟨_,_,st,h,site,left,right,?_,prepend h left,prepend h right⟩
      obtain ⟨_,_,diff,a,b⟩ := site
      intro eq
      have heads := congrArg List.head? (List.append_cancel_left eq)
      exact diff (Option.some.inj (a.symm.trans (heads.trans b)))

theorem check_sound {b sites runs} (lr : LR.checkBuilder b = .ok ())
    (ok : check b sites runs = true) :
    b.Valid ∧ sites ≠ [] ∧ sites.Nodup ∧ sites.length = runs.length ∧
      ∀ pair ∈ sites.zip runs, Valid (source b) pair.1 pair.2 := by
  simp only [check,Bool.and_eq_true,Bool.not_eq_true',decide_eq_true_eq,beq_iff_eq,List.all_eq_true] at ok
  have ne : sites ≠ [] := by rintro rfl; simp at ok
  exact ⟨LR.checkBuilder_sound lr,ne,ok.1.1.2,ok.1.2,fun ⟨_,_⟩ mem => replay_sound (ok.2 _ mem)⟩

end RustyLR.Conflict
