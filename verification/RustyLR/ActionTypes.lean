import RustyLR.ActionSpec

/-! Sorts for a consumer's pure expressions. Test both branches even if
    an earlier operand could reject on some inputs. -/
namespace RustyLR.ActionContract
open Lean ActionSpec

inductive Kind where
  | unit
  | integer
  | node
  | any
  deriving FromJson, ToJson, DecidableEq, Repr

def kindOf : Value → Kind
  | .unit => .unit
  | .integer _ => .integer
  | .node .. => .node

def Has (k : Kind) (v : Value) := k = .any ∨ k = kindOf v
def accepts (k t : Kind) : Bool := k == .any || k == t

theorem weaken {k t : Kind} {v : Value} (ok : accepts k t = true) (h : Has t v) : Has k v := by
  simp only [accepts, Bool.or_eq_true, beq_iff_eq] at ok
  rcases ok with rfl | rfl
  · exact .inl rfl
  · exact h

def fits (kids : List Kind) (reject : Bool) (want : Kind) : Expr → Bool
  | .lit _ | .start | .stop | .eof => accepts want .integer
  | .unit => accepts want .unit
  | .child i => kids[i]?.any (accepts want)
  | .childStart i | .childStop i => i < kids.length && accepts want .integer
  | .node _ l r => accepts want .node && fits kids reject .any l && fits kids reject .any r
  | .add l r | .sub l r | .mul l r =>
    accepts want .integer && fits kids reject .integer l && fits kids reject .integer r
  | .ifEq l r y n => fits kids reject .any l && fits kids reject .any r &&
    fits kids reject want y && fits kids reject want n
  | .reject => reject

/-- Shape and types of all the children, in source order. -/
structure Typed (ks : List Kind) (vs : List Frame) : Prop where
  size : vs.length = ks.length
  child : ∀ (i : Nat) (k : Kind), ks[i]? = some k → ∃ v : Frame, vs[i]? = some v ∧ Has k v.value

theorem Typed.cons {ks : List Kind} {vs : List Frame} {k : Kind} {v : Frame} (h : Typed ks vs)
    (head : Has k v.value) :
    Typed (k :: ks) (v :: vs) := by
  refine ⟨by simp [h.size], ?_⟩
  intro i t hit
  cases i with
  | zero =>
    simp only [List.getElem?_cons_zero, Option.some.injEq] at hit
    exact ⟨v, rfl, hit ▸ head⟩
  | succ i =>
    exact h.child i t hit

def Safe {α : Type} (reject : Bool) (post : α → Prop) : Eval α → Prop
  | .ok v => post v
  | .error .rejected => reject = true
  | .error (.invalid _) => False

theorem Safe.bind {α β : Type} {reject : Bool} {P : α → Prop} {Q : β → Prop}
    {v : Eval α} {f : α → Eval β} (h : Safe reject P v)
    (cont : ∀ x, P x → Safe reject Q (f x)) : Safe reject Q (v >>= f) := by
  cases v with
  | ok x =>
    exact cont x h
  | error e =>
    cases e
    all_goals exact h

theorem Safe.arithmetic {reject : Bool} {want : Kind} {l r : Eval Value} (op : Int → Int → Int)
    (output : accepts want .integer = true)
    (hl : Safe reject (Has .integer) l) (hr : Safe reject (Has .integer) r) :
    Safe reject (Has want) (do return Value.integer (op (← number (← l)) (← number (← r)))) := by
  apply hl.bind
  intro a ha
  cases a
  all_goals simp [Has, kindOf] at ha
  apply Safe.bind (P := fun _ => True) (by exact True.intro)
  intro x _
  apply hr.bind
  intro b hb
  cases b
  all_goals simp [Has, kindOf] at hb
  exact weaken output (.inr rfl)

theorem eval_sound {kids : List Kind} {reject : Bool} {want : Kind} {e : Expr} {a : Args}
    (checked : fits kids reject want e = true) (typed : Typed kids a.children.toList) :
    Safe reject (Has want) (eval a e) := by
  induction e generalizing want
  all_goals simp only [fits, Bool.and_eq_true, decide_eq_true_eq] at checked
  case lit | unit | start | stop | eof =>
    exact weaken checked (.inr rfl)
  case child i =>
    cases key : kids[i]? with
    | none =>
      simp [key] at checked
    | some t =>
      obtain ⟨v, hit, h⟩ := typed.child i t key
      simp only [Array.getElem?_toList] at hit
      simpa [eval, Args.get, hit, bind, Except.bind, pure, Except.pure, Safe] using
        weaken (k := want) (by simpa [key] using checked) h
  case childStart i | childStop i =>
    obtain ⟨v, hit, _⟩ := typed.child i kids[i] (List.getElem?_eq_getElem checked.1)
    simp only [Array.getElem?_toList] at hit
    simp only [eval, Args.get, hit, bind, Except.bind, pure, Except.pure, Safe]
    exact weaken checked.2 (.inr rfl)
  case node tag l r il ir =>
    rw [eval]
    apply (il checked.1.2).bind
    intro x _
    apply (ir checked.2).bind
    intro y _
    exact weaken checked.1.1 (.inr rfl)
  case add l r il ir =>
    exact Safe.arithmetic (· + ·) checked.1.1 (il checked.1.2) (ir checked.2)
  case sub l r il ir =>
    exact Safe.arithmetic (· - ·) checked.1.1 (il checked.1.2) (ir checked.2)
  case mul l r il ir =>
    exact Safe.arithmetic (· * ·) checked.1.1 (il checked.1.2) (ir checked.2)
  case ifEq l r y n il ir iy ino =>
    rw [eval]
    apply (il checked.1.1.1).bind
    intro x _
    apply (ir checked.1.1.2).bind
    intro z _
    split
    · exact iy checked.1.2
    · exact ino checked.2
  case reject =>
    exact checked

end RustyLR.ActionContract
