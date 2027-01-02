import RustyLR.Recognition

/-! Validate a particular tree directly against the unoptimized grammar.
    Only terminals and nonterminal indices occupy the verifier stack. -/
namespace RustyLR.PostorderCheck
open Language DFS

inductive Symbol where
  | token (id : Nat)
  | nt (index : Nat)
  deriving DecidableEq

/-- The top of the stack is the rightmost completed subtree. -/
inductive Forest (g : Grammar) : List Symbol → Word → Trace → Prop
  | empty : Forest g [] [] []
  | token {ss : List Symbol} {w : Word} {tr : Trace} (a : Nat) : Forest g ss w tr →
      Forest g (.token a :: ss) (w ++ [a]) (tr ++ [.shift])
  | node {ss : List Symbol} {w : Word} {tr : Trace} {i : Nat} {u : Word} {log : Trace} :
      Forest g ss w tr → Postorder g [.nt i] u log →
      Forest g (.nt i :: ss) (w ++ u) (tr ++ log)

def pop : Rhs → List Symbol → Option (List Symbol)
  | [], ss => some ss
  | .nt i :: xs, .nt j :: ss => if i = j then pop xs ss else none
  | .tokens ids :: xs, .token a :: ss => if a ∈ ids then pop xs ss else none
  | _, _ => none

theorem pop_sound {g : Grammar} {xs : Rhs} {ss : List Symbol} {w : Word} {tr : Trace}
    {tail : List Symbol} (h : Forest g ss w tr) (ok : pop xs ss = some tail) :
    ∃ w₀ tr₀ u log, Forest g tail w₀ tr₀ ∧ Postorder g xs.reverse u log ∧
      w = w₀ ++ u ∧ tr = tr₀ ++ log := by
  induction xs generalizing ss w tr with
  | nil =>
    simp [pop] at ok
    subst tail
    exact ⟨w, tr, [], [], h, .nil, by simp⟩
  | cons x xs ih =>
    cases h with
    | empty =>
      cases x
      all_goals contradiction
    | token a rest =>
      cases x with
      | tokens ids =>
        simp only [pop] at ok
        split at ok
        case isFalse =>
          contradiction
        rename_i allowed
        obtain ⟨w₀, tr₀, u, log, base, children, rfl, rfl⟩ := ih rest ok
        rw [List.reverse_cons]
        exact ⟨w₀, tr₀, _, _, base, children.append (.token allowed .nil), by simp⟩
      | _ =>
        contradiction
    | node rest last =>
      cases x with
      | nt i =>
        simp only [pop] at ok
        split at ok
        case isFalse =>
          contradiction
        subst i
        obtain ⟨w₀, tr₀, u, log, base, children, rfl, rfl⟩ := ih rest ok
        rw [List.reverse_cons]
        exact ⟨w₀, tr₀, _, _, base, children.append last, by simp⟩
      | _ =>
        contradiction

def run (rs : Array (Nat × Rhs)) (start : Nat) : Trace → Word → List Symbol → Bool
  | [], w, ss => w.isEmpty && decide (ss = [.nt start])
  | .shift :: tr, a :: w, ss => run rs start tr w (.token a :: ss)
  | .shift :: _, [], _ => false
  | .reduce k :: tr, w, ss =>
    match rs[k]? with
    | none => false
    | some (i, p) =>
      match pop p.reverse ss with
      | none => false
      | some tail => run rs start tr w (.nt i :: tail)

theorem run_sound {g : Grammar} {start : Nat} {todo : Trace} {input : Word} {ss : List Symbol}
    {w : Word} {tr : Trace} (h : Forest g ss w tr)
    (ok : run (catalog g) start todo input ss = true) :
    Postorder g [.nt start] (w ++ input) (tr ++ todo) := by
  induction todo generalizing input ss w tr with
  | nil =>
    simp [run] at ok
    obtain ⟨rfl, rfl⟩ := ok
    cases h with
    | node rest last =>
      cases rest
      simpa using last
  | cons m todo ih =>
    cases m with
    | shift =>
      cases input with
      | nil =>
        contradiction
      | cons a input =>
        simpa using ih (.token a h) ok
    | reduce k =>
      rw [run] at ok
      split at ok
      · contradiction
      rename_i i p rule
      split at ok
      · contradiction
      obtain ⟨_, _, u, log, base, children, rfl, rfl⟩ := pop_sound h (by assumption)
      rw [List.reverse_reverse] at children
      have node := Postorder.node rule children .nil
      simpa using ih (.node base node) ok

def check (g : Values.Snapshot) (i : Nat) (xs : List Nat) (body : Trace) : Bool :=
  match g.starts[i]? with
  | none => false
  | some start => run (catalog (grammar g.ir)) start body (Handles.spelled xs) []

theorem sound {g : Values.Snapshot} {i : Nat} {xs : List Nat} {body : Trace}
    (ok : check g i xs body = true) :
    Recognition.TreeAt g i xs (.shift :: (body ++ [.shift])) := by
  unfold check at ok
  split at ok
  · contradiction
  rename_i start entry
  exact ⟨start, body, entry, run_sound .empty ok, rfl⟩

end RustyLR.PostorderCheck
