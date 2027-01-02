import RustyLR.GrammarPath

/-! Quotient variables with the same equations, including when one side
    splits an LR caller that the other side shares. Every preimage must
    realize the full equation of its class, including all combinations
    of the original terminals. -/
namespace RustyLR.Language

def rename (f : Nat → Nat) : Atom → Atom
  | .nt i => .nt (f i)
  | x => x

def relabel (f : Nat → Nat) (ps : Family) : Family :=
  ps.map fun p => p.map (rename f)

def pulls (v : Val) (f : Nat → Nat) : Val := fun i => v (f i)

theorem relabel_seq {v : Val} {f : Nat → Nat} {p : Rhs} {w : Word} :
    Seq (pulls v f) p w ↔ Seq v (p.map (rename f)) w := by
  induction p generalizing w with
  | nil =>
    constructor
    all_goals intro h
    all_goals cases h
    all_goals exact .nil
  | cons x xs ih =>
    constructor
    · intro seq
      cases seq with
      | cons h tail =>
        rw [List.map_cons]
        refine Seq.cons ?_ (ih.mp tail)
        cases x
        all_goals exact h
    · intro seq
      rw [List.map_cons] at seq
      cases seq with
      | cons h tail =>
        refine Seq.cons ?_ (ih.mpr tail)
        cases x
        all_goals exact h

theorem relabel_iff {v : Val} {f : Nat → Nat} {ps : Family} {w : Word} :
    Holds (pulls v f) ps w ↔ Holds v (relabel f ps) w := by
  constructor
  · rintro ⟨p, mem, s⟩
    exact ⟨_, List.mem_map.mpr ⟨p, mem, rfl⟩, relabel_seq.mp s⟩
  · rintro ⟨p, mem, s⟩
    obtain ⟨q, h, rfl⟩ := List.mem_map.mp mem
    exact ⟨q, h, relabel_seq.mpr s⟩

def quotient (a b : View) (f : Nat → Nat) :=
  a.starts.all (· < a.body.size) && a.starts.map f == b.starts &&
    (List.range a.body.size).all fun i =>
      let left := rules a.body i
      let projected := relabel f left
      let right := rules b.body (f i)
      (left.all fun p => p.all fun x => match x with
        | .nt child => child < a.body.size
        | _ => true) &&
      subset projected right && subset right projected

def Fiber (a : Grammar) (f : Nat → Nat) : Val :=
  fun j w => ∀ i, i < a.size → f i = j → Derives a i w

private theorem downward {a : Grammar} {f : Nat → Nat} {p : Rhs} {w : Word}
    (s : Seq (pulls (Fiber a f) f) p w)
    (bound : p.all (fun x => match x with
        | .nt child => decide (child < a.size)
        | _ => true) = true) : Seq (Derives a) p w := by
  induction s with
  | nil =>
    exact .nil
  | @cons x _ _ _ read _ tail =>
    obtain ⟨here, rest⟩ := Bool.and_eq_true_iff.mp bound
    refine Seq.cons ?_ (tail rest)
    cases x with
    | nt i =>
      exact read i (of_decide_eq_true here) rfl
    | _ =>
      exact read

theorem quotient_sound {a b : View} {f : Nat → Nat} (ok : quotient a b f = true) :
    languages a = languages b := by
  obtain ⟨root, test⟩ := Bool.and_eq_true_iff.mp ok
  obtain ⟨valid, same⟩ := Bool.and_eq_true_iff.mp root
  have each := fun i (hi : i < a.body.size) => List.all_eq_true.mp test i (List.mem_range.mpr hi)
  have left : Closed a.body (pulls (Derives b.body) f) := by
    intro i w h
    by_cases dom : i < a.body.size
    · have yes := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp (each i dom)).1).2
      exact least_closed b.body (f i) w (subset_sound yes (relabel_iff.mp h))
    obtain ⟨_, mem, _⟩ := h
    simp [rules, Array.getElem?_eq_none (Nat.le_of_not_gt dom)] at mem
  have right : Closed b.body (Fiber a.body f) := by
    intro j w h i dom name
    subst j
    obtain ⟨both, yes⟩ := Bool.and_eq_true_iff.mp (each i dom)
    obtain ⟨p, mem, s⟩ := relabel_iff.mpr (subset_sound yes h)
    have bound := List.all_eq_true.mp (Bool.and_eq_true_iff.mp both).1 p mem
    exact least_closed a.body i w ⟨p, mem, downward s bound⟩
  unfold languages
  rw [← eq_of_beq same, List.map_map]
  apply List.map_congr_left
  intro i mem
  funext w
  apply propext
  exact ⟨fun h => h (Derives b.body ∘ f) left, fun h => h (Fiber a.body f) right i (of_decide_eq_true
    (List.all_eq_true.mp valid i mem)) rfl⟩

end RustyLR.Language
