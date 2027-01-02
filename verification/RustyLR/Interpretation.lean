import RustyLR.Language

/-! Propose an interpretation of each source variable as an expression in
    target variables. Check every source equation in that interpretation.
    Target rules may be unfolded to witness the inclusion. Only the proposal
    is bounded. The theorem quantifies over every finite derivation. -/
namespace RustyLR.Language

abbrev Env := Nat → Family

def interp (e : Env) (v : Val) : Val := fun i => Holds v (e i)

def replace (e : Env) : Atom → Family
  | .nt i => e i
  | x => [[x]]

def distribute (e : Env) : Rhs → Family
  | [] => [[]]
  | x :: xs =>
    let rest := distribute e xs
    (replace e x).flatMap fun p => rest.map (p ++ ·)

def substitute (e : Env) (ps : Family) : Family := ps.flatMap (distribute e)

theorem split_seq {v : Val} {p q : Rhs} {w : Word}
    (s : Seq v (p ++ q) w) : ∃ u z, w = u ++ z ∧ Seq v p u ∧ Seq v q z := by
  induction p generalizing w with
  | nil =>
    exact ⟨[], w, rfl, .nil, s⟩
  | cons x xs ih =>
    cases s with
    | cons read tail =>
      obtain ⟨u, z, rfl, left, right⟩ := ih tail
      exact ⟨_, z, (List.append_assoc ..).symm, .cons read left, right⟩

private theorem replace_iff {e : Env} {v : Val} {x : Atom} {w : Word} :
    Reads (interp e v) x w ↔ Holds v (replace e x) w := by
  cases x with
  | nt =>
    rfl
  | _ =>
    simp [replace, single, Reads]

private theorem distribute_iff {e : Env} {v : Val} {p : Rhs} {w : Word} :
    Seq (interp e v) p w ↔ Holds v (distribute e p) w := by
  induction p generalizing w with
  | nil =>
    constructor
    · intro s
      cases s
      exact ⟨[], by simp [distribute], .nil⟩
    · rintro ⟨ys, mem, s⟩
      simp [distribute] at mem
      subst ys
      cases s
      exact .nil
  | cons x xs ih =>
    constructor
    · intro s
      cases s with
      | cons read tail =>
        obtain ⟨p, hp, left⟩ := replace_iff.mp read
        obtain ⟨q, hq, right⟩ := ih.mp tail
        exact ⟨(p ++ q), List.mem_flatMap.mpr ⟨p, hp, List.mem_map.mpr ⟨q, hq, rfl⟩⟩, left.append right⟩
    · rintro ⟨ys, mem, s⟩
      obtain ⟨p, hp, mem⟩ := List.mem_flatMap.mp mem
      obtain ⟨q, hq, rfl⟩ := List.mem_map.mp mem
      obtain ⟨u, z, rfl, left, right⟩ := split_seq s
      exact .cons (replace_iff.mpr ⟨p, hp, left⟩) (ih.mpr ⟨q, hq, right⟩)

theorem substitute_iff {e : Env} {v : Val} {ps : Family} {w : Word} :
    Holds (interp e v) ps w ↔ Holds v (substitute e ps) w := by
  constructor
  · rintro ⟨p, mem, s⟩
    obtain ⟨q, h, t⟩ := distribute_iff.mp s
    exact ⟨q, List.mem_flatMap.mpr ⟨p, mem, h⟩, t⟩
  · rintro ⟨q, mem, t⟩
    obtain ⟨p, hp, hq⟩ := List.mem_flatMap.mp mem
    exact ⟨p, hp, distribute_iff.mpr ⟨q, hq, t⟩⟩

inductive Binding where
  | keep (target : Nat)
  | inline
  | forget
  deriving DecidableEq, Repr

/-- One child may carry additional terminal tests. -/
def linear (ps : Family) : Bool :=
  ps.length ≤ 1 && ps.all fun rhs =>
    rhs.countP (fun x => match x with | .nt _ => true | _ => false) ≤ 1

/-- Deleted unit chains, optional definitions and empty markers have
    only nullary or unary alternatives. An empty interpretation also
    works for mutually unproductive symbols. -/
def image (g : Grammar) (bindVar : Nat → Binding) : Nat → Env
  | 0, i =>
    match bindVar i with
    | .keep j => [[.nt j]]
    | .forget => [[.any]]
    | .inline => []
  | k + 1, i =>
    match bindVar i with
    | .keep j => [[.nt j]]
    | .forget => [[.any]]
    | .inline =>
      let ps := rules g i
      if linear ps || (ps.all (fun p => p.length ≤ 1) && ps.length ≤ 2) then
        substitute (image g bindVar k) ps
      else []

def localBindings (hide : Nat → Bool) (i : Nat) : Binding :=
  if hide i then .inline else .keep i

theorem image_sound {g : Grammar} {hide : Nat → Bool} {k : Nat}
    {v : Val} (c : Closed g v) :
    ∀ i w, interp (image g (localBindings hide) k) v i w → v i w := by
  induction k with
  | zero =>
    intro i w h
    cases hi : hide i
    · simpa [interp, image, localBindings, hi, single, Reads] using h
    · simp [interp, image, localBindings, hi, Holds] at h
  | succ k ih =>
    intro i w h
    cases hi : hide i
    · simpa [interp, image, localBindings, hi, single, Reads] using h
    · simp [interp, image, localBindings, hi] at h
      split at h
      · exact c i w ((substitute_iff.mpr h).mono ih)
      · obtain ⟨_, mem, _⟩ := h
        contradiction

structure Proposal where
  rename : Nat → Binding
  hide : Nat → Bool := fun _ => false
  depth : Nat := 0

/-- Keep the cost of distributing a sequence proportional to the
    evidence. Exceeding the limit rejects a proposal, never a word. -/
def fits (e : Env) (limit : Nat) (ps : Family) : Bool :=
  ps.all fun p => p.foldl (fun n x => n * max 1 (replace e x).length) 1 ≤ limit

private theorem same_product {e f : Env} {p q : Rhs}
    (same : p.map (replace e) = q.map (replace f)) :
    distribute e p = distribute f q := by
  induction p generalizing q with
  | nil =>
    cases q
    · rfl
    · contradiction
  | cons x xs ih =>
    cases q with
    | nil =>
      contradiction
    | cons y ys =>
      simp only [List.map_cons, List.cons.injEq] at same
      simp only [distribute, same.1, ih same.2]

-- A shared optional may have a second, unexpanded consumer with many
-- occurrences. Compare that product factor by factor. Distribute only
-- where the evidence has room for the resulting alternatives.
def compareFamilies (e f : Env) (left right : Family) : Bool :=
  let limit := left.length + right.length + 1
  let usable := right.filter fun q => fits f limit [q]
  let expanded := substitute f usable
  left.all fun p =>
    if fits e limit [p] then subset (distribute e p) expanded
    else right.any fun q => p.map (replace e) == q.map (replace f)

theorem compare_sound {e f : Env} {left right : Family} {v : Val} {w : Word}
    (ok : compareFamilies e f left right = true) (h : Holds (interp e v) left w) :
    Holds (interp f v) right w := by
  obtain ⟨p, hp, s⟩ := h
  have here := List.all_eq_true.mp ok p hp
  have word := distribute_iff.mp s
  split at here
  · obtain ⟨q, hq, t⟩ := substitute_iff.mpr (subset_sound here word)
    exact ⟨q, (List.mem_filter.mp hq).1, t⟩
  · obtain ⟨q, hq, eq⟩ := List.any_eq_true.mp here
    rw [same_product (eq_of_beq eq)] at word
    exact ⟨q, hq, distribute_iff.mpr word⟩

def equation (a b : Grammar) (p : Proposal) (i : Nat) : Bool :=
  let src := image a p.rename p.depth
  let dst := image b (localBindings p.hide) p.depth
  let left := rules a i
  match p.rename i with
  | .forget => true
  | .inline =>
    fits src (max a.size 2) left && subset (substitute src left) (src i)
  | .keep j =>
    compareFamilies src dst left (rules b j)

def check (a b : Grammar) (p : Proposal) : Bool :=
  (List.range a.size).all (equation a b p)

private theorem keep {a : Grammar} {p : Proposal} {i j : Nat}
    (h : p.rename i = .keep j) :
    image a p.rename p.depth i = [[.nt j]] := by
  cases p.depth
  all_goals simp [image, h]

theorem closed_of_check {a b : Grammar} {p : Proposal} {v : Val}
    (ok : check a b p = true) (c : Closed b v) :
    Closed a (interp (image a p.rename p.depth) v) := by
  intro i w word
  by_cases dom : i < a.size
  · have equation_ok := List.all_eq_true.mp ok i (List.mem_range.mpr dom)
    unfold equation at equation_ok
    simp only at equation_ok
    unfold interp
    split at equation_ok
    · rename_i gone
      cases p.depth
      all_goals simp [image, gone, single, Reads]
    · exact subset_sound (Bool.and_eq_true_iff.mp equation_ok).2 (substitute_iff.mp word)
    · rename_i j name
      rw [keep name, single]
      exact c j w ((compare_sound equation_ok word).mono (image_sound c))
  · obtain ⟨_, mem, _⟩ := word
    simp [rules, Array.getElem?_eq_none (Nat.le_of_not_gt dom)] at mem

theorem includes {a b : Grammar} {p : Proposal} {i j : Nat}
    (ok : check a b p = true) (root : p.rename i = .keep j) : Includes a b i j := by
  intro w d v c
  have interpreted := d _ (closed_of_check ok c)
  unfold interp at interpreted
  rw [keep root, single] at interpreted
  exact interpreted

end RustyLR.Language
