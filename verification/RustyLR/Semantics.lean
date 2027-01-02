import Std

/-! Synthesized attributes for a single derivation. A production number
    selects both the RHS and a deterministic interpretation of the action.
    Token and value types can be sums. The LR policy selects derivations
    separately, so this relation alone does not resolve a conflict. -/
namespace RustyLR.Semantics

structure Locations (L : Type) where
  join : L → L → L
  emptyAfter : Option L → L
  assoc : ∀ a b c, join (join a b) c = join a (join b c)

variable {L V E : Type}

/-- `none` records an empty derivation. A shifted token always contributes
    `some span`, even when its source range has zero width. -/
def cover (loc : Locations L) : Option L → Option L → Option L
  | none, y => y
  | some x, none => some x
  | some x, some y => some (loc.join x y)

theorem cover_assoc (loc : Locations L) (a b c : Option L) :
    cover loc (cover loc a b) c = cover loc a (cover loc b c) := by
  cases a
  all_goals cases b
  all_goals cases c
  all_goals simp [cover, loc.assoc]

def extent (loc : Locations L) (spans : List (Option L)) : Option L :=
  spans.foldr (cover loc) none

theorem extent_append (loc : Locations L) (xs ys : List (Option L)) :
    extent loc (xs ++ ys) = cover loc (extent loc xs) (extent loc ys) := by
  induction xs with
  | nil =>
    rfl
  | cons x xs ih =>
    change cover loc x (extent loc (xs ++ ys)) = _
    rw [ih, ← cover_assoc]
    rfl

structure Child (L V : Type) where
  value : V
  location : L

abbrev Action (L V E : Type) := List (Child L V) → L → Except E V

/-- Forget an unused value while retaining the exact rejection. -/
def observe (needed : Bool) : Except E V → Except E (Option V)
  | .error e => .error e
  | .ok v => .ok (if needed then some v else none)

structure Token (L V : Type) extends Child L V where
  terminal : Nat

structure Rule (L V E : Type) where
  lhs : Nat
  rhs : List (Sum Nat Nat)
  action : Action L V E

/-- The token yield determines extent, independently of how repetitions
    are grouped. A child with empty yield still receives an insertion point. -/
def span (loc : Locations L) (prev : Option L) (ts : List (Token L V)) : L :=
  (extent loc (ts.map fun t => some t.location)).getD (loc.emptyAfter prev)

def advance (prev : Option L) (ts : List (Token L V)) : Option L :=
  (ts.getLast?.map (·.location)).orElse fun _ => prev

/-- Evaluate a parent only if all children succeeded. -/
def reduce (f : Action L V E) (pos : L) (xs : Except E (List (Child L V))) : Except E V :=
  xs.bind (f · pos)

def gather (x : Except E V) (pos : L) (xs : Except E (List (Child L V))) :
    Except E (List (Child L V)) := do
  let v ← x
  return ⟨v, pos⟩ :: (← xs)

-- The two judgments retain the ordered tree of child derivations. An error
-- in a subtree propagates through all its parents. A proof here describes
-- a complete candidate, not the time at which a parser abandons a prefix.
mutual
  inductive Derives (loc : Locations L) (g : Nat → Option (Rule L V E)) :
      Sum Nat Nat → Option L → List (Token L V) → Except E V → Prop
    | token (prev : Option L) (t : Token L V) :
        Derives loc g (.inr t.terminal) prev [t] (.ok t.value)
    | node {id : Nat} {r : Rule L V E} {prev : Option L} {ts : List (Token L V)}
        {xs : Except E (List (Child L V))} : g id = some r →
        Children loc g r.rhs prev ts xs →
        Derives loc g (.inl r.lhs) prev ts (reduce r.action (span loc prev ts) xs)
  inductive Children (loc : Locations L) (g : Nat → Option (Rule L V E)) :
      List (Sum Nat Nat) → Option L → List (Token L V) → Except E (List (Child L V)) → Prop
    | nil (prev : Option L) : Children loc g [] prev [] (.ok [])
    | cons {s : Nat ⊕ Nat} {ss : List (Nat ⊕ Nat)} {prev : Option L}
        {ts us : List (Token L V)} {x : Except E V} {xs : Except E (List (Child L V))} :
        Derives loc g s prev ts x →
        Children loc g ss (advance prev ts) us xs →
        Children loc g (s :: ss) prev (ts ++ us) (gather x (span loc prev ts) xs)
end

/-- Production numbers are local to a snapshot. Embedding the rules in a
    larger grammar preserves each derivation, including its error and spans.
    This direction alone says nothing about additional parses. -/
theorem embed {loc : Locations L} {g h : Nat → Option (Rule L V E)}
    (keep : ∀ i r, g i = some r → ∃ j, h j = some r)
    {s : Nat ⊕ Nat} {prev : Option L} {ts : List (Token L V)} {result : Except E V}
    (d : Derives loc g s prev ts result) :
    Derives loc h s prev ts result := by
  refine Derives.rec (motive_1 := fun s p t x _ => Derives loc h s p t x)
    (motive_2 := fun ss p t xs _ => Children loc h ss p t xs) ?_ ?_ ?_ ?_ d
  · exact fun p t => .token p t
  · intro i r _ _ _ found _ children
    obtain ⟨_, eq⟩ := keep i r found
    exact .node eq children
  · exact fun p => .nil p
  · exact fun _ _ x xs => .cons x xs

theorem empty_reduction (loc : Locations L) (prev : Option L) (f : Action L V E) :
    reduce f (span loc prev ([] : List (Token L V))) (.ok []) = f [] (loc.emptyAfter prev) := rfl

theorem child_rejection (f : Action L V E) (p q : L) (err : E)
    (xs : Except E (List (Child L V))) (needed : Bool) :
    observe needed (reduce f p (gather (.error err) q xs)) = .error err := rfl

/-- Within a fixed parser the list itself is observed. Across translations
    an arbitrary tie may be permuted, preserving multiplicity. The caller
    supplies one list per priority class, in preference order. -/
def Equivalent (fixed : Bool) : List (List V) → List (List V) → Prop
  | [], [] => True
  | xs :: more, ys :: rest =>
    (if fixed then xs = ys else xs.Perm ys) ∧ Equivalent fixed more rest
  | _, _ => False

/-- The same parser has the same success stream, even if chunk boundaries
    cause the search to skip different failing paths. -/
theorem fixed_order {xs ys : List (List V)} (h : Equivalent true xs ys) :
    xs.flatten = ys.flatten := by
  induction xs generalizing ys with
  | nil =>
    cases ys
    all_goals simp_all [Equivalent]
  | cons x xs ih =>
    cases ys with
    | nil =>
      simp [Equivalent] at h
    | cons y ys =>
      simp [Equivalent] at h
      simp [h.1, ih h.2]

/-- The grouping into priority classes is supplied separately. Even
    when individual ties are permuted, duplicate successes still count. -/
theorem same_results {fixed : Bool} {xs ys : List (List V)} (h : Equivalent fixed xs ys) :
    xs.flatten.Perm ys.flatten := by
  induction xs generalizing ys with
  | nil =>
    cases ys
    all_goals simp_all [Equivalent]
  | cons x xs ih =>
    cases ys with
    | nil =>
      simp [Equivalent] at h
    | cons y ys =>
      rw [Equivalent] at h
      have head : x.Perm y := by
        cases fixed
        all_goals simp_all
      exact head.append (ih h.2)

end RustyLR.Semantics
