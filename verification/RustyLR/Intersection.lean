import RustyLR.Transitions

/-! Check the product of the grammar and its lookahead tests.
    Both missing and spurious equations must be excluded, even
    if the proposed grammar reuses a name for several contexts. -/
namespace RustyLR.Marked.Index
open Language

variable {m : Index} {a b : Grammar}

/-- Limit the intermediate suffix products. A cutoff fails the check,
    never producing a truncated family. -/
def bounded (m : Index) (limit j : Nat) : Rhs → Option Edges
  | [] => some [(j, [])]
  | x :: xs => do
    let tail ← m.bounded limit j xs
    -- Count the branches before allocating the cross product.
    guard ((tail.foldl (fun n edge => n + (m.edges x edge.1).length) 0) ≤ limit)
    return m.extend x tail

theorem bounded_sound {limit j : Nat} {p : Rhs} {es : Edges} (ok : m.bounded limit j p = some es) :
    es = m.routes j p := by
  induction p generalizing es with
  | nil =>
    exact (Option.some.inj ok).symm
  | cons x xs ih =>
    simp [bounded, guard, Option.bind_eq_some_iff] at ok
    grind [routes]

def gather (m : Index) (j : Nat) : Nat → Family → Option Edges
  | _, [] => some []
  | limit, p :: ps => do
    let head ← m.bounded limit j p
    guard (head.length ≤ limit)
    let tail ← m.gather j (limit - head.length) ps
    return head ++ tail

theorem gather_iff {limit j : Nat} {ps : Family} {es : Edges} {z : Nat × Rhs}
    (ok : m.gather j limit ps = some es) :
    z ∈ es ↔ ∃ p ∈ ps, z ∈ m.routes j p := by
  induction ps generalizing limit es with
  | nil =>
    cases ok
    simp
  | cons p ps ih =>
    simp [gather, guard, Option.bind_eq_some_iff] at ok
    obtain ⟨x, hx, _, ys, hys, rfl⟩ := ok
    rw [List.mem_append, bounded_sound hx, ih hys]
    simp

def checkCell (m : Index) (limit : Nat) (a b : Grammar) (n j : Nat) : Bool :=
  match m.gather j limit (rules a n) with
  | none => false
  | some es =>
    es.all (fun (i, q) => (m.active n j).contains i && (rules b (m.name n j i)).contains q) &&
    (m.active n j).all fun i => (rules b (m.name n j i)).all fun q => es.contains (i, q)

def cells (m : Index) (limit : Nat) (a b : Grammar) : Bool :=
  m.count == a.size &&
    (List.range a.size).all fun n =>
      (rules a n).all (·.all m.proper) && m.tokens.all (m.checkCell limit a b n)

structure Valid (m : Index) (a b : Grammar) : Prop where
  proper : ∀ {n p}, p ∈ rules a n → p.all m.proper = true
  into : ∀ {n p j i q}, p ∈ rules a n → j ∈ m.tokens → (i, q) ∈ m.routes j p →
    i ∈ m.active n j ∧ q ∈ rules b (m.name n j i)
  back : ∀ {n j i q}, i ∈ m.active n j → q ∈ rules b (m.name n j i) →
    ∃ p ∈ rules a n, (i, q) ∈ m.routes j p

theorem valid {limit : Nat} (ok : m.cells limit a b = true) : m.Valid a b := by
  obtain ⟨size, all⟩ := Bool.and_eq_true_iff.mp ok
  have known {n p} (mem : p ∈ rules a n) : n < a.size := by
    apply Nat.lt_of_not_ge
    intro far
    simp [rules, Array.getElem?_eq_none far] at mem
  have atSlot := fun n (h : n < a.size) =>
    Bool.and_eq_true_iff.mp (List.all_eq_true.mp all n (List.mem_range.mpr h))
  refine ⟨fun mem => List.all_eq_true.mp (atSlot _ (known mem)).1 _ mem, ?_, ?_⟩
  · intro n p j i q mem letter route
    have eq := List.all_eq_true.mp (atSlot n (known mem)).2 j letter
    unfold checkCell at eq
    split at eq
    · contradiction
    rename_i es found
    have slot_ok := List.all_eq_true.mp (Bool.and_eq_true_iff.mp eq).1 (i, q)
      ((gather_iff found).mpr ⟨p, mem, route⟩)
    simpa using slot_ok
  · intro n j i q member rule
    have bound := member
    unfold active at bound
    split at bound
    case isFalse =>
      contradiction
    rename_i domain
    rw [eq_of_beq size] at domain
    simp only [Bool.and_eq_true, decide_eq_true_eq, List.contains_iff_mem] at domain
    have eq := List.all_eq_true.mp (atSlot n domain.1).2 j domain.2
    unfold checkCell at eq
    split at eq
    · contradiction
    rename_i es found
    exact (gather_iff found).mp (List.contains_iff_mem.mp (List.all_eq_true.mp
      (List.all_eq_true.mp (Bool.and_eq_true_iff.mp eq).2 i member) q rule))

theorem into_closed (ok : m.Valid a b) : Closed a (m.Forward b) := by
  rintro n u ⟨p, mem, seq⟩ j term pass
  obtain ⟨letter, q, route, word⟩ := forward (ok.proper mem) seq term pass
  obtain ⟨hit, chosen⟩ := ok.into mem term route
  exact ⟨letter, hit, derives_iff.mpr ⟨q, chosen, word⟩⟩

theorem back_closed (ok : m.Valid a b) : Closed b (m.Backward a) := by
  rintro _ w ⟨q, mem, seq⟩ n j i active rfl
  obtain ⟨p, rule, route⟩ := ok.back active mem
  obtain ⟨u, word, next, spell, pass⟩ := backward route seq
  exact ⟨u, derives_iff.mpr ⟨p, rule, word⟩, next, spell, pass⟩

def entry (m : Index) (n : Nat) : Family :=
  (m.active n 3).map fun i => [.nt (m.name n 3 i)]

def check (m : Index) (limit : Nat) (u v : View) : Bool :=
  m.tokens.contains 3 && m.cells limit u.body v.body &&
  u.starts.map m.entry == v.starts.map (rules v.body)

def Accepted (v : View) (i : Nat) (w : Word) : Prop :=
  ∃ L, (languages v)[i]? = some L ∧ L w

theorem sound {u v : View} {limit : Nat} (ok : m.check limit u v = true) (i : Nat) (w : Word) :
    Member u i w ↔ Accepted v i w := by
  simp only [check, Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem] at ok
  obtain ⟨⟨eof, cells⟩, starts⟩ := ok
  have proved := valid cells
  have slot := congrArg (fun xs => xs[i]?) starts
  simp only [Member, Accepted, languages, List.getElem?_map] at slot ⊢
  cases l : u.starts[i]?
  all_goals cases r : v.starts[i]?
  all_goals simp [l, r] at slot ⊢
  rename_i n s
  constructor
  · rintro ⟨u, word, rfl, allows⟩
    obtain ⟨_, active, child⟩ := word (m.Forward v.body) (into_closed proved) 3 eof allows
    rw [derives_iff, ← slot]
    refine ⟨[.nt (m.name n 3 (ahead u 3))], List.mem_map.mpr ⟨(ahead u 3), active, rfl⟩, ?_⟩
    simpa using Seq.cons (v := Derives v.body) (x := .nt (m.name n 3 (ahead u 3)))
      (u := erase u) child .nil
  · rw [derives_iff, ← slot]
    rintro ⟨p, member, seq⟩
    obtain ⟨k, active, rfl⟩ := List.mem_map.mp member
    have child := (single (v := Derives v.body) (x := .nt (m.name n 3 k)) (w := w)).mp
      ⟨[Atom.nt (m.name n 3 k)], List.mem_singleton.mpr rfl, seq⟩
    obtain ⟨u, word, _, spell, pass⟩ := child (m.Backward u.body) (back_closed proved) n 3 k active rfl
    exact ⟨u, word, spell, pass⟩

end RustyLR.Marked.Index
