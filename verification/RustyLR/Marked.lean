import RustyLR.Recognition

/-! A grammar for policy-qualified derivations. A variable represents a
    nonterminal at an LR caller. A missing shift drops an alternative.
    Each excluded reduction lookahead contributes one zero-width test,
    represented by a multiple of four. The other symbols keep their
    original identities, even when the two automata use different classes. -/
namespace RustyLR.Marked
open Language DFS Completeness

def erase (u : Word) := u.filter (fun x => x % 4 != 0)

def allows : Word → Word → Prop
  | [], _ => True
  | x :: xs, tail => (x % 4 = 0 → x/4 ≠ (erase xs ++ tail).headD 3) ∧ allows xs tail

@[simp] theorem erase_append (u v : Word) : erase (u ++ v) = erase u ++ erase v := by
  simp [erase]

@[simp] theorem allows_append (u v tail : Word) :
    allows (u ++ v) tail ↔ allows u (erase v ++ tail) ∧ allows v tail := by
  induction u with
  | nil =>
    simp [allows]
  | cons x xs ih =>
    simp [allows, ih, List.append_assoc, and_assoc]

def marks (xs : List Nat) : Word := xs.map (4 * ·)
def literals (xs : Word) : Rhs := xs.map (fun x => .tokens [x])

theorem literal_seq {v : Val} {xs w : Word} : Seq v (literals xs) w ↔ w = xs := by
  induction xs generalizing w with
  | nil =>
    constructor
    · intro h
      cases h
      rfl
    · rintro rfl
      exact .nil
  | cons x xs ih =>
    constructor
    · intro h
      cases h with
      | cons read rest =>
        obtain ⟨z, mem, rfl⟩ := read
        obtain rfl := List.mem_singleton.mp mem
        rw [ih.mp rest]
        rfl
    · rintro rfl
      exact .cons (u := [x]) ⟨x, by simp, rfl⟩ (ih.mpr rfl)

@[simp] theorem erase_marks (xs : List Nat) : erase (marks xs) = [] := by
  simp [erase, marks, List.filter_eq_nil_iff]

@[simp] theorem allows_marks (xs tail : List Nat) :
    allows (marks xs) tail ↔ tail.headD 3 ∉ xs := by
  induction xs with
  | nil =>
    simp [allows, marks]
  | cons x xs ih =>
    rw [show marks (x :: xs) = 4 * x :: marks xs from rfl, allows, erase_marks, ih]
    simp [ne_comm]

structure Model where
  body : Grammar
  t : Machine
  code : Nat → Nat
  alphabet : List Nat
  vs : Std.HashSet LR.Veto
  name : Nat → Nat → Nat
  rows : Nat

namespace Model

/-- This relation uses only the table's ordinary decisions. No placement
    of markers in a proposed grammar is accepted on faith. -/
def bans (m : Model) (q id : Nat) : List Nat :=
  m.alphabet.filter fun x =>
    m.vs.contains ⟨q, m.code x, some id⟩ &&
    !(ready m.t q (m.code x)).contains (.reduce id)

def project (m : Model) : Nat → Rhs → Option (Nat × Rhs)
  | q, [] => some (q, [])
  | q, .tokens (x :: xs) :: p => do
    let d ← shift m.t q (m.code x)
    let (r, rest) ← m.project d p
    return (r, .tokens (x :: xs) :: rest)
  | q, .nt i :: p => do
    let d ← m.t.goto q i
    let (r, rest) ← m.project d p
    return (r, .nt (m.name q i) :: rest)
  | _, _ => none

def expansion (m : Model) (q id : Nat) (p : Rhs) : Option Rhs := do
  let (d, rhs) ← m.project q p
  return rhs ++ literals (marks (m.bans d id))

def family (m : Model) (rs : Array (Nat × Rhs)) (q i : Nat) : Family :=
  (List.range rs.size).filterMap fun id => do
    let (j, p) ← rs[id]?
    guard (i == j)
    m.expansion q id p

theorem family_iff {m : Model} {q i : Nat} {x : Rhs} :
    x ∈ m.family (catalog m.body) q i ↔
    ∃ id : Nat, ∃ p d rhs, (catalog m.body)[id]? = some (i, p) ∧
      m.project q p = some (d, rhs) ∧ x = rhs ++ literals (marks (m.bans d id)) := by
  unfold family
  rw [List.mem_filterMap]
  constructor
  · rintro ⟨id, _, res⟩
    simp only [bind, Option.bind, expansion, pure, Pure.pure] at res
    split at res
    · contradiction
    rename_i pair slot
    obtain ⟨j, p⟩ := pair
    simp only [guard, beq_iff_eq] at res
    split at res
    · contradiction
    rename_i eq
    split at eq
    case isFalse =>
      contradiction
    subst j
    split at res
    · contradiction
    rename_i pair proj
    obtain ⟨d, rhs⟩ := pair
    exact ⟨id, p, d, rhs, slot, proj, (Option.some.inj res).symm⟩
  · rintro ⟨id, p, d, rhs, slot, proj, rfl⟩
    refine ⟨id, List.mem_range.mpr (Array.getElem?_eq_some_iff.mp slot).choose, ?_⟩
    simp [slot, expansion, proj, guard]

def symbol (m : Model) : Atom → Bool
  | .nt i => i < m.body.size
  | .tokens (x :: xs) => (x :: xs).all fun y =>
      m.alphabet.contains y && y % 4 != 0 && m.code y == m.code x
  | _ => false

def edges (m : Model) (q : Nat) : Bool :=
  m.alphabet.all fun x =>
    let a := m.code x
    !(ready m.t q a).contains .shift ||
      ((shift m.t q a).any (· < m.rows))

def check (m : Model) (g : Grammar) : Bool :=
  let rs := catalog m.body
  (List.range rs.size).all (fun id =>
    match rs[id]? with
    | none => false
    | some (i, p) => m.t.rule id == some (i, p.length) && p.all m.symbol) &&
  (List.range m.rows).all fun q =>
    m.edges q && (List.range m.body.size).all fun i =>
      match m.t.goto q i with
      | none => true
      | some d => d < m.rows && rules g (m.name q i) == m.family rs q i

structure Valid (m : Model) (g : Grammar) : Prop where
  slot : ∀ {id : Nat} {i p}, (catalog m.body)[id]? = some (i, p) →
    m.t.rule id = some (i, p.length) ∧ p.all m.symbol = true
  next : ∀ {q x}, q < m.rows → x ∈ m.alphabet → Move.shift ∈ ready m.t q (m.code x) →
    ∃ d, shift m.t q (m.code x) = some d ∧ d < m.rows
  goto : ∀ {q i d}, q < m.rows → i < m.body.size → m.t.goto q i = some d →
    d < m.rows ∧ rules g (m.name q i) = m.family (catalog m.body) q i

theorem valid {m : Model} {g : Grammar} (ok : m.check g = true) : m.Valid g := by
  obtain ⟨rs, all⟩ := Bool.and_eq_true_iff.mp ok
  constructor
  · intro id i p slot
    have rule_ok := List.all_eq_true.mp rs id (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp slot).choose)
    simpa only [slot, Bool.and_eq_true, beq_iff_eq] using rule_ok
  · intro q x row hit step
    have shifts := (Bool.and_eq_true_iff.mp (List.all_eq_true.mp all q (List.mem_range.mpr row))).1
    have yes := List.all_eq_true.mp shifts x hit
    simpa [step, Option.any_eq_true] using yes
  · intro q i d row bound edge
    have gotos := (Bool.and_eq_true_iff.mp (List.all_eq_true.mp all q (List.mem_range.mpr row))).2
    have yes := List.all_eq_true.mp gotos i (List.mem_range.mpr bound)
    simpa only [edge, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] using yes

end Model

end RustyLR.Marked
