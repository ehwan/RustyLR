import RustyLR.Pairing

/-! Intersect a marked grammar with the tests on the next token.
    Read each right side from right to left. A letter becomes the new
    lookahead. A successful test produces no letter and keeps the old
    lookahead. Only the difficult cases need this comparison. -/
namespace RustyLR.Marked
open Language

def ahead (u : Word) (j : Nat) : Nat := (erase u ++ [j]).headD 3

private theorem head_append (xs ys : Word) (j : Nat) :
    (xs ++ (ys ++ [j])).headD 3 = (xs ++ [(ys ++ [j]).headD 3]).headD 3 := by
  cases xs
  all_goals cases ys
  all_goals rfl

theorem ahead_append (u v : Word) (j : Nat) : ahead (u ++ v) j = ahead u (ahead v j) := by
  simp only [ahead, erase_append, List.append_assoc]
  exact head_append ..

theorem permits_append (u v : Word) (j : Nat) :
    allows (u ++ v) [j] ↔ allows u [ahead v j] ∧ allows v [j] := by
  induction u with
  | nil =>
    simp [allows]
  | cons x xs ih =>
    rw [List.cons_append, allows, ih, allows, erase_append, List.append_assoc, head_append]
    exact and_assoc.symm

structure Index where
  tokens : List Nat
  count : Nat
  first : Nat → Nat → List Nat
  name : Nat → Nat → Nat → Nat

namespace Index

abbrev Edges := List (Nat × Rhs)

/-- Suggest which first letters can return from a variable with
    lookahead j. Missing entries are checked against all productions. -/
def active (m : Index) (n j : Nat) : List Nat :=
  if n < m.count && m.tokens.contains j then m.first n j else []

def proper (m : Index) : Atom → Bool
  | .any => false
  | .nt _ => true
  | .tokens xs => xs.all (fun x => x % 4 == 0 || m.tokens.contains x)

def emit (j x : Nat) : Option (Nat × Rhs) :=
  if x % 4 = 0 then
    if x/4 = j then none else some (j, [])
  else some (x, [.tokens [x]])

def edges (m : Index) (x : Atom) (j : Nat) : Edges :=
  match x with
  | .any => []
  | .tokens xs => xs.filterMap (emit j)
  | .nt n => (m.active n j).map fun i => (i, [.nt (m.name n j i)])

def extend (m : Index) (x : Atom) (suffix : Edges) : Edges :=
  suffix.flatMap fun (k, q) => (m.edges x k).map fun (i, p) => (i, p ++ q)

def routes (m : Index) (j : Nat) : Rhs → Edges
  | [] => [(j, [])]
  | x :: xs => m.extend x (m.routes j xs)

variable {m : Index} {g : Grammar}

def Forward (m : Index) (g : Grammar) : Val := fun n u =>
  ∀ j ∈ m.tokens, allows u [j] →
    ahead u j ∈ m.tokens ∧ ahead u j ∈ m.active n j ∧
      Derives g (m.name n j (ahead u j)) (erase u)

private theorem read {x : Atom} {u : Word} {j : Nat} (ok : m.proper x = true)
    (h : Reads (m.Forward g) x u)
    (term : j ∈ m.tokens) (pass : allows u [j]) :
    ahead u j ∈ m.tokens ∧
      ∃ q, (ahead u j, q) ∈ m.edges x j ∧ Seq (Derives g) q (erase u) := by
  cases x with
  | any =>
    contradiction
  | nt n =>
    obtain ⟨member, hit, word⟩ := h j term pass
    refine ⟨member, _, List.mem_map.mpr ⟨(ahead u j), hit, rfl⟩, ?_⟩
    simpa using Seq.cons (v := Derives g) (x := .nt (m.name n j (ahead u j)))
      (u := erase u) word .nil
  | tokens xs =>
    obtain ⟨x, mem, rfl⟩ := h
    have allowed := List.all_eq_true.mp ok x mem
    by_cases mark : x % 4 = 0
    · have no : x/4 ≠ j := by
        simpa [allows, mark, erase] using pass
      simp [ahead, erase, mark]
      exact ⟨term, [], List.mem_filterMap.mpr ⟨x, mem, by simp [emit, mark, no]⟩, .nil⟩
    · simp [ahead, erase, mark]
      refine ⟨?_, [Atom.tokens [x]], ?_, ?_⟩
      · simpa [mark] using allowed
      · exact List.mem_filterMap.mpr ⟨x, mem, by simp [emit, mark]⟩
      · exact .cons (u := [x]) (x := .tokens [x]) ⟨x, by simp, rfl⟩ .nil

theorem forward {p : Rhs} {u : Word} {j : Nat} (ok : p.all m.proper = true)
    (h : Seq (m.Forward g) p u) (term : j ∈ m.tokens) (pass : allows u [j]) :
    ahead u j ∈ m.tokens ∧
      ∃ q, (ahead u j, q) ∈ m.routes j p ∧ Seq (Derives g) q (erase u) := by
  induction h with
  | nil =>
    exact ⟨term, [], List.mem_singleton.mpr rfl, .nil⟩
  | @cons x xs u v here _ ih =>
    obtain ⟨one, rest⟩ := Bool.and_eq_true_iff.mp ok
    obtain ⟨left, right⟩ := (permits_append u v j).mp pass
    obtain ⟨next, q, qs, tail⟩ := ih rest right
    obtain ⟨head, p, ps, start⟩ := read one here next left
    rw [ahead_append, erase_append]
    exact ⟨head, (p ++ q), List.mem_flatMap.mpr ⟨_, qs, List.mem_map.mpr ⟨_, ps, rfl⟩⟩, start.append tail⟩

def Backward (m : Index) (g : Grammar) : Val := fun z w =>
  ∀ n j i, i ∈ m.active n j → m.name n j i = z →
    ∃ u, Derives g n u ∧ ahead u j = i ∧ erase u = w ∧ allows u [j]

private theorem unread {x : Atom} {j i : Nat} {p : Rhs} {w : Word} (hit : (i, p) ∈ m.edges x j)
    (h : Seq (m.Backward g) p w) :
    ∃ u, Reads (Derives g) x u ∧ ahead u j = i ∧ erase u = w ∧ allows u [j] := by
  cases x with
  | any =>
    contradiction
  | nt n =>
    obtain ⟨k, hk, eq⟩ := List.mem_map.mp hit
    cases eq
    have active := (single (v := m.Backward g) (x := .nt (m.name n j i)) (w := w)).mp
      ⟨[Atom.nt (m.name n j i)], List.mem_singleton.mpr rfl, h⟩
    exact active n j i hk rfl
  | tokens xs =>
    obtain ⟨a, mem, chosen⟩ := List.mem_filterMap.mp hit
    unfold emit at chosen
    refine ⟨[a], ⟨a, mem, rfl⟩, ?_⟩
    split at chosen
    · rename_i zero
      split at chosen
      · contradiction
      · rename_i pass
        cases chosen
        cases h
        simp [ahead, erase, allows, zero, pass]
    · rename_i real
      cases chosen
      have read := (single (v := m.Backward g) (x := .tokens [i]) (w := w)).mp
        ⟨[Atom.tokens [i]], by simp, h⟩
      obtain ⟨x, hx, rfl⟩ := read
      obtain rfl := List.mem_singleton.mp hx
      simp [ahead, erase, allows, real]

theorem backward {j i : Nat} {p q : Rhs} {w : Word} (hit : (i, q) ∈ m.routes j p)
    (h : Seq (m.Backward g) q w) :
    ∃ u, Seq (Derives g) p u ∧ ahead u j = i ∧ erase u = w ∧ allows u [j] := by
  induction p generalizing i q w with
  | nil =>
    cases List.mem_singleton.mp hit
    cases h
    exact ⟨[], .nil, rfl, rfl, trivial⟩
  | cons x xs ih =>
    obtain ⟨⟨k, z⟩, suffix, step⟩ := List.mem_flatMap.mp hit
    obtain ⟨⟨i, p⟩, edge, eq⟩ := List.mem_map.mp step
    cases eq
    obtain ⟨u, v, rfl, head, tail⟩ := split_seq h
    obtain ⟨b, seq, rfl, word, pass⟩ := ih suffix tail
    obtain ⟨a, read, rfl, spelt, test⟩ := unread edge head
    exact ⟨(a ++ b), .cons read seq, ahead_append .., by rw [erase_append, spelt, word],
      (permits_append ..).mpr ⟨test, pass⟩⟩

end Index
end RustyLR.Marked
