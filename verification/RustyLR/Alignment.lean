import RustyLR.Ranking

/-! A simulation of two pushdown machines. The source has ordinary
    (uncompressed) rows. Its image may identify states or enter a chain.
    In particular, checking a folded append after a quotient would be
    insufficient: the two original frames might merely share an image. -/
namespace RustyLR.DFS

/-- Use a sparse index for the repeated lookups in the simulation.
    In case of duplicate keys, keep the first occurrence just as find? does. -/
private def entriesIndex (xs : List Entry) : Std.HashMap (Position × Nat) Cell :=
  xs.foldr (fun e acc => acc.insert (e.src, e.term) e.cell) ∅

private theorem lookup_index (xs : List Entry) (q : Position) (t : Nat) :
    (entriesIndex xs).getD (q, t) {} =
      match xs.find? (fun e => e.src == q && e.term == t) with
      | some e => e.cell
      | none => {} := by
  induction xs with
  | nil =>
    simp [entriesIndex]
  | cons x xs ih =>
    change ((entriesIndex xs).insert (x.src, x.term) x.cell).getD (q, t) {} = _
    rw [Std.HashMap.getD_insert, List.find?_cons]
    have same : ((x.src, x.term) == (q, t)) = (x.src == q && x.term == t) := by
      rw [Bool.eq_iff_iff]
      simp
    rw [same]
    cases h : (x.src == q && x.term == t)
    · exact ih
    · rfl

def Table.indexed (t : Table) : Machine :=
  let index := entriesIndex t.entries.toList
  ⟨fun q a => index.getD (q, a) {}, t.rule, t.goto⟩

theorem Table.indexed_eq (t : Table) : t.indexed = t.machine := by
  have eq : (fun q a => (entriesIndex t.entries.toList).getD (q, a) {}) = t.lookup := by
    funext q a
    rw [lookup_index, Array.find?_toList]
    rfl
  exact congrArg (fun f => Machine.mk f t.rule t.goto) eq

def Alphabet (letters : Nat) (xs : List Nat) : Prop := ∀ a ∈ xs, a < letters

def Correspond (a b : Machine) (letters : Nat) : Prop :=
  ∀ input, Alphabet letters input → ∀ n,
    paths a n ⟨[(0, 0)], input, []⟩ = paths b n ⟨[(0, 0)], input, []⟩

theorem Correspond.trans {a b c : Machine} {letters : Nat} (ab : Correspond a b letters)
    (bc : Correspond b c letters) : Correspond a c letters :=
  fun input h n => (ab input h n).trans (bc input h n)

structure Domain where
  states : Nat
  letters : Nat
  graph : Ranking

namespace Domain

def contains (d : Domain) (q : Position) := q.2 == 0 && q.1 < d.states

def Valid (d : Domain) (stack : List Position) : Prop :=
  d.graph.Valid stack ∧ ∀ q ∈ stack, d.contains q = true

theorem root {d : Domain} (ok : 0 < d.states) : d.Valid [(0, 0)] :=
  ⟨.root, by simp [contains, ok]⟩

theorem active {d : Domain} {q : Position} {qs : List Position} (ok : d.Valid (q :: qs)) :
    d.graph.active q = true := by
  cases ok.1 with
  | root =>
    simp [Ranking.active]
  | push _ edge =>
    simp [Ranking.active, List.ne_nil_of_mem edge]

def pushes (d : Domain) (b q : Position) :=
  d.contains q && (d.graph.pred q).contains b

theorem push {d : Domain} {b q : Position} {qs : List Position} (stack : d.Valid (b :: qs))
    (edge : d.pushes b q = true) :
    d.Valid (q :: b :: qs) := by
  simp only [pushes, Bool.and_eq_true, List.contains_iff_mem] at edge
  exact ⟨.push stack.1 edge.2, List.forall_mem_cons.mpr ⟨edge.1, stack.2⟩⟩

def pop (d : Domain) (q : Position) (n : Nat) (check : Position → Bool) :=
  d.graph.pop 0 n q fun b _ => check b

theorem pop_sound {d : Domain} {q : Position} {qs : List Position} {n : Nat}
    {f : Position → Bool} (stack : d.Valid (q :: qs))
    (ok : d.pop q n f = true) :
    ∃ b bs, (q :: qs).drop n = b :: bs ∧ d.Valid (b :: bs) ∧ f b = true := by
  obtain ⟨b, bs, _, h, valid, _, test⟩ := Ranking.pop_sound stack.1 ok
  refine ⟨b, bs, h, ⟨valid, ?_⟩, test⟩
  rw [← h]
  exact fun x hx => stack.2 x (List.mem_of_mem_drop hx)

def all (d : Domain) (test : Position → Nat → Bool) : Bool :=
  0 < d.states && (List.range d.states).all fun i =>
    !d.graph.active (i, 0) || (List.range d.letters).all (test (i, 0))

theorem all_sound {d : Domain} {test : Position → Nat → Bool} (ok : d.all test = true)
    {q : Position} {qs : List Position} {a : Nat} {as : List Nat}
    (stack : d.Valid (q :: qs)) (input : Alphabet d.letters (a :: as)) : test q a = true := by
  obtain ⟨i, j⟩ := q
  have inside := stack.2 (i, j) (by simp)
  simp only [contains, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at inside
  obtain ⟨rfl, bound⟩ := inside
  have row := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 i (List.mem_range.mpr bound)
  simp only [active stack, Bool.not_true, Bool.false_or] at row
  exact List.all_eq_true.mp row a (List.mem_range.mpr (input a (by simp)))

end Domain

structure Alignment where
  d : Domain
  src : Machine
  dst : Machine
  rename : Position → Position

namespace Alignment

def effect (s : Alignment) (q : Position) (a : Nat) : Move → Bool
  | .shift =>
    match (s.src.lookup q a).edge, (s.dst.lookup (s.rename q) a).edge with
    | some e, some next =>
      next == {e with target := s.rename e.target} &&
      match e.append with
      | none => s.d.pushes q e.target
      | some n => s.d.pop q n (· == e.target)
    | _, _ => false
  | .reduce i =>
    match s.src.rule i with
    | none => false
    | some (lhs, n) =>
      s.dst.rule i == some (lhs, n) &&
      s.d.pop q n fun b =>
        match s.src.goto b.1 lhs with
        | none => false
        | some k =>
          let v := s.rename (k, 0)
          b.2 == 0 && s.d.pushes b (k, 0) && (s.rename b).2 == 0 &&
            v.2 == 0 && s.dst.goto (s.rename b).1 lhs == some v.1

def cell (s : Alignment) (q : Position) (a : Nat) : Bool :=
  let actions := order (s.src.lookup q a).plan
  actions == order (s.dst.lookup (s.rename q) a).plan &&
    actions.all (s.effect q a)

def check (s : Alignment) : Bool :=
  s.rename (0, 0) == (0, 0) && s.d.all s.cell

def translate (s : Alignment) (c : Config) : Config := {c with stack := c.stack.map s.rename}

theorem step {s : Alignment} {q : Position} {qs : List Position} {a : Nat} {as : List Nat}
    {h : Trace} {m : Move}
    (stack : s.d.Valid (q :: qs)) (input : Alphabet s.d.letters (a :: as))
    (ok : s.effect q a m = true) :
    let c : Config := ⟨q :: qs, a :: as, h⟩
    let next := child s.src c m
    s.d.Valid next.stack ∧ Alphabet s.d.letters next.input ∧
      child s.dst (s.translate c) m = s.translate next := by
  have tail : Alphabet s.d.letters as := by
    intro t ht
    exact input t (List.mem_cons_of_mem a ht)
  cases m with
  | shift =>
    simp only [effect] at ok
    split at ok
    · rename_i e f he hf
      obtain ⟨eq, move⟩ := Bool.and_eq_true_iff.mp ok
      obtain rfl := eq_of_beq eq
      cases append : e.append with
      | none =>
        rw [append] at move
        simp only [child, transition, translate, he, hf, append, List.map_cons, Option.bind_some,
          Option.getD_some, bind, pure]
        exact ⟨Domain.push stack move, tail, trivial⟩
      | some n =>
        rw [append] at move
        obtain ⟨b, bs, pop, valid, hb⟩ := Domain.pop_sound stack move
        obtain rfl := eq_of_beq hb
        have mapped := congrArg (List.map s.rename) pop
        simp only [List.map_cons, List.map_drop] at mapped
        simp [child, transition, translate, he, hf, append, pop, mapped, guard, -List.head?_drop]
        exact ⟨valid, tail⟩
    · contradiction
  | reduce id =>
    simp only [effect] at ok
    split at ok
    · contradiction
    · rename_i lhs n rule
      obtain ⟨targetRule, move⟩ := Bool.and_eq_true_iff.mp ok
      obtain ⟨⟨b, off⟩, bs, pop, valid, hb⟩ := Domain.pop_sound stack move
      simp only at hb
      split at hb
      · contradiction
      · rename_i k go
        simp only [Bool.and_eq_true, beq_iff_eq] at hb
        obtain ⟨⟨⟨⟨rfl, push⟩, base⟩, dest⟩, target⟩ := hb
        have mapped := congrArg (List.map s.rename) pop
        simp only [List.map_cons, List.map_drop] at mapped
        have frame : s.rename (b, 0) = ((s.rename (b, 0)).1, 0) := by
          exact Prod.ext rfl base
        have endp : s.rename (k, 0) = ((s.rename (k, 0)).1, 0) := by
          exact Prod.ext rfl dest
        rw [frame] at mapped
        simp [child, transition, translate, rule, eq_of_beq targetRule, pop, mapped, go, target,
          Domain.push valid push, input, endp.symm]
        exact frame.symm

theorem paths_eq {s : Alignment} (ok : s.check = true) (n : Nat) (c : Config)
    (stack : s.d.Valid c.stack) (input : Alphabet s.d.letters c.input) :
    paths s.src n c = paths s.dst n (s.translate c) := by
  induction n generalizing c with
  | zero =>
    rfl
  | succ n ih =>
    rcases c with ⟨_ | ⟨q, qs⟩, _ | ⟨a, as⟩, h⟩
    · simp [paths, accepted, translate, moves, order]
    · simp [paths, accepted, translate, moves, order]
    · simp [paths, accepted, translate]

    -- Each enabled move keeps its position in the translated row.
    simp [paths, accepted, translate, moves]
    have row := Domain.all_sound (Bool.and_eq_true_iff.mp ok).2 stack input
    obtain ⟨eq, each⟩ := Bool.and_eq_true_iff.mp row
    rw [← eq_of_beq eq]
    simp only [List.flatMap_def]
    apply congrArg List.flatten
    apply List.map_congr_left
    intro m mem
    obtain ⟨valid, tail, childEq⟩ := step (h := h) stack input (List.all_eq_true.mp each m mem)
    let next := child s.src ⟨q :: qs, a :: as, h⟩ m
    have subtree := ih next valid tail
    exact subtree.trans (congrArg (paths s.dst n) childEq.symm)

/-- Transport a bound on the entire search, including failing siblings,
    from a finite table back to the machine being checked. -/
theorem covers {s : Alignment} (ok : s.check = true) (n : Nat) (c : Config)
    (stack : s.d.Valid c.stack) (input : Alphabet s.d.letters c.input)
    (bound : covered s.dst n (s.translate c) = true) : covered s.src n c = true := by
  induction n generalizing c with
  | zero =>
    contradiction
  | succ n ih =>
    rcases c with ⟨_ | ⟨q, qs⟩, _ | ⟨a, as⟩, h⟩
    · simp [covered, accepted, moves, order]
    · simp [covered, accepted, moves, order]
    · simp [covered, accepted, moves, order]
    have row := Domain.all_sound (Bool.and_eq_true_iff.mp ok).2 stack input
    obtain ⟨eq, each⟩ := Bool.and_eq_true_iff.mp row
    simp only [covered, accepted, translate, moves, List.map_cons, List.isEmpty_cons, Bool.not_false,
      Bool.and_false, Bool.false_or, List.all_eq_true, Bool.and_eq_true] at bound ⊢
    intro m mem
    obtain ⟨valid, tail, childEq⟩ := step (h := h) stack input (List.all_eq_true.mp each m mem)
    constructor
    · cases e : transition s.src ⟨q :: qs, a :: as, h⟩ m with
      | some =>
        rfl
      | none =>
        have impossible := valid.1
        simp [child, e] at impossible
        cases impossible
    · apply ih
      · exact valid
      · exact tail
      rw [← childEq]
      exact (bound m (by rwa [← eq_of_beq eq])).2

theorem sound {s : Alignment} (ok : s.check = true) :
    Correspond s.src s.dst s.d.letters := by
  intro input valid n
  have start : 0 < s.d.states := by
    simpa only [check, Domain.all, Bool.and_eq_true, decide_eq_true_eq] using
      (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ok).2).1
  simpa [translate, eq_of_beq (Bool.and_eq_true_iff.mp ok).1] using
    paths_eq ok n ⟨[(0, 0)], input, []⟩ (Domain.root start) valid

end Alignment
end RustyLR.DFS
