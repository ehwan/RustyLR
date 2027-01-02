import RustyLR.Forks
import RustyLR.TablePath

/-! Translation validation for the two optimizations that change the
    length of a successful run: bypassing a string of forced reductions
    and absorbing a list reduction into the preceding shift. -/
namespace RustyLR.DFS

structure Shortcut where
  d : Domain
  src : Machine
  dst : Machine
  candidate : Position → Option Nat

namespace Shortcut

/-- All intermediate rows force the same unit action regardless of
    lookahead. A miss at any of them requires a miss at the endpoint. -/
def forced (s : Shortcut) (q target : Position) (id : Nat) : Bool :=
  (List.range s.d.letters).all fun a =>
    let actions := order (s.src.lookup q a).plan
    actions == [.reduce id] || (actions.isEmpty && (order (s.src.lookup target a).plan).isEmpty)

def chain (s : Shortcut) (b target : Position) : Nat → Position → Bool
  | 0, q => q == target
  | k + 1, q =>
    if q == target then true
    else
      match s.candidate q with
      | none => false
      | some i =>
        match s.src.rule i with
        | some (lhs, 1) =>
          b.2 == 0 && s.forced q target i &&
          match s.src.goto b.1 lhs with
          | none => false
          | some next => s.chain b target k (next, 0)
        | _ => false

private theorem force_or_miss {s : Shortcut} {q r : Position} {i a : Nat} {as : List Nat}
    (ok : s.forced q r i = true) (input : Alphabet s.d.letters (a :: as)) :
    order (s.src.lookup q a).plan = [.reduce i] ∨
      (order (s.src.lookup q a).plan = [] ∧ order (s.src.lookup r a).plan = []) := by
  simpa using List.all_eq_true.mp ok a (List.mem_range.mpr (input a (by simp)))

theorem chain_sound {s : Shortcut} {b target : Position} {k : Nat} {q : Position}
    {qs : List Position} {input : List Nat} {h g : Trace}
    (alphabet : Alphabet s.d.letters input)
    (ok : s.chain b target k q = true) :
    Delay s.src k ⟨q :: b :: qs, input, h⟩ ⟨target :: b :: qs, input, g⟩ := by
  cases input with
  | nil =>
    exact Delay.endOfInput s.src k q (b :: qs) target (b :: qs) h g
  | cons a as =>
    induction k generalizing q h with
    | zero =>
      obtain rfl := eq_of_beq ok
      exact Delay.same s.src 0 (q :: b :: qs) (a :: as) h g
    | succ k ih =>
      rw [chain] at ok
      split at ok
      · rename_i same
        obtain rfl := eq_of_beq same
        exact Delay.same s.src (k + 1) (q :: b :: qs) (a :: as) h g
      split at ok
      · contradiction
      rename_i i candidate
      split at ok
      · rename_i lhs rule
        simp only [Bool.and_eq_true, beq_iff_eq] at ok
        obtain ⟨⟨base, one⟩, more⟩ := ok
        rcases force_or_miss one alphabet with step | ⟨l, r⟩
        · split at more
          · contradiction
          · rename_i k' go
            obtain ⟨b, off⟩ := b
            obtain rfl := base
            apply Delay.step step (by simp [child, transition, rule, go])
            simpa [child, transition, rule, go] using ih (h := .reduce i :: h) more
        · exact Delay.miss l r
      · contradiction

/-- After the item, reducing a separated list removes the item, n
    separators and the old list. Its goto must restore exactly the list
    frame exposed by the compressed append for every possible caller. -/
def append (s : Shortcut) (q item target : Position) (n : Nat) : Bool :=
  match s.candidate item with
  | none => false
  | some i =>
    match s.src.rule i with
    | none => false
    | some (lhs, len) =>
      len == n + 2 && s.forced item target i && target.2 == 0 &&
      s.d.pop q n fun b =>
        b == target && s.d.pop b 1 fun caller =>
          caller.2 == 0 && s.src.goto caller.1 lhs == some target.1

theorem append_sound {s : Shortcut} {q : Position} {qs : List Position}
    {item target : Position} {n : Nat} {as : List Nat} {h g : Trace}
    (stack : s.d.Valid (q :: qs)) (input : Alphabet s.d.letters as)
    (ok : s.append q item target n = true) :
    ∃ rest, (q :: qs).drop n = target :: rest ∧ s.d.Valid (target :: rest) ∧
      Delay s.src (s.d.states + 1) ⟨item :: q :: qs, as, h⟩ ⟨target :: rest, as, g⟩ := by
  unfold append at ok
  split at ok
  · contradiction
  rename_i i candidate
  split at ok
  · contradiction
  rename_i lhs len rule
  simp only [Bool.and_eq_true, beq_iff_eq] at ok
  obtain ⟨⟨⟨width, force⟩, off⟩, pop⟩ := ok
  subst len
  obtain ⟨b, rest, drop, valid, land⟩ := Domain.pop_sound stack pop
  simp only [Bool.and_eq_true, beq_iff_eq] at land
  obtain ⟨same, up⟩ := land
  subst target
  refine ⟨rest, drop, valid, ?_⟩
  cases as with
  | nil =>
    exact Delay.endOfInput s.src (s.d.states + 1) item (q :: qs) b rest h g
  | cons a as =>
    rcases force_or_miss force input with step | ⟨left, right⟩
    · obtain ⟨⟨base, j⟩, tail, prior, _, caller⟩ := Domain.pop_sound valid up
      simp only [Bool.and_eq_true, beq_iff_eq] at caller
      obtain ⟨rfl, go⟩ := caller
      simp only [List.drop_succ_cons, List.drop_zero] at prior
      subst rest
      obtain ⟨k, offset⟩ := b
      obtain rfl := off
      have more : (q :: qs).drop (n + 1) = (base, 0) :: tail := by
        rw [← List.drop_drop, drop]
        rfl
      apply Delay.step step (by simp [child, transition, rule, more, go])
      simp [child, transition, rule, more, go]
      exact Delay.same s.src s.d.states _ (a :: as) (Move.reduce i :: h) g
    · exact Delay.miss left right

/-- Check explicit moves against both tables. On a reduction, the base
    may be arbitrarily far back and its goto can itself be redirected. -/
def effect (s : Shortcut) (q : Position) (a : Nat) : Move → Bool
  | .shift =>
    match (s.src.lookup q a).edge, (s.dst.lookup q a).edge with
    | some old, some next =>
      old.append.isNone &&
      match next.append with
      | none =>
        s.d.pushes q next.target && s.chain q next.target (s.d.states + 1) old.target
      | some n => s.append q old.target next.target n
    | _, _ => false
  | .reduce i =>
    match s.src.rule i with
    | none => false
    | some (lhs, n) =>
      s.dst.rule i == some (lhs, n) &&
      s.d.pop q n fun b =>
        match s.src.goto b.1 lhs, s.dst.goto b.1 lhs with
        | some j, some k =>
          b.2 == 0 && s.d.pushes b (k, 0) && s.chain b (k, 0) (s.d.states + 1) (j, 0)
        | _, _ => false

def cell (s : Shortcut) (q : Position) (a : Nat) : Bool :=
  let xs := order (s.src.lookup q a).plan
  xs == order (s.dst.lookup q a).plan && xs.all (s.effect q a)

def check (s : Shortcut) := s.d.all s.cell

theorem step {s : Shortcut} {q : Position} {qs : List Position} {a : Nat} {as : List Nat}
    {h g : Trace} {m : Move} (stack : s.d.Valid (q :: qs))
    (input : Alphabet s.d.letters (a :: as)) (ok : s.effect q a m = true) :
    let c : Config := ⟨q :: qs, a :: as, h⟩
    let after := child s.dst ⟨q :: qs, a :: as, g⟩ m
    s.d.Valid after.stack ∧ Alphabet s.d.letters after.input ∧
      (child s.src c m).history = m :: h ∧ after.history = m :: g ∧
      Delay s.src (s.d.states + 1) (child s.src c m) after := by
  have tail : Alphabet s.d.letters as := by
    intro t ht
    exact input t (List.mem_cons_of_mem a ht)
  cases m with
  | shift =>
    simp only [effect] at ok
    split at ok
    · rename_i old next fromEdge toEdge
      obtain ⟨plain, e⟩ := Bool.and_eq_true_iff.mp ok
      have no := Option.isNone_iff_eq_none.mp plain
      split at e
      · rename_i init
        obtain ⟨push, steps⟩ := Bool.and_eq_true_iff.mp e
        simp only [child, transition, fromEdge, toEdge, no, init, Option.bind_some, Option.getD_some, bind, pure]
        exact ⟨Domain.push stack push, tail, trivial, trivial, chain_sound tail steps⟩
      · rename_i n ap
        obtain ⟨rest, drop, valid, agree⟩ :=
          append_sound (h := .shift :: h) (g := .shift :: g) stack tail e
        simp [child, transition, fromEdge, toEdge, no, ap, guard, drop, -List.head?_drop]
        exact ⟨valid, tail, agree⟩
    · contradiction
  | reduce i =>
    simp only [effect] at ok
    split at ok
    · contradiction
    rename_i lhs n rule
    obtain ⟨dstRule, p⟩ := Bool.and_eq_true_iff.mp ok
    obtain ⟨⟨b, off⟩, bs, drop, valid, okBase⟩ := Domain.pop_sound stack p
    simp only at okBase
    split at okBase
    · rename_i j k go go'
      simp only [Bool.and_eq_true, beq_iff_eq] at okBase
      obtain ⟨⟨rfl, push⟩, steps⟩ := okBase
      simp [child, transition, rule, eq_of_beq dstRule, drop, go, go']
      exact ⟨Domain.push valid push, input, chain_sound input steps⟩
    · contradiction

theorem sound {s : Shortcut} (ok : s.check = true) :
    Simulates s.src s.dst s.d.letters (Trim s.src s.dst) := by
  apply Shortens.simulates (d := s.d) (k := s.d.states + 1)
  refine ⟨of_decide_eq_true (Bool.and_eq_true_iff.mp ok).1, ?_⟩
  rintro (_ | ⟨q, qs⟩) (_ | ⟨a, as⟩) h g stack input
  · simp [moves, order]
  · simp [moves, order]
  · simp [moves, order]
  obtain ⟨same, each⟩ := Bool.and_eq_true_iff.mp (Domain.all_sound ok stack input)
  exact ⟨eq_of_beq same, fun m mem => step stack input (List.all_eq_true.mp each m mem)⟩

end Shortcut

def shortcut (s : Encoding.Source) (a b : Array Encoding.State) : Shortcut :=
  let src := control s a
  let dst := control s b
  let candidate := fun q : Position => do
    let row ← a[q.1]?
    (← row.reductions[0]?).rules[0]?
  ⟨domain s b dst, src, dst, candidate⟩

def Route.shortcuts (r : Route) (s : Encoding.Source) (raw : Array Encoding.State) : Bool :=
  (shortcut s raw r.bypassed).check && (shortcut s r.bypassed r.folded).check

def Route.hidden (r : Route) (s : Encoding.Source) (raw : Array Encoding.State) (input : List Nat)
    (before after : Trace) : Prop :=
  ∃ middle, Trim (control s raw) (control s r.bypassed) input before middle ∧
    Trim (control s r.bypassed) (control s r.folded) input middle after

theorem Route.same_forks {r : Route} {s : Encoding.Source} {raw : Array Encoding.State}
    {input : List Nat} {xs ys : List Trace} (matched : Paired (r.hidden s raw input) xs ys) :
    xs.map (fun x => forks (control s raw) input x.reverse) =
      ys.map (fun y => forks (control s r.folded) input y.reverse) := by
  induction matched with
  | nil =>
    rfl
  | cons one _ ih =>
    obtain ⟨_, first, second⟩ := one
    simp only [List.map_cons, first.forks_eq, second.forks_eq, ih]

theorem Route.shortcuts_sound {r : Route} {s : Encoding.Source} {raw : Array Encoding.State}
    (ok : r.shortcuts s raw = true) :
    Simulates (control s raw) (control s r.folded) (letters s) (r.hidden s raw) := by
  obtain ⟨a, b⟩ := Bool.and_eq_true_iff.mp ok
  exact (Shortcut.sound a).trans (Shortcut.sound b)

def Succeeds (t : Machine) (c : Config) : Prop := ∃ n, paths t n c ≠ []

theorem succeeds_stable {t : Machine} {c : Config} {n : Nat} {xs : List Trace}
    (ok : ∀ k ≥ n, (paths t k c).length = xs.length) :
    Succeeds t c ↔ xs ≠ [] := by
  constructor
  · rintro ⟨m, h⟩ rfl
    have zero := ok (max m n) (Nat.le_max_right ..)
    have le := (paths_mono t c (Nat.le_max_left m n)).length_le
    rw [zero] at le
    exact h (List.eq_nil_of_length_eq_zero (Nat.eq_zero_of_le_zero le))
  · intro h
    exact ⟨n, fun dead => h (List.eq_nil_of_length_eq_zero (by
        rw [← ok n (by omega), dead]
        rfl))⟩

/-- One result for the actual ordered builder rows and the iterator.
    The pre-pruning traces name the surviving shifts and reductions.
    The lists agree pointwise. Each optimized trace is obtained by
    deleting only forced reductions, keeping all shifts in place. -/
def Route.Compiled (r : Route) (p : Encoding.Payload) (raw : Array Encoding.State) : Prop :=
  ∃ m rows, Encoding.logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
    ∀ branch tokens c, initial p.source branch tokens = some c → ∃ n k,
      let original := control p.source raw
      let compact := control p.source r.folded
      let results := paths compact n c
      let parser := machine p.source rows
      (Succeeds original c ↔ results ≠ []) ∧
      (Succeeds parser c ↔ results ≠ []) ∧
      (∀ d ≥ k, Paired (r.hidden p.source raw c.input) (paths original d c) results ∧
        (paths original d c).length = results.length) ∧
      ∀ w, Agrees results (observe parser w c) ∧
        (∀ chunks : List (List Nat), chunks.flatten = c.input →
          Agrees results (Chunks.observe parser w c chunks)) ∧
        Chunks.Online parser w c

theorem Route.compiled {r : Route} {p : Encoding.Payload} {raw : Array Encoding.State}
    (sim : r.Realized p) (orderOK : Ordered p)
    (early : Simulates (control p.source raw) (control p.source r.folded) (letters p.source)
      (r.hidden p.source raw)) : r.Compiled p raw := by
  have initial := sim
  obtain ⟨m₀, h₀, rows₀, _⟩ := initial
  refine ⟨m₀, (reference m₀), h₀, rows₀, ?_⟩
  intro branch tokens c initialOK
  obtain ⟨m, rows, n, built, decoded, stable, answers⟩ := Route.ordered sim orderOK initialOK
  obtain ⟨m', built', referenceOK, full⟩ := sim
  rw [built] at built'
  cases built'
  rw [referenceOK] at decoded
  cases decoded
  rw [built] at h₀
  cases h₀
  have alphabet := framed initialOK
  have root : c = ⟨[(0, 0)], c.input, []⟩ := by
    unfold initial at initialOK
    split at initialOK
    case isFalse =>
      contradiction
    cases initialOK
    rfl
  obtain ⟨k, bound⟩ := early.stable alphabet (n := n) (by
      rw [← root]
      exact stable)
  rw [← root] at bound
  have counts := fun d le => (bound d le).length
  have exactPaths := full c.input alphabet
  rw [← root] at exactPaths
  exact ⟨n, k, succeeds_stable counts,
    succeeds_stable (n := n) (fun d le => by rw [← exactPaths d, stable d le]),
    fun d le => ⟨bound d le, counts d le⟩, answers⟩

end RustyLR.DFS
