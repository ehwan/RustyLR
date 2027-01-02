import RustyLR.TablePath
import RustyLR.Suffix

/-! Connect action occurrences in a resolved table to the ordered list
    enumerated by DFS. Equal traces in two sibling slots still count twice.
    The unfolded depth is arbitrary, independent of the progress witness. -/
namespace RustyLR.Suffix
open Encoding

namespace Multiplicity
variable {m : Source} {q k : Nat}

-- A positive count requires a path. A count greater than one requires
-- two distinct paths. No deduplication of the DFS results is permitted.
private structure Count (P : List Site → Prop) (n : Nat) : Prop where
  one : 0 < n → ∃ p, P p
  two : 1 < n → ∃ p r, P p ∧ P r ∧ p ≠ r

private theorem zero (P : List Site → Prop) : Count P 0 := ⟨by simp, by simp⟩

private theorem extend {P Q : List Site → Prop} {n : Nat} (a : Site)
    (c : Count P n) (step : ∀ p, P p → Q (a :: p)) :
    Count (fun p => Q p ∧ p.head? = some a) n := by
  constructor
  · intro pos
    obtain ⟨p, h⟩ := c.one pos
    exact ⟨(a :: p), step p h, rfl⟩
  · intro many
    obtain ⟨p, r, h, j, ne⟩ := c.two many
    exact ⟨(a :: p), (a :: r), ⟨step p h, rfl⟩, ⟨step r j, rfl⟩, fun e => ne (List.cons.inj e).2⟩

private theorem siblings {P : List Site → Prop} {t : Site → List DFS.Trace} {ls : List Site}
    (distinct : ls.Nodup) (count : ∀ a ∈ ls, Count (fun p => P p ∧ p.head? = some a) (t a).length) :
    Count (fun p => P p ∧ ∃ a ∈ ls, p.head? = some a) (ls.flatMap t).length := by
  induction ls with
  | nil =>
    apply zero
  | cons a tail ih =>
    obtain ⟨fresh, dis⟩ := List.nodup_cons.mp distinct
    have x := count a List.mem_cons_self
    have y := ih dis (fun b hb => count b (List.mem_cons_of_mem a hb))
    simp only [List.flatMap_cons, List.length_append]
    have left : ∀ p, P p ∧ p.head? = some a → P p ∧ ∃ b ∈ a :: tail, p.head? = some b :=
      fun _ h => ⟨h.1, a, List.mem_cons_self, h.2⟩
    have right : ∀ p, P p ∧ (∃ b ∈ tail, p.head? = some b) → P p ∧ ∃ b ∈ a :: tail, p.head? = some b := by
      rintro p ⟨hp, b, hb, e⟩
      exact ⟨hp, b, List.mem_cons_of_mem a hb, e⟩
    constructor
    · intro pos
      by_cases h : 0 < (t a).length
      · obtain ⟨_, hp⟩ := x.one h
        exact ⟨_, left _ hp⟩
      · obtain ⟨_, hp⟩ := y.one (by omega)
        exact ⟨_, right _ hp⟩
    · intro many
      by_cases h : 1 < (t a).length
      · obtain ⟨_, _, hp, hr, ne⟩ := x.two h
        exact ⟨_, _, left _ hp, left _ hr, ne⟩
      by_cases h' : 1 < (tail.flatMap t).length
      · obtain ⟨_, _, hp, hr, ne⟩ := y.two h'
        exact ⟨_, _, right _ hp, right _ hr, ne⟩
      obtain ⟨p, hp⟩ := x.one (by omega)
      obtain ⟨r, hr⟩ := y.one (by omega)
      refine ⟨p, r, left p hp, right r hr, ?_⟩
      intro e
      subst r
      obtain ⟨b, hb, j⟩ := hr.2
      cases Option.some.inj (hp.2.symm.trans j)
      exact fresh hb

private def move (m : Source) (a : Site) : DFS.Move :=
  match op m a with
  | .shift .. => .shift
  | .reduce i => .reduce i

private def slots (m : Source) (q k : Nat) (cell : DFS.Cell) : List Site :=
  let cs := (sites m q).filter (fun a => token m a == DFS.symbol m k)
  if cell.plan.first then cs
  else
    let (sh, rs) := cs.partition (fun a => move m a == .shift)
    rs ++ sh

private def fits (m : Source) (q k : Nat) (cell : DFS.Cell) (a : Site) : Bool :=
  (sites m q).contains a && token m a == DFS.symbol m k &&
    match op m a with
    | .reduce _ => true
    | .shift d f => cell.edge == some ⟨(d, 0), f⟩

-- The DFS preference bit may move the shift past all reductions.
-- Validate the entire ordered cell, including repeated rule numbers.
def aligned (m : Source) : Bool :=
  let t := DFS.control m m.states
  (List.range m.states.size).all fun q =>
    (List.range (DFS.letters m)).all fun k =>
      let cell := t.lookup (q, 0) k
      let cs := slots m q k cell
      decide cs.Nodup && cs.map (move m) == DFS.order cell.plan && cs.all (fits m q k cell)

private abbrev here (m : Source) (q k : Nat) := (DFS.control m m.states).lookup (q, 0) k

private theorem aligned_at (ok : aligned m = true) (valid : k < DFS.letters m) :
    ∃ cs : List Site, cs.Nodup ∧ cs.map (move m) = DFS.order (here m q k).plan ∧
      ∀ a ∈ cs, fits m q k (here m q k) a = true := by
  by_cases h : q < m.states.size
  · have good := List.all_eq_true.mp (List.all_eq_true.mp ok q (List.mem_range.mpr h)) k
      (List.mem_range.mpr valid)
    simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, List.all_eq_true] at good
    exact ⟨_, good.1.1, good.1.2, good.2⟩
  · have no : m.states[q]? = none := by
      exact getElem?_neg m.states q h
    refine ⟨[], by simp, ?_, by simp⟩
    have empty : (default : State) = ⟨#[], #[], #[], #[], none⟩ := by
      exact rfl
    simp [here, DFS.control, Lookahead.ordinary, Lookahead.machine, Lookahead.Model.ids,
      Lookahead.enabled, Lookahead.Model.shift, no, empty, DFS.order]

private inductive Word (m : Source) : List Nat → Prop
  | last {k : Nat} : k < DFS.letters m → DFS.symbol m k = eof → Word m [k]
  | more {k i : Nat} {ks : List Nat} :
      k < DFS.letters m → DFS.symbol m k ≠ eof → Word m (i :: ks) → Word m (k :: i :: ks)

private def Runs (m : Source) (q : Nat) (xs : List Nat) (k : Nat) (ks : List Nat)
    (p : List Site) : Prop :=
  ∃ a rest, p = a :: rest ∧ a ∈ sites m q ∧ token m a = DFS.symbol m k ∧
    Run m a xs (ks.map (DFS.symbol m)) rest

private def config (q : Nat) (xs input : List Nat) (hist : DFS.Trace) : DFS.Config :=
  ⟨(q :: xs).map (·, 0), input, hist⟩

private theorem blocked (t : DFS.Machine) (n : Nat) (ks : List Nat) :
    DFS.paths t n ⟨[], ks, []⟩ = [] := by
  cases n
  all_goals simp [DFS.paths, DFS.accepted, DFS.moves, DFS.order]

private theorem done (t : DFS.Machine) (n : Nat) (ys : List DFS.Position) (h : DFS.Trace) :
    (DFS.paths t n ⟨ys, [], h⟩).length ≤ 1 := by
  cases n
  all_goals cases ys
  all_goals simp [DFS.paths, DFS.accepted, DFS.moves, DFS.order]

private theorem reduced {i : Nat} {xs input : List Nat} {hist : DFS.Trace} {c : DFS.Config}
    (step : DFS.transition (DFS.control m m.states) (config q xs (k :: input) hist)
      (.reduce i) = some c) (a : Site) (atRow : a.1 = q) :
    ∃ d ys, reduce m a i xs = some (d, ys) ∧ c = config d ys (k :: input) (.reduce i :: hist) := by
  let t := DFS.control m m.states
  have rules : t.rule i = m.rules[i]? := by
    exact rfl
  have gotos : t.goto = go m := by
    exact rfl
  change DFS.transition t (config q xs (k :: input) hist) (DFS.Move.reduce i) = _ at step
  cases hr : m.rules[i]? with
  | none =>
    simp [DFS.transition, config, rules, hr] at step
  | some r =>
    obtain ⟨lhs, n⟩ := r
    have mapped : List.drop n ((q, 0) :: xs.map (·, 0)) = ((q :: xs).drop n).map (·, 0) := by
      rw [List.map_drop, List.map_cons]
    cases pop : (q :: xs).drop n with
    | nil =>
      simp [DFS.transition, config, rules, hr, mapped, pop] at step
    | cons base ys =>
      cases hg : go m base lhs with
      | none =>
        simp [DFS.transition, config, rules, hr, mapped, pop, gotos, hg] at step
      | some d =>
        refine ⟨d, base :: ys, by simp [reduce, rule, hr, atRow, pop, hg], ?_⟩
        simpa [DFS.transition, config, rules, hr, mapped, pop, gotos, hg] using step.symm

private theorem shifted {d : Nat} {xs input : List Nat} {hist : DFS.Trace} {c : DFS.Config}
    {f : Option Nat} (step : DFS.transition (DFS.control m m.states) (config q xs (k :: input) hist)
      .shift = some c) (edge : (here m q k).edge = some ⟨(d, 0), f⟩) :
    ∃ ys, shiftStack d f (q :: xs) = d :: ys ∧ c = config d ys input (.shift :: hist) := by
  unfold here at edge
  cases f with
  | none =>
    exact ⟨q :: xs, rfl, by simpa [DFS.transition, config, edge] using step.symm⟩
  | some n =>
    have mapped : List.drop n ((q, 0) :: xs.map (·, 0)) = ((q :: xs).drop n).map (·, 0) := by
      rw [List.map_drop, List.map_cons]
    cases pop : (q :: xs).drop n with
    | nil =>
      simp [DFS.transition, config, edge, mapped, pop, -List.head?_drop, guard] at step
      contradiction
    | cons base ys =>
      by_cases eq : base = d
      · subst base
        refine ⟨ys, pop, ?_⟩
        simpa [DFS.transition, config, edge, mapped, pop, -List.head?_drop, guard] using step.symm
      · simp [DFS.transition, config, edge, mapped, pop, -List.head?_drop, guard, eq] at step
        contradiction

private theorem count {xs ks : List Nat} {hist : DFS.Trace} (ok : aligned m = true)
    (input : Word m (k :: ks)) (n : Nat) :
    Count (Runs m q xs k ks)
      (DFS.paths (DFS.control m m.states) n (config q xs (k :: ks) hist)).length := by
  induction n generalizing q xs k ks hist with
  | zero =>
    exact zero (Runs m q xs k ks)
  | succ n ih =>
    have valid : k < DFS.letters m := by
      cases input
      all_goals assumption
    obtain ⟨cs, dis, eq, items⟩ := aligned_at (q := q) ok valid
    let t := DFS.control m m.states
    let c := config q xs (k :: ks) hist
    let result := fun a => DFS.paths t n (DFS.child t c (move m a))
    have countStep : ∀ a ∈ cs, Count (fun p => Runs m q xs k ks p ∧ p.head? = some a)
        (result a).length := by
      intro a ha
      have good := items a ha
      simp only [fits, Bool.and_eq_true, List.contains_iff_mem, beq_iff_eq] at good
      obtain ⟨⟨pos, tok⟩, moveOK⟩ := good
      have row : a.1 = q := by
        obtain ⟨_, _, rfl⟩ := List.mem_map.mp pos
        rfl
      dsimp only [result, DFS.child]
      cases h : DFS.transition t c (move m a) with
      | none =>
        rw [Option.getD_none, blocked]
        apply zero
      | some next =>
        rw [Option.getD_some]
        cases act : op m a with
        | reduce i =>
          simp only [move, act] at h
          obtain ⟨d, ys, step, rfl⟩ := reduced h a row
          apply extend a (ih (q := d) (xs := ys) input)
          rintro _ ⟨b, path, rfl, pb, tb, run⟩
          exact ⟨a, (b :: path), rfl, pos, tok, .pop act step pb (tb.trans tok.symm) run⟩
        | shift d f =>
          simp only [move, act] at h
          simp only [act, beq_iff_eq] at moveOK
          obtain ⟨ys, stack, rfl⟩ := shifted h moveOK
          cases input with
          | last _ atEnd =>
            refine ⟨fun _ => ⟨[a], ⟨a, [], rfl, pos, tok, .finish act (tok.trans atEnd)⟩, rfl⟩, ?_⟩
            intro many
            exact (Nat.not_lt_of_ge (done t n _ (DFS.Move.shift :: hist)) many).elim
          | more _ before tail =>
            apply extend a (ih (q := d) (xs := ys) tail)
            rintro _ ⟨b, path, rfl, pb, tb, run⟩
            refine ⟨a, (b :: path), rfl, pos, tok, ?_⟩
            rw [List.map_cons, ← tb]
            rw [← row] at stack
            exact .shift act (fun e => before (tok.symm.trans e)) stack pb run
    have total := siblings dis countStep
    have split : DFS.paths t (n + 1) c = cs.flatMap result := by
      rw [DFS.paths, ite_eq_right (by simp [c, config, DFS.accepted])]
      change (DFS.order (here m q k).plan).flatMap _ = _
      rw [← eq, List.flatMap_map]
    rw [split]
    constructor
    · intro pos
      obtain ⟨p, h, _⟩ := total.one pos
      exact ⟨p, h⟩
    · intro many
      obtain ⟨p, r, ⟨hp, _⟩, ⟨hr, _⟩, ne⟩ := total.two many
      exact ⟨p, r, hp, hr, ne⟩


private theorem framed {s : Nat} {xs : List Nat} (start : s < m.starts)
    (valid : ∀ x ∈ xs, x < m.terminals) :
    Word m ((m.terminals + 2 + s) :: (xs ++ [m.terminals + 1])) ∧
    DFS.symbol m (m.terminals + 2 + s) = (3, s) ∧
    (xs ++ [m.terminals + 1]).map (DFS.symbol m) = xs.map (0, ·) ++ [eof] := by
  have finish : DFS.symbol m (m.terminals + 1) = eof := by
    simp [DFS.symbol, eof]
  have entry : DFS.symbol m (m.terminals + 2 + s) = (3, s) := by
    simp [DFS.symbol, show ¬m.terminals + 2 + s < m.terminals by omega,
      show m.terminals + 2 + s ≠ m.terminals by omega, show m.terminals + 2 + s ≠ m.terminals + 1 by omega]
  refine ⟨?_, entry, ?_⟩
  · suffices ∀ z, z < DFS.letters m → DFS.symbol m z ≠ eof →
        Word m (z :: (xs ++ [m.terminals + 1])) from
      this (m.terminals + 2 + s) (by
          unfold DFS.letters
          omega) (by simp [entry, eof])
    induction xs with
    | nil =>
      intro z lt h
      exact .more lt h (.last (by
          unfold DFS.letters
          omega) finish)
    | cons x xs ih =>
      intro z lt h
      have hx := valid x List.mem_cons_self
      exact .more lt h (ih (fun i hi => valid i (List.mem_cons_of_mem x hi)) x
        (by
            unfold DFS.letters
            omega) (by simp [DFS.symbol, hx, eof]))
  · rw [List.map_append, List.map_singleton, finish]
    congr 1
    exact List.map_congr_left (fun x hx => by simp [DFS.symbol, valid x hx])

/-- Each successful occurrence of a decoded search induces a slot path.
    In particular, two copies of an equal trace cannot collapse to one. -/
theorem bound {s : Nat} {xs : List Nat} {c : DFS.Config} (ok : aligned m = true) (unique : Unique m)
    (init : DFS.initial m s xs = some c) (n : Nat) :
    (DFS.paths (DFS.control m m.states) n c).length ≤ 1 := by
  unfold DFS.initial at init
  split at init
  case isFalse =>
    contradiction
  rename_i valid
  obtain rfl := Option.some.inj init
  simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at valid
  obtain ⟨wf, entry, word⟩ := framed valid.1 valid.2
  have b := count (q := 0) (xs := []) (hist := []) ok wf n
  apply Nat.le_of_not_gt
  intro many
  obtain ⟨p, r, h, j, ne⟩ := b.two many
  simp only [Runs, entry, word] at h j
  exact ne (unique (s := s) (w := xs) h j)

end Multiplicity

/-- The bound holds directly on the decoded paths at every depth.
    It holds in particular for the eventual result, including all
    completed prefix requests and every legal chunking of the input. -/
def AtMostOne (p : Payload) : Prop :=
  ∃ m rows, logical p = .ok m ∧ DFS.decodeProgram p m = .ok rows ∧
    ∀ s xs c, DFS.initial p.source s xs = some c →
      let parser := DFS.machine p.source rows
      (∀ n, (DFS.paths parser n c).length ≤ 1) ∧
      ∃ results : List DFS.Trace, results.length ≤ 1 ∧
        (∃ k, ∀ n ≥ k, DFS.paths parser n c = results) ∧
        ∀ w, DFS.Agrees results (DFS.observe parser w c) ∧
          ∀ chunks : List (List Nat), chunks.flatten = c.input →
            DFS.Agrees results (DFS.Chunks.observe parser w c chunks)

def folded (p : Payload) (r : DFS.Route) : Source := {p.source with states := r.folded}

theorem atMostOne {p : Payload} {r : DFS.Route} (sim : r.Realized p) (order : DFS.Ordered p)
    (align : Multiplicity.aligned (folded p r) = true) (unique : Unique (folded p r)) :
    AtMostOne p := by
  obtain ⟨m, table, program, corr⟩ := sim
  obtain ⟨l, rows, logical, _, decoded, ordered⟩ := order
  rw [table] at logical
  cases logical
  rw [program] at decoded
  cases decoded
  refine ⟨m, (DFS.reference m), table, program, ?_⟩
  intro s xs c init
  have bound : ∀ n, (DFS.paths (DFS.machine p.source (DFS.reference m)) n c).length ≤ 1 := by
    intro n
    have count_bound := Multiplicity.bound align unique (s := s) (xs := xs) (c := c) init n
    have domain := DFS.framed init
    unfold DFS.initial at init
    split at init
    case isFalse =>
      contradiction
    obtain rfl := Option.some.inj init
    rw [← corr _ domain]
    exact count_bound
  obtain ⟨n, _, stable, answers⟩ := ordered s xs c init
  exact ⟨bound, _, bound n, ⟨n, stable⟩, fun w => ⟨(answers w).1, (answers w).2.1⟩⟩

end RustyLR.Suffix
