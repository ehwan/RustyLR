import RustyLR.Tables
import Std.Data.HashSet.Lemmas
import Std.Data.HashMap.Lemmas

/-! Verify lookahead extension on the unmerged stack graph. The ordinary
    table verifier then verifies an exact quotient of these extended rows.
    No path is allowed to shift after the first newly enabled reduction. -/
namespace RustyLR.Lookahead

open Encoding

-- The parent index used by the dead-path verifier must include every
-- frame that the DFS machine can push, including frames reached by goto.
private abbrev Parents := Std.HashMap Nat (List Nat)

private def arcs (rows : Array State) : List (Nat × Nat) :=
  (List.range rows.size).flatMap fun q =>
    let r := rows[q]?.getD default
    r.shifts.toList.map (fun e => (q, e.dst)) ++ r.gotos.toList.map (fun e => (q, e.dst))

private def addParent (p : Parents) (edge : Nat × Nat) : Parents :=
  p.insert edge.2 (edge.1 :: p.getD edge.2 [])

private def incoming (rows : Array State) : Parents :=
  (arcs rows).foldl addParent ∅

private theorem indexed {q d : Nat} (xs : List (Nat × Nat)) (p : Parents)
    (h : (q, d) ∈ xs ∨ q ∈ p.getD d []) :
    q ∈ (xs.foldl addParent p).getD d [] := by
  induction xs generalizing p with
  | nil =>
    simpa using h
  | cons e xs ih =>
    apply ih
    rcases h with here | prior
    · rcases List.mem_cons.mp here with rfl | later
      · right
        simp [addParent]
      · exact .inl later
    · right
      by_cases hit : e.2 = d
      · simp [addParent, hit, prior]
      · simp [addParent, Std.HashMap.getD_insert, hit, prior]

structure Model where
  before : Array State
  rows : Array State
  parents : Parents
  complete : parents = incoming rows
  rules : Array (Nat × Nat)
  witness : Array (Option Symbol)

/-- The same stack model also represents the unmodified tables on
    either side of an ordinary optimization pass. -/
def ordinary (rules : Array (Nat × Nat)) (rows : Array State) : Model :=
  ⟨rows, rows, incoming rows, rfl, rules, #[]⟩

def Model.pred (m : Model) (q : Nat) := m.parents.getD q []
def Model.meta (m : Model) (id : Nat) := m.rules[id]?.getD (0, 0)
def Model.go (m : Model) (b lhs : Nat) : Option Nat := do
  let row ← m.rows[b]?
  return (← row.gotos.find? (·.nt == lhs)).dst

theorem Model.pred_shift {m : Model} {q : Nat} {e : Shift}
    (present : e ∈ (m.rows[q]?.getD default).shifts) : q ∈ m.pred e.dst := by
  have lt : q < m.rows.size := by
    apply Classical.byContradiction
    intro bad
    rw [Array.getElem?_eq_none (by omega)] at present
    change e ∈ (#[] : Array Shift) at present
    simp at present
  rw [Model.pred, m.complete]
  exact indexed (arcs m.rows) ∅ (.inl (List.mem_flatMap.mpr ⟨q, List.mem_range.mpr lt,
    List.mem_append.mpr (.inl (List.mem_map.mpr ⟨e, by simpa using present, rfl⟩))⟩))

theorem Model.pred_goto {m : Model} {q nt z : Nat}
    (go : m.go q nt = some z) : q ∈ m.pred z := by
  unfold Model.go at go
  cases row : m.rows[q]? with
  | none =>
    simp [row] at go
  | some r =>
    cases edge : r.gotos.find? (·.nt == nt) with
    | none =>
      simp [row, edge] at go
    | some e =>
      simp [row, edge] at go
      obtain rfl := go
      rw [Model.pred, m.complete]
      apply indexed (arcs m.rows) ∅ ∘ Or.inl
      refine List.mem_flatMap.mpr ⟨q, List.mem_range.mpr (Array.getElem?_eq_some_iff.mp row).choose, ?_⟩
      rw [row, Option.getD_some]
      exact List.mem_append.mpr (.inr (List.mem_map.mpr
        ⟨e, by simpa using Array.mem_of_find?_eq_some edge, rfl⟩))

def Model.shift (m : Model) (q : Nat) (t : Symbol) : Bool :=
  (m.rows[q]?.getD default).shifts.any (·.term == t)

def enabled (row : State) (t : Symbol) : List Nat :=
  row.reductions.toList.flatMap fun d => if d.term == t then d.rules.toList else []

def Model.ids (m : Model) (q : Nat) (t : Symbol) :=
  enabled (m.rows[q]?.getD default) t

def Model.old (m : Model) (q : Nat) (t : Symbol) :=
  enabled (m.before[q]?.getD default) t

structure Seed where
  src : Nat
  term : Symbol
  rule : Nat
  witness : Option Symbol
  deriving Inhabited

def entries (rows : Array State) : List (Nat × Symbol × Nat) :=
  (List.range rows.size).flatMap fun i =>
    (rows[i]?.getD default).reductions.toList.flatMap fun d =>
      d.rules.toList.map fun id => (i, d.term, id)

def changes (m : Model) : List Seed :=
  (entries m.rows).filterMap fun (i, t, id) =>
    if (m.old i t).contains id then none
    else some ⟨i, t, id, m.witness[i]?.join⟩

def retained (m : Model) : Bool :=
  ((entries m.before).all fun (i, t, _) => m.old i t == m.ids i t) &&
  ((entries m.rows).all fun (i, t, _) => !m.shift i t || m.old i t == m.ids i t)

-- Remember one actual frame below the new top. The witness, when present,
-- exposes the same nonterminals to a query in the unextended table.
structure Node where
  base : Nat
  top : Nat
  term : Symbol
  witness : Option Symbol
  deriving DecidableEq, Hashable, Inhabited

abbrev Set := Std.HashSet Node

def layer (m : Model) : Nat → List Nat → List Nat
  | 0, xs => xs
  | k + 1, xs => layer m k (xs.flatMap m.pred).eraseDups

def safePop (m : Model) : Nat → List Nat → Bool
  | 0, _ => true
  | k + 1, xs => xs.all (fun q => !(m.pred q).isEmpty) &&
      safePop m k (xs.flatMap m.pred).eraseDups

def targets (m : Model) (q k lhs : Nat) (t : Symbol) (w : Option Symbol) : List Node :=
  (layer m k [q]).map fun b => ⟨b, (m.go b lhs).getD 0, t, w⟩

def valid (m : Model) (q k lhs : Nat) : Bool :=
  safePop m k [q] && (layer m k [q]).all (fun b => (m.go b lhs).isSome)

def Seed.next (s : Seed) (m : Model) : List Node :=
  let rule := m.meta s.rule
  targets m s.src rule.2 rule.1 s.term s.witness

def Node.retain (n : Node) (m : Model) (id : Nat) :=
  n.witness.filter (fun t => (enabled (m.before[n.top]?.getD default) t).contains id)

def Node.next (n : Node) (m : Model) (id : Nat) : List Node :=
  let rule := m.meta id
  targets m n.base (rule.2 - 1) rule.1 n.term (n.retain m id)

def seedOk (m : Model) (dead : Set) (s : Seed) : Bool :=
  let rule := m.meta s.rule
  valid m s.src rule.2 rule.1 && (s.next m).all dead.contains

def nodeOk (m : Model) (dead : Set) (n : Node) : Bool :=
  let ids := m.ids n.top n.term
  !m.shift n.top n.term &&
    (n.witness.isSome || (m.rows[n.top]?.getD default).gotos.isEmpty) &&
    ids.length <= 1 && ids.all fun id =>
      let rule := m.meta id
      rule.2 != 0 && valid m n.base (rule.2 - 1) rule.1 &&
        (n.next m id).all dead.contains

def closed (m : Model) (seeds : List Seed) (dead : Set) :=
  seeds.all (seedOk m dead) && dead.toList.all (nodeOk m dead)

/-- A nonempty follow-up reduction pops the known top before traversing
    the remaining predecessor edges. The initial rule may be empty. -/
inductive Pop (m : Model) : Nat → Nat → List Nat → Nat → List Nat → Prop
  | zero (q : Nat) (xs : List Nat) : Pop m 0 q xs q xs
  | step {k p q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} :
      p ∈ m.pred q → Pop m k p xs b ys →
      Pop m (k + 1) q (p :: xs) b ys

inductive Plan (m : Model) (extended : Bool) (t : Symbol) (atShift : List Nat) :
    Nat → List Nat → List Nat → Prop
  | shift {q : Nat} {xs : List Nat} :
      m.shift q t = true → q :: xs = atShift → Plan m extended t atShift q xs []
  | reduce {q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} {id z : Nat} {trace : List Nat} :
      id ∈ (if extended then m.ids q t else m.old q t) →
      Pop m (m.meta id).2 q xs b ys → m.go b (m.meta id).1 = some z →
      Plan m extended t atShift z (b :: ys) trace → Plan m extended t atShift q xs (id :: trace)

variable {m : Model} {dead : Set} {seeds : List Seed}

theorem Pop.mem {k q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} (p : Pop m k q xs b ys)
    {qs : List Nat} (h : q ∈ qs) : b ∈ layer m k qs := by
  induction p generalizing qs with
  | zero =>
    exact h
  | step edge _ ih =>
    exact ih (List.mem_eraseDups.mpr (List.mem_flatMap.mpr ⟨_, h, edge⟩))

theorem Pop.target {k q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} {z lhs : Nat}
    {t : Symbol} {w : Option Symbol} (p : Pop m k q xs b ys)
    (go : m.go b lhs = some z) : (⟨b, z, t, w⟩ : Node) ∈ targets m q k lhs t w := by
  exact List.mem_map.mpr ⟨b, p.mem (by simp), by simp [go]⟩

private theorem step_mem {n : Node} {id : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} {z : Nat}
    (check : nodeOk m dead n = true) (present : id ∈ m.ids n.top n.term)
    (pop : Pop m (m.meta id).2 n.top (n.base :: xs) b ys)
    (go : m.go b (m.meta id).1 = some z) :
    (⟨b, z, n.term, n.retain m id⟩ : Node) ∈ dead := by
  have step := List.all_eq_true.mp (Bool.and_eq_true_iff.mp check).2 id present
  have nonempty : (m.meta id).2 ≠ 0 := by
    simpa using (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp step).1).1
  have shorter : Pop m ((m.meta id).2 - 1) n.base xs b ys := by
    generalize width : (m.meta id).2 = k at pop nonempty ⊢
    cases pop with
    | zero =>
      contradiction
    | step _ p =>
      exact p
  exact Std.HashSet.contains_iff_mem.mp (List.all_eq_true.mp
    (Bool.and_eq_true_iff.mp step).2 _ (shorter.target go))

theorem blocked (ok : closed m seeds dead = true) {n : Node} {xs trace atShift : List Nat}
    (h : n ∈ dead) (path : Plan m true n.term atShift n.top (n.base :: xs) trace) : False := by
  induction trace generalizing n xs with
  | nil =>
    have check := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 n (Std.HashSet.mem_toList.mpr h)
    cases path with
    | shift sh _ =>
      simp [nodeOk, sh] at check
  | cons id rest ih =>
    have check := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 n (Std.HashSet.mem_toList.mpr h)
    cases path with
    | @reduce _ _ b ys _ z _ present pop go tail =>
      have mem := step_mem check present pop go
      exact ih mem tail

/-- Successful closure validation rules out every added first step,
    independently of the stack depth or the length of the suffix. -/
theorem no_added_plan (ok : closed m seeds dead = true) {s : Seed}
    (h : s ∈ seeds) {xs trace atShift : List Nat}
    (path : Plan m true s.term atShift s.src xs (s.rule :: trace)) : False := by
  have seed := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).1 s h
  cases path with
  | @reduce _ _ b ys _ z _ _ pop go tail =>
    have mem : (⟨b, z, s.term, s.witness⟩ : Node) ∈ dead :=
      Std.HashSet.contains_iff_mem.mp (List.all_eq_true.mp
        (Bool.and_eq_true_iff.mp seed).2 _ (pop.target go))
    exact blocked ok mem tail

theorem entry {rows : Array State} {q : Nat} {t : Symbol} {id : Nat}
    (h : id ∈ enabled (rows[q]?.getD default) t) : (q, t, id) ∈ entries rows := by
  have lt : q < rows.size := by
    apply Classical.byContradiction
    intro bad
    rw [Array.getElem?_eq_none (by omega)] at h
    exact (List.not_mem_nil h)
  obtain ⟨d, mem, yes⟩ := List.mem_flatMap.mp h
  split at yes
  · rename_i eq
    exact List.mem_flatMap.mpr ⟨q, List.mem_range.mpr lt, List.mem_flatMap.mpr
      ⟨d, mem, List.mem_map.mpr ⟨id, yes, by simp [eq_of_beq eq]⟩⟩⟩
  · contradiction

-- Both plans and reports look up the same witness for a new reduction.
private theorem added_seed {q : Nat} {t : Symbol} {id : Nat}
    (present : id ∈ m.ids q t) (added : id ∉ m.old q t) :
    (⟨q, t, id, m.witness[q]?.join⟩ : Seed) ∈ changes m := by
  apply List.mem_filterMap.mpr
  exists (q, t, id)
  constructor
  · exact entry present
  · simp [added]

theorem oldCell (keep : retained m = true) {q : Nat} {t : Symbol} {id : Nat} (h : id ∈ m.old q t) :
    m.old q t = m.ids q t :=
  eq_of_beq (List.all_eq_true.mp (Bool.and_eq_true_iff.mp keep).1
    (q, t, id) (entry (rows := m.before) h))

/-- Even a repeated alternative has the same position in every live
    cell. Shift preferences and edges are fixed in the shared model. -/
theorem same_choices (keep : retained m = true) {t : Symbol} {atShift : List Nat} {q : Nat}
    {xs trace : List Nat}
    (path : Plan m false t atShift q xs trace) : m.old q t = m.ids q t := by
  cases path with
  | reduce present _ _ _ =>
    exact oldCell keep present
  | shift sh _ =>
    cases old : m.old q t with
    | cons id _ =>
      exact old.symm.trans (oldCell keep (id := id) (by simp [old]))
    | nil =>
      cases new : m.ids q t with
      | nil =>
        rfl
      | cons id _ =>
        have h : id ∈ m.ids q t := by
          simp [new]
        have kept := List.all_eq_true.mp (Bool.and_eq_true_iff.mp keep).2 (q, t, id)
          (entry (rows := m.rows) h)
        simp [sh, old, new] at kept

/-- Ordered cells and all edges are compared separately. The only
    admitted difference, extra lookaheads on a fixed rule, preserves
    the complete reduction sequence of every plan reaching a shift. -/
theorem same_plans (ok : closed m (changes m) dead = true) (keep : retained m = true)
    (t : Symbol) (atShift : List Nat) (q : Nat) (xs trace : List Nat) :
    Plan m false t atShift q xs trace ↔ Plan m true t atShift q xs trace := by
  constructor
  · intro path
    induction path with
    | shift sh landed =>
      exact .shift sh landed
    | reduce present pop go _ ih =>
      refine .reduce ?_ pop go ih
      rw [← oldCell keep present]
      exact present
  · intro path
    induction path with
    | shift sh landed =>
      exact .shift sh landed
    | @reduce src _ _ _ id _ _ present pop go tail ih =>
      by_cases old : id ∈ m.old src t
      · exact .reduce old pop go ih
      · have mem := added_seed present old
        exact (no_added_plan ok mem (.reduce present pop go tail)).elim

-- Ordinary shifts and initial folds push one state. An append keeps
-- the existing list frame after dropping its intervening separators.
def afterShift (e : Shift) (stack next : List Nat) : Prop :=
  match e.append with
  | some extra => next = stack.drop extra ∧ next.head? = some e.dst
  | none => next = e.dst :: stack

/-- Each token carries the exact reduction sequence before its shift.
    Inputs can include the virtual start and EOF. States are still
    labelled with their original IDs, before quotienting. -/
def Run (m : Model) (extended : Bool) :
    List (Symbol × List Nat) → List Nat → List Nat → Prop
  | [], stack, final => stack = final
  | _ :: _, [], _ => False
  | (t, trace) :: rest, q :: xs, final =>
    ∃ p ys e next,
      Plan m extended t (p :: ys) q xs trace ∧
      e ∈ (m.rows[p]?.getD default).shifts ∧ e.term = t ∧
      afterShift e (p :: ys) next ∧ Run m extended rest next final

theorem same_runs (ok : closed m (changes m) dead = true) (keep : retained m = true)
    (input : List (Symbol × List Nat)) (stack final : List Nat) :
    Run m false input stack final ↔ Run m true input stack final := by
  induction input generalizing stack with
  | nil =>
    rfl
  | cons step _ ih =>
    cases step
    cases stack with
    | nil =>
      rfl
    | cons =>
      simp only [Run, same_plans ok keep, ih]

/-- Public expected-symbol queries collect each goto exposed along any
    finite reduction prefix, including prefixes that cannot reach a shift.
    The witness may use a different lookahead from the same initial stack. -/
def Model.offers (m : Model) (q nt : Nat) : Bool :=
  let gotos := (m.rows[q]?.getD default).gotos
  !gotos.isEmpty && gotos.any (·.nt == nt)

inductive Report (m : Model) (extended : Bool) (t : Symbol) (nt : Nat) :
    Nat → List Nat → List Nat → Prop
  | here {q : Nat} {xs : List Nat} : m.offers q nt = true → Report m extended t nt q xs []
  | step {q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat} {id z : Nat} {trace : List Nat} :
      id ∈ (if extended then m.ids q t else m.old q t) →
      Pop m (m.meta id).2 q xs b ys → m.go b (m.meta id).1 = some z →
      Report m extended t nt z (b :: ys) trace → Report m extended t nt q xs (id :: trace)

def queryOk (m : Model) : Bool :=
  (m.rows.all fun row => row.gotos.all fun e => (m.witness[e.dst]?.join).isNone) &&
  (changes m).all fun s => s.witness.all fun u => (m.old s.src u).contains s.rule

private theorem no_restart (ok : queryOk m = true) {b nt z : Nat}
    (go : m.go b nt = some z) : m.witness[z]?.join = none := by
  unfold Model.go at go
  cases row : m.rows[b]? with
  | none =>
    simp [row] at go
  | some a =>
    cases edge : a.gotos.find? (·.nt == nt) with
    | none =>
      simp [row, edge] at go
    | some e =>
      simp [row, edge] at go
      have check := Array.all_eq_true_iff_forall_mem.mp (Bool.and_eq_true_iff.mp ok).1 a
        (Array.mem_of_getElem? row)
      have valid := Array.all_eq_true_iff_forall_mem.mp check e (Array.mem_of_find?_eq_some edge)
      simpa [go] using valid

private theorem report_dead (ok : closed m seeds dead = true)
    {nt : Nat} {n : Node} {xs trace : List Nat} (h : n ∈ dead)
    (path : Report m true n.term nt n.top (n.base :: xs) trace) :
    ∃ u, n.witness = some u ∧ Report m false u nt n.top (n.base :: xs) trace := by
  induction trace generalizing n xs with
  | nil =>
    have check := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 n (Std.HashSet.mem_toList.mpr h)
    cases path with
    | here offer =>
      have used := (Bool.and_eq_true_iff.mp offer).1
      cases w : n.witness with
      | none =>
        simp only [Bool.not_eq_true'] at used
        simp [nodeOk, w, used] at check
      | some u =>
        exact ⟨u, rfl, .here offer⟩
  | cons id rest ih =>
    have check := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 n (Std.HashSet.mem_toList.mpr h)
    cases path with
    | @step _ _ b ys _ z _ present pop go tail =>
      have mem := step_mem check present pop go
      obtain ⟨u, w, report⟩ := ih mem tail
      change n.retain m id = some u at w
      simp only [Node.retain, Option.filter_eq_some_iff] at w
      exact ⟨u, w.1, .step (List.contains_iff_mem.mp w.2) pop go report⟩

private theorem report_original (ok : closed m (changes m) dead = true) (query : queryOk m = true)
    {t : Symbol} {nt q : Nat} {xs trace : List Nat} (path : Report m true t nt q xs trace) :
    Report m false t nt q xs trace ∨
      ∃ u, m.witness[q]?.join = some u ∧ Report m false u nt q xs trace := by
  induction path with
  | here offer =>
    exact .inl (.here offer)
  | @step src stack _ _ id _ _ present pop go tail ih =>
    by_cases old : id ∈ m.old src t
    · rcases ih with report | ⟨_, w, _⟩
      · exact .inl (.step old pop go report)
      · simp [no_restart query go] at w
    · let s : Seed := ⟨src, t, id, m.witness[src]?.join⟩
      have mem : s ∈ changes m := added_seed present old
      have seed := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).1 s mem
      have next : (⟨_, _, s.term, s.witness⟩ : Node) ∈ dead :=
        Std.HashSet.contains_iff_mem.mp (List.all_eq_true.mp
          (Bool.and_eq_true_iff.mp seed).2 _ (pop.target go))
      obtain ⟨u, w, report⟩ := report_dead ok next tail
      change s.witness = some u at w
      have valid := List.all_eq_true.mp (Bool.and_eq_true_iff.mp query).2 s mem
      rw [w] at valid
      exact .inr ⟨u, w, .step (List.contains_iff_mem.mp valid) pop go report⟩

theorem same_reports (ok : closed m (changes m) dead = true) (keep : retained m = true)
    (query : queryOk m = true) (q : Nat) (xs : List Nat) (nt : Nat) (trace : List Nat) :
    (∃ t, Report m false t nt q xs trace) ↔ (∃ t, Report m true t nt q xs trace) := by
  constructor
  · rintro ⟨t, path⟩
    refine ⟨t, ?_⟩
    induction path with
    | here offer =>
      exact .here offer
    | step present pop go _ ih =>
      refine .step ?_ pop go ih
      rw [← oldCell keep present]
      exact present
  · rintro ⟨t, path⟩
    rcases report_original ok query path with orig | ⟨u, _, orig⟩
    · exact ⟨t, orig⟩
    · exact ⟨u, orig⟩

-- A unit step cannot change the exposed base. A run as long as the
-- table repeats a top and therefore never consumes this lookahead.
private def unitsEnd (m : Model) (n : Node) : Bool := Id.run do
  let mut q := n.top
  for _ in [:m.rows.size] do
    let [id] := m.ids q n.term | return true
    let (lhs, 1) := m.meta id | return true
    let some dst := m.go n.base lhs | return false
    q := dst
  return false

-- This search only proposes a finite invariant. The verifier below
-- revalidates every seed and successor, including joins and cycles.
private def discover (m : Model) (seeds : List Seed) : Except String Set := do
  let mut dead : Set := {}
  let mut todo := #[]
  for s in seeds do
    for n in s.next m do
      unless dead.contains n do
        dead := dead.insert n
        todo := todo.push n
  for i in [:m.rows.size * m.rows.size * (seeds.length + 1) * 2 + 1] do
    if i >= todo.size then break
    let n := todo[i]!
    unless unitsEnd m n do throw "lookahead merge unit cycle"
    for id in m.ids n.top n.term do
      for dst in n.next m id do
        unless dead.contains dst do
          dead := dead.insert dst
          todo := todo.push dst
  return dead

-- A preview follows shifts starting with the token of an unresolved
-- conflict. Avoid changing the first miss on that path.
private def previewed (rows : Array State) : Array Bool := Id.run do
  let mut terms : Std.HashSet Symbol := {}
  for r in rows do
    for d in r.reductions do
      if d.rules.size > 1 || r.shifts.any (·.term == d.term) then
        terms := terms.insert d.term
  let mut seen := Array.replicate rows.size false
  let mut todo := #[]
  for r in rows do
    for e in r.shifts do
      if terms.contains e.term && !seen[e.dst]! then
        seen := seen.set! e.dst true
        todo := todo.push e.dst
  for i in [:rows.size] do
    if i >= todo.size then break
    for e in rows[todo[i]!]!.shifts do
      unless seen[e.dst]! do
        seen := seen.set! e.dst true
        todo := todo.push e.dst
  return seen

private def uniform (r : State) (id : Nat) : Bool :=
  r.reductions.all fun d =>
    (d.term.1 == 0 || d.term == (2, 0)) && d.rules == #[id] && !d.first &&
    !(r.shifts.any (·.term == d.term))

private def project (w : Tables.Witness) : Except String (Array State) := do
  unless w.pass == "Merge" && w.output.size < w.input.size &&
      w.input.size == w.image.size do throw "invalid lookahead merge domain"
  -- Pull back the proposed decisions while keeping all original edges.
  let mut rows := #[]
  for a in w.input, pos in w.image do
    let some (j, 0) := pos | throw "invalid lookahead merge map"
    let some b := w.output[j]? | throw "invalid lookahead merge destination"
    rows := rows.push { a with reductions := b.reductions }
  return rows

private def checkExtension (rules : Array (Nat × Nat)) (w : Tables.Witness)
    (rows : Array State) : Except String (Array (Option Symbol)) := do
  let guarded := previewed w.input
  let mut gotoTarget := Array.replicate rows.size false
  for a in w.input do
    for e in a.gotos do gotoTarget := gotoTarget.set! e.dst true
  let mut witnesses := Array.replicate rows.size none
  for a in w.input, b in rows, i in [:rows.size] do
    if a.reductions == b.reductions then continue
    let some first := a.reductions[0]? | throw "new reduction in empty row"
    let #[id] := first.rules | throw "changed competing reductions"
    unless !guarded[i]! && id < rules.size && uniform a id && uniform b id &&
        a.reductions.all (fun d => b.reductions.contains d) &&
        (b.reductions.toList.map (·.term)).eraseDups.length == b.reductions.size do
      throw s!"lookahead merge changed an existing action at row {i}"
    -- A different lookahead might miss a preceding reduction.
    unless gotoTarget[i]! do witnesses := witnesses.set! i (some first.term)
  return witnesses

def prepare (rules : Array (Nat × Nat)) (w : Tables.Witness) :
    Except String Model := do
  let rows ← project w
  Tables.check { w with pass := "Minimize", input := rows }
  let witnesses ← checkExtension rules w rows
  return ⟨w.input, rows, incoming rows, rfl, rules, witnesses⟩

theorem quotient {rules : Array (Nat × Nat)} {w : Tables.Witness} {m : Model}
    (ok : prepare rules w = .ok m) :
    m.before = w.input ∧ m.rules = rules ∧
    Tables.check { w with pass := "Minimize", input := m.rows } = .ok () := by
  unfold prepare at ok
  cases hp : project w with
  | error e =>
    simp [hp, bind, Except.bind] at ok
  | ok rows =>
    cases ht : Tables.check { w with pass := "Minimize", input := rows } with
    | error e =>
      simp [hp, ht, bind, Except.bind] at ok
    | ok u =>
      cases hw : checkExtension rules w rows with
      | error e =>
        simp [hp, ht, hw, bind, Except.bind] at ok
      | ok ws =>
        simp only [hp, ht, hw, bind, Except.bind, pure, Except.pure, Except.ok.injEq] at ok
        subst m
        exact ⟨rfl, rfl, ht⟩

def check (rules : Array (Nat × Nat)) (w : Tables.Witness) : Except String Unit := do
  let m ← prepare rules w
  let seeds := changes m
  if seeds.isEmpty then throw "empty lookahead merge"
  let dead ← discover m seeds
  unless retained m && (closed m seeds dead && queryOk m) do throw "unproven lookahead merge"

/-- Conflicts and recovery are the only possible sources of existing
    terminal planning. Location and driver selection are Rust properties. -/
private def hasPlanner (rows : Array Encoding.State) : Bool :=
  rows.any fun row =>
    row.shifts.any (fun sh => sh.term == (1, 0)) ||
    row.reductions.any (fun d => d.rules.size > 1 || row.shifts.any (·.term == d.term))

/-- Check every new real-token reduction at both ends of the renaming.
    Different original callers can map to the same physical cell. -/
private def checkPositions (w compressed : Tables.Witness)
    (seeds cells : Array (Nat × Nat)) : Except String Unit := do
  let mut changed : Std.HashSet (Nat × Nat) := {}
  let mut marked : Std.HashSet (Nat × Nat) := {}
  for a in w.input, pos in w.image, i in [:w.input.size] do
    let some (j, 0) := pos | throw "invalid lookahead guard map"
    let some b := w.output[j]? | throw "invalid lookahead guard row"
    for d in b.reductions do
      if d.term.1 != 0 || a.reductions.contains d then continue
      let some (k, 0) := compressed.image[j]?.join | throw "lost guarded reduction"
      changed := changed.insert (i, d.term.2)
      marked := marked.insert (k, d.term.2)
  for seed in seeds do
    unless changed.contains seed do throw "invalid lookahead seed"
    changed := changed.erase seed
  unless changed.isEmpty do throw "missing lookahead seed"
  for cell in cells do
    unless marked.contains cell do throw "invalid lookahead guard"
    marked := marked.erase cell
  unless marked.isEmpty do throw "unguarded lookahead merge"

/-- EOF needs no additional planning. An unrelated conflict does not
    justify claiming that a merge widened real-token lookaheads. -/
def Planning (w compressed : Tables.Witness) (planned : Bool)
    (seeds cells : Array (Nat × Nat)) : Prop :=
  planned = !seeds.isEmpty ∧ planned = !cells.isEmpty ∧
    (planned = true → hasPlanner w.input = true ∧ hasPlanner compressed.output = true)

def checkGuards (w compressed : Tables.Witness) (planned : Bool)
    (seeds cells : Array (Nat × Nat)) : Except String Unit :=
  if planned && !(hasPlanner w.input && hasPlanner compressed.output) then
    .error "unexpected lookahead planning"
  else if planned == !seeds.isEmpty && planned == !cells.isEmpty then
    checkPositions w compressed seeds cells
  else if planned then .error "spurious lookahead planning"
  else .error "missing lookahead planning"

theorem guards_sound {w compressed : Tables.Witness} {planned : Bool}
    {seeds cells : Array (Nat × Nat)}
    (ok : checkGuards w compressed planned seeds cells = .ok ()) :
    Planning w compressed planned seeds cells := by
  unfold checkGuards at ok
  split at ok
  · contradiction
  rename_i drivers
  split at ok
  · rename_i flags
    simp only [Bool.and_eq_true, beq_iff_eq] at flags
    refine ⟨flags.1, flags.2, ?_⟩
    intro h
    simpa [h] using drivers
  · split at ok
    all_goals contradiction

theorem check_sound {rules : Array (Nat × Nat)} {w : Tables.Witness} (ok : check rules w = .ok ()) :
    ∃ model, prepare rules w = .ok model ∧
      (∀ t atShift q stack trace,
        Plan model false t atShift q stack trace → model.old q t = model.ids q t) ∧
      (∀ t atShift q stack trace,
        Plan model false t atShift q stack trace ↔ Plan model true t atShift q stack trace) ∧
      (∀ input stack final, Run model false input stack final ↔ Run model true input stack final) ∧
      (∀ q stack nt trace,
        (∃ t, Report model false t nt q stack trace) ↔
        (∃ t, Report model true t nt q stack trace)) ∧ retained model = true := by
  unfold check at ok
  cases h : prepare rules w with
  | error e =>
    simp [h, bind, Except.bind] at ok
  | ok model =>
    simp only [h, bind, Except.bind] at ok
    split at ok
    · contradiction
    cases d : discover model (changes model) with
    | error e =>
      simp [d] at ok
    | ok nodes =>
      simp only [d] at ok
      split at ok
      · rename_i yes
        have hchecks := Bool.and_eq_true_iff.mp yes
        have checked := Bool.and_eq_true_iff.mp hchecks.2
        exact ⟨model, rfl, fun _ _ _ _ _ => same_choices hchecks.1,
          same_plans checked.1 hchecks.1, same_runs checked.1 hchecks.1,
          same_reports checked.1 hchecks.1 checked.2, hchecks.1⟩
      · contradiction

/-- Recognition in the expanded syntax table, without semantic actions
    or recovery. Each run shifts one virtual start and one final EOF. -/
def Accepts (m : Model) (extended : Bool) (start : Nat) (word : List Nat) : Prop :=
  ∃ (input : List (Symbol × List Nat)) (final : List Nat),
    input.map Prod.fst = (3, start) :: (word.map (0, ·) ++ [(2, 0)]) ∧
    Run m extended input [0] final ∧ final ≠ []

theorem same_language {rules : Array (Nat × Nat)} {w : Tables.Witness}
    (ok : check rules w = .ok ()) :
    ∃ m, prepare rules w = .ok m ∧
      ∀ start word, Accepts m false start word ↔ Accepts m true start word := by
  obtain ⟨m, h, _, _, runs, _⟩ := check_sound ok
  refine ⟨m, h, fun start word => ?_⟩
  simp only [Accepts, runs]

end RustyLR.Lookahead
