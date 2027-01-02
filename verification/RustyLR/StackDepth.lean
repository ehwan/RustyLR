import RustyLR.DFSTables
import Std.Data.HashSet.Lemmas

/-! Logical stack depth of one DFS path. The progress proof allows zero
    edge weights and changes the measure on a shift. Only the fresh suffix
    above the previous height must follow strictly decreasing top ranks. -/
namespace RustyLR.DFS

structure StackDepth where
  fixed : Nat
  perToken : Nat
  deriving Lean.ToJson, DecidableEq, Repr

def StackDepth.bound (d : StackDepth) (tokens : Nat) := d.fixed + tokens * d.perToken

def StackDepth.fits (d : StackDepth) (tokens frames : Nat) : Bool := d.bound tokens ≤ frames

theorem StackDepth.fits_sound {d : StackDepth} {tokens frames n : Nat}
    (ok : d.fits tokens frames = true) (le : n ≤ tokens) : d.bound n ≤ frames := by
  -- Only the variable part of the bound depends on the input length.
  have budget : d.bound tokens ≤ frames := by
    exact of_decide_eq_true ok
  have growth_le := Nat.mul_le_mul_right d.perToken le
  unfold StackDepth.bound at budget ⊢
  omega

/-- Every finite prefix, including failures and branches skipped by a preview. -/
inductive Prefix (t : Machine) (root : Config) : Config → Prop
  | start : Prefix t root root
  | next {c : Config} {mv : Move} :
      Prefix t root c → mv ∈ order (moves t c) → Prefix t root (child t c mv)

/-- The active job and each saved cursor own a pre-choice configuration.
    This gives an individual bound, independent of how many jobs are saved. -/
def Job.config : Job → Config
  | .visit c | .choose c _ => c

private def Pending (t : Machine) (root : Config) (j : Job) : Prop :=
  Prefix t root j.config ∧ match j with
    | .visit _ => True
    | .choose c cursor => ∀ m ∈ expose cursor, m ∈ order (moves t c)

private theorem pending_tick {t : Machine} {w : Window} {root : Config} {j : Job}
    (h : Pending t root j) :
    ∀ k ∈ (tick t w j).2, Pending t root k := by
  cases j with
  | visit c =>
    simp only [tick]
    split
    · simp
    · simp only [List.forall_mem_singleton]
      exact ⟨h.1, by simp [enter_order]⟩
  | choose c cursor =>
    rcases cursor with _ | ⟨m, s⟩
    · simp [tick]
    have next : Prefix t root (child t c m) := by
      exact .next h.1 (h.2 m (by simp [expose]))
    have rest : Pending t root (.choose c (resume s)) := by
      refine ⟨h.1, ?_⟩
      intro k mem
      rw [resume_order] at mem
      exact h.2 k (by simp [expose, mem])
    simp only [tick]
    split
    all_goals simp [rest, show Pending t root (.visit (child t c m)) from ⟨next, trivial⟩]

theorem Runs.job_prefix {t : Machine} {w : Window} {root : Config} {traces : List Trace}
    {jobs : List Job} (run : Runs t w [.visit root] traces jobs) :
    ∀ j ∈ jobs, Prefix t root j.config := by
  -- Each step preserves the saved prefixes below the current job.
  have preserved {js : List Job} {xs : List Trace} {after : List Job} (steps : Runs t w js xs after)
      (ok : ∀ j ∈ js, Pending t root j) : ∀ j ∈ after, Pending t root j := by
    induction steps with
    | stop =>
      exact ok
    | step j js _ ih =>
      apply ih
      rw [List.forall_mem_append]
      constructor
      · exact pending_tick (ok j List.mem_cons_self)
      · intro k mem
        exact ok k (List.mem_cons_of_mem j mem)

  -- The initial job owns the empty path from the root.
  have initial : ∀ j ∈ [Job.visit root], Pending t root j := by
    rw [List.forall_mem_singleton]
    exact ⟨.start, trivial⟩
  intro j mem
  exact (preserved run initial j mem).1

namespace Ranking
open Std

-- Only an empty reduction can start a new level. Replacing one or more
-- fresh frames inherits the exposed level's original mark.
private abbrev Index := HashMap Nat (HashSet Nat)

private def eligible (r : Ranking) (t : Table) (e : Entry) :=
  e.cell.plan.rules.any (fun id => (t.rule id).any (fun p => p.2 == 0)) && r.active e.src

private def add (r : Ranking) (t : Table) (idx : Index) (e : Entry) : Index :=
  if eligible r t e then
    -- Release the old set before inserting. A get followed by insert
    -- would copy the set on every distinct rank for one lookahead.
    idx.alter e.term fun old => some ((old.getD ∅).insert (r.top e.term e.src))
  else idx

private def index (r : Ranking) (t : Table) : Index := t.entries.foldl (add r t) ∅

private def levels (r : Ranking) (t : Table) (a : Nat) :=
  ((index r t).getD a ∅).toList

variable {r : Ranking} {t : Table} {a cap : Nat}

private theorem recorded {e : Entry} (live : eligible r t e = true) (mem : e ∈ t.entries) :
    r.top e.term e.src ∈ levels r t e.term := by
  simp only [levels, HashSet.mem_toList, index, ← Array.foldl_toList]
  have aux (es : List Entry) (idx : Index)
      (seen : e ∈ es ∨ r.top e.term e.src ∈ idx.getD e.term ∅) :
      r.top e.term e.src ∈ (es.foldl (add r t) idx).getD e.term ∅ := by
    induction es generalizing idx with
    | nil =>
      simpa using seen
    | cons hd tail ih =>
      apply ih
      rcases seen with here | prev
      · rcases List.mem_cons.mp here with rfl | later
        · right
          simp [add, live, HashMap.getD_eq_getD_getElem?]
        · exact .inl later
      · right
        unfold add
        split
        · rw [HashMap.getD_eq_getD_getElem?, HashMap.getElem?_alter]
          rw [HashMap.getD_eq_getD_getElem?] at prev
          split
          · rename_i same
            rw [eq_of_beq same]
            exact HashSet.mem_insert.mpr (.inr prev)
          · exact prev
        · exact prev
  exact aux t.entries.toList ∅ (.inl (Array.mem_def.mp mem))

private def Marked (r : Ranking) (t : Table) (a : Nat) (q : Position) :=
  r.top a q ∈ levels r t a

private theorem enabled_mark {q : Position} {qs : List Position} {id lhs : Nat}
    (valid : r.Valid (q :: qs)) (h : Move.reduce id ∈ order (t.lookup q a).plan)
    (empty : t.rule id = some (lhs, 0)) : Marked r t a q := by
  apply recorded (e := ⟨q, a, t.lookup q a⟩) _ (Table.entry_of_move h)
  exact Bool.and_eq_true_iff.mpr
    ⟨List.any_eq_true.mpr ⟨id, reduce_member h, by simp [empty]⟩, valid_active valid⟩

private def count (xs : List Nat) (n : Nat) := (xs.filter (· ≤ n)).length

private theorem count_lt {x y : Nat} {xs : List Nat} (mem : y ∈ xs) (lt : x < y) :
    count xs x < count xs y := by
  have mono (ys : List Nat) : count ys x ≤ count ys y := by
    induction ys with
    | nil =>
      exact Nat.le_refl (count [] x)
    | cons z ys ih =>
      simp only [count, List.filter_cons, decide_eq_true_eq] at ih ⊢
      split
      all_goals split
      all_goals try simp only [List.length_cons]
      all_goals omega
  induction xs with
  | nil =>
    contradiction
  | cons z ys ih =>
    rcases List.mem_cons.mp mem with rfl | rest
    · have le := mono ys
      simp [count, Nat.not_le_of_lt lt] at le ⊢
      omega
    · have counted_tail := ih rest
      simp only [count, List.filter_cons, decide_eq_true_eq] at counted_tail ⊢
      split
      all_goals split
      all_goals try simp only [List.length_cons]
      all_goals omega

private inductive Fits (r : Ranking) (t : Table) (a cap : Nat) : List Position → Prop
  | old {s : List Position} : s.length ≤ cap → Fits r t a cap s
  | more {q b : Position} {ys : List Position} : Fits r t a cap (b :: ys) → Marked r t a b →
      r.top a q + r.edge a b q < r.top a b → Fits r t a cap (q :: b :: ys)

private theorem Fits.bound {s : List Position} (fit : Fits r t a cap s) :
    s.length ≤ cap + (levels r t a).length := by
  have aux : s.length + count (levels r t a) (r.top a (s.headD (0, 0)))
      ≤ cap + (levels r t a).length := by
    induction fit with
    | old h =>
      exact Nat.add_le_add h (List.length_filter_le ..)
    | @more q b ys _ mark lt ih =>
      have fewer_marks := count_lt mark (show r.top a q < r.top a b by omega)
      simp only [List.length_cons, List.headD_cons] at ih ⊢
      omega
  omega

-- Telescoping over a suffix of surviving pushes pays for a replacement.
private theorem Fits.expose {q : Position} {xs : List Position} {n : Nat} {b : Position}
    {ys : List Position} (fit : Fits r t a cap (q :: xs))
    (top : n = 0 → Marked r t a q) (drop : (q :: xs).drop n = b :: ys) :
    (b :: ys).length < cap ∨ (Fits r t a cap (b :: ys) ∧ Marked r t a b ∧
      r.top a q + r.weight a (q :: xs) ≤ r.top a b + r.weight a (b :: ys)) := by
  induction n generalizing q xs with
  | zero =>
    simp only [List.drop_zero, List.cons.injEq] at drop
    obtain ⟨rfl, rfl⟩ := drop
    exact .inr ⟨fit, top rfl, Nat.le_refl (r.top a q + r.weight a (q :: xs))⟩
  | succ n ih =>
    cases fit with
    | old le =>
      have eq := congrArg List.length drop
      simp only [List.length_cons, List.length_drop] at le eq ⊢
      left
      omega
    | more prev h lt =>
      rcases ih prev (fun _ => h) drop with low | ⟨base, le, ge⟩
      · exact .inl low
      · exact .inr ⟨base, le, by
          rw [weight]
          omega⟩

/-- Reserve one shift plus the lookahead-specific number of distinct
    marks for every remaining class, even on a path that ends in failure.
    Unlike the ordinary input bound, this also covers explicit error probes. -/
def cost (r : Ranking) (t : Table) : List Nat → Nat
  | [] => 0
  | a :: rest => (levels r t a).length + 1 + cost r t rest

private def Ready (r : Ranking) (t : Table) (cap : Nat) (c : Config) : Prop :=
  match c.input with
  | [] => c.stack.length ≤ cap
  | a :: _ => Fits r t a cap c.stack

private theorem Ready.old {c : Config} (le : c.stack.length ≤ cap) : Ready r t cap c := by
  unfold Ready
  split
  · exact le
  · exact .old le

private theorem Ready.bound {c : Config} (h : Ready r t cap c) :
    c.stack.length ≤ cap + cost r t c.input := by
  unfold Ready at h
  split at h
  · exact Nat.le_trans h (Nat.le_add_right ..)
  · rename_i a as eq
    have stack_bound := h.bound
    rw [eq, cost]
    omega

theorem path_bound (ok : r.checks t = true) {root : Config} (valid : r.Valid root.stack)
    {c : Config} (p : Prefix t.machine root c) :
    c.stack.length ≤ root.stack.length + cost r t root.input := by
  have aux : r.Valid c.stack ∧ ∃ cap, cap + cost r t c.input =
      root.stack.length + cost r t root.input ∧ Ready r t cap c := by
    induction p with
    | start =>
      exact ⟨valid, root.stack.length, rfl, .old (Nat.le_refl root.stack.length)⟩
    | @next s mv _ enabled ih =>
      obtain ⟨existsStep, safe, lt⟩ := step ok ih.1 enabled
      refine ⟨safe, ?_⟩
      rcases s with ⟨_ | ⟨q, qs⟩, _ | ⟨a, as⟩, h⟩
      · simp [moves, order] at enabled
      · simp [moves, order] at enabled
      · simp [moves, order] at enabled
      obtain ⟨vs, cap, eq, fit⟩ := ih
      change Fits r t a cap (q :: qs) at fit
      rw [← eq]
      cases mv with
      | shift =>
        refine ⟨cap + (levels r t a).length + 1, ?_⟩
        have le := fit.bound
        simp only [List.length_cons] at le
        cases he : (t.lookup q a).edge with
        | none =>
          simp [transition, Table.machine, he] at existsStep
        | some e =>
          cases ha : e.append with
          | none =>
            simp [child, transition, Table.machine, he, ha, cost, Nat.add_assoc]
            apply Ready.old
            simpa [Nat.add_assoc] using Nat.succ_le_succ le
          | some n =>
            by_cases same : ((q :: qs).drop n).head? = some e.target
            · simp [child, transition, Table.machine, he, ha, cost, guard, same,
                -List.head?_drop, Nat.add_assoc]
              apply Ready.old
              simp only [List.length_drop, List.length_cons]
              omega
            · simp [transition, Table.machine, he, ha, guard, same, -List.head?_drop] at existsStep
              contradiction
      | reduce id =>
        refine ⟨cap, ?_⟩
        simp only [child, transition, Table.machine, measure] at lt existsStep ⊢
        cases hr : t.rule id with
        | none =>
          simp [hr] at existsStep
        | some pair =>
          obtain ⟨lhs, n⟩ := pair
          cases hd : (q :: qs).drop n with
          | nil =>
            simp [hr, hd] at existsStep
          | cons b bs =>
            obtain ⟨b, _ | offset⟩ := b
            case succ =>
              simp [hr, hd] at existsStep
            cases hg : t.goto b lhs with
            | none =>
              simp [hr, hd, hg] at existsStep
            | some d =>
              simp [hr, hd, hg, Ready] at lt ⊢
              have mark (zero : n = 0) := enabled_mark (t := t) (a := a) (id := id)
                (lhs := lhs) (q := q) (qs := qs) vs enabled (zero ▸ hr)
              rcases fit.expose mark hd with low | ⟨prev, le, ge⟩
              · exact .old low
              · refine .more prev le ?_
                cases lt with
                | left _ _ h =>
                  omega
                | right _ h =>
                  rw [weight] at h
                  omega
  obtain ⟨_, _, eq, h⟩ := aux
  exact eq ▸ h.bound

private def peak (idx : Index) (keep : Nat → Bool) :=
  idx.toList.foldl (fun n (a, xs) => if keep a then max n xs.size else n) 0

private theorem peak_ge (idx : Index) {keep : Nat → Bool} (yes : keep a = true) :
    (idx.getD a ∅).size ≤ peak idx keep := by
  rw [HashMap.getD_eq_getD_getElem?]
  cases h : idx[a]? with
  | none =>
    simp
  | some xs =>
    have aux (es : List (Nat × HashSet Nat)) (n : Nat) (seen : (a, xs) ∈ es ∨ xs.size ≤ n) :
        xs.size ≤ es.foldl (fun k (b, ys) => if keep b then max k ys.size else k) n := by
      induction es generalizing n with
      | nil =>
        simpa using seen
      | cons e tail ih =>
        apply ih
        rcases seen with mem | le
        · rcases List.mem_cons.mp mem with rfl | rest
          · right
            simp [yes, Nat.le_max_right]
          · exact .inl rest
        · right
          cases e
          dsimp
          split
          all_goals omega
    exact aux (HashMap.toList idx) 0 (.inl (HashMap.mem_toList_iff_getElem?_eq_some.mpr h))

/-- One bottom frame, virtual start and EOF, plus a budget per ordinary
    class. The error class cannot occur in an initial input. -/
def stackDepth (r : Ranking) (t : Table) (terms : Nat) : StackDepth :=
  let idx := index r t
  ⟨3 + (idx.getD (terms + 1) ∅).size + peak idx (· ≥ terms + 2),
   1 + peak idx (· < terms)⟩

/-- Unit reductions, including cycles in a table considered in isolation,
    need no extra frames. This formula does not certify progress. -/
theorem stackDepth_no_empty (r : Ranking) (t : Table) (terms : Nat)
    (positive : ∀ e ∈ t.entries, r.active e.src = true →
      ∀ id ∈ e.cell.plan.rules, ∀ lhs, t.rule id ≠ some (lhs, 0)) :
    r.stackDepth t terms = ⟨3, 1⟩ := by
  have empty : index r t = ∅ := by
    unfold index
    rw [← Array.foldl_toList]
    have aux (es : List Entry) (sub : ∀ e ∈ es, e ∈ t.entries) :
        es.foldl (add r t) ∅ = ∅ := by
      induction es with
      | nil =>
        rfl
      | cons e rest ih =>
        rw [List.foldl_cons, add]
        split
        · rename_i eligible
          obtain ⟨someRule, live⟩ := Bool.and_eq_true_iff.mp eligible
          obtain ⟨id, mem, rule⟩ := List.any_eq_true.mp someRule
          cases hr : t.rule id with
          | none =>
            simp [hr] at rule
          | some pair =>
            obtain ⟨lhs, n⟩ := pair
            simp [hr] at rule
            exact (positive e (sub e (by simp)) live id mem lhs (rule ▸ hr)).elim
        · exact ih (fun x hx => sub x (List.mem_cons_of_mem e hx))
    exact aux t.entries.toList (fun _ h => Array.mem_def.mpr h)
  simp [stackDepth, empty, peak]

theorem initial_bound {s : Encoding.Source} {rows : Program}
    (ok : r.checks (table s rows) = true) {branch : Nat} {tokens : List Nat} {root c : Config}
    (start : initial s branch tokens = some root)
    (path : Prefix (machine s rows) root c) :
    c.stack.length ≤ (r.stackDepth (table s rows) s.terminals).bound tokens.length := by
  let t := table s rows
  let idx := index r t
  let rate := 1 + peak idx (· < s.terminals)
  have tail (xs : List Nat) (good : xs.all (· < s.terminals) = true) :
      cost r t (xs ++ [s.terminals + 1]) ≤ xs.length * rate +
        (idx.getD (s.terminals + 1) ∅).size + 1 := by
    induction xs with
    | nil =>
      simp [cost, levels, idx]
    | cons a rest ih =>
      obtain ⟨yes, more⟩ := Bool.and_eq_true_iff.mp good
      have tail_bound := ih more
      have le := peak_ge idx (a := a) (keep := (· < s.terminals)) yes
      simp only [List.cons_append, cost, levels, HashSet.length_toList, List.length_cons, Nat.succ_mul]
      dsimp only [rate, idx] at tail_bound le ⊢
      omega
  unfold initial at start
  split at start
  · rename_i inputs
    obtain rfl := Option.some.inj start
    have le := path_bound ok .root path
    have endLe := tail tokens (Bool.and_eq_true_iff.mp inputs).2
    have beginLe := peak_ge idx (a := s.terminals + 2 + branch)
      (keep := (· ≥ s.terminals + 2)) (by simp)
    simp only [List.length_cons, List.length_nil, cost, levels, HashSet.length_toList] at le
    dsimp only [StackDepth.bound, stackDepth, rate, idx, t] at endLe beginLe ⊢
    omega
  · contradiction

end Ranking

open Encoding

def depthReport (s : Source) (t : Table) (r : Ranking) := r.stackDepth t s.terminals

/-- Bound each logical stack in the decoded machine. This does not bound
    the number of saved alternatives, replay storage or the counted driver. -/
def Bounded (p : Payload) (d : StackDepth) : Prop :=
  ∃ m rows, logical p = .ok m ∧ verifyLayout p m = .ok () ∧ decodeProgram p m = .ok rows ∧
    ∀ branch tokens root c, initial p.source branch tokens = some root →
      Prefix (machine p.source rows) root c → c.stack.length ≤ d.bound tokens.length

theorem verified_depth {p : Payload} {d : StackDepth}
    (ok : verifyWith p (depthReport p.source) = .ok d) : Bounded p d := by
  obtain ⟨m, hm, hl, hc, _, r, checked, rfl⟩ := verifyWith_sound ok
  exact ⟨m, reference m, hm, hl, (check_sound hc).2.2.2,
    fun _ _ _ _ start path => Ranking.initial_bound checked start path⟩

theorem Bounded.jobs {p : Payload} {d : StackDepth} (h : Bounded p d)
    {n frames : Nat} (fits : d.fits n frames = true) :
    ∃ m rows, logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
    ∀ branch tokens root, initial p.source branch tokens = some root → tokens.length ≤ n →
    ∀ w traces jobs, Runs (machine p.source rows) w [.visit root] traces jobs →
      ∀ j ∈ jobs, j.config.stack.length ≤ frames := by
  obtain ⟨m, rows, hm, _, decode, bound⟩ := h
  refine ⟨m, rows, hm, decode, ?_⟩
  intro branch tokens root start le w traces jobs run j mem
  exact Nat.le_trans (bound branch tokens root j.config start (run.job_prefix j mem))
    (StackDepth.fits_sound fits le)

/-- At an incremental pause we may take just EOF as the remaining input,
    so the budget can use the number of ordinary tokens received so far. -/
theorem Bounded.suspended {p : Payload} {d : StackDepth} (h : Bounded p d)
    {n frames : Nat} (fits : d.fits n frames = true) :
    ∃ m rows, logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
    ∀ branch tokens root, initial p.source branch tokens = some root → tokens.length ≤ n →
    ∀ w (parts : List (List Nat)) later fuel spent paused,
      parts.flatten ++ later = root.input →
      Chunks.suspend (machine p.source rows) w fuel [.visit {root with input := []}] parts =
        some (spent, paused) →
      ∀ j ∈ paused, j.config.stack.length ≤ frames := by
  obtain ⟨m, rows, hm, decode, jobs⟩ := h.jobs fits
  refine ⟨m, rows, hm, decode, ?_⟩
  intro branch tokens root start le w parts later fuel spent paused framed ok j mem
  obtain ⟨traces, run⟩ := Chunks.suspend_runs ok later
  simp only [framed, List.map_cons, List.map_nil, Chunks.extend, Chunks.feed, List.nil_append] at run
  have bounds := jobs branch tokens root start le (fun _ => 0) traces
    (paused.map (Chunks.extend later)) run
  have bound := bounds (Chunks.extend later j) (List.mem_map_of_mem mem)
  cases j
  all_goals exact bound

end RustyLR.DFS
