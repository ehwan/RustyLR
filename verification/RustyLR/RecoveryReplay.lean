import RustyLR.Recovery

/-! The active result and the alternatives still parked at a token boundary.
    Forcing a tail resumes the older alternatives on their buffered input.
    A branch that stopped on that input never reaches the current scan. -/
namespace RustyLR.Recovery

open Encoding Lookahead

inductive Pending (α : Type) where
  | done
  | cutoff
  | next (head : α) (more : Unit → Pending α)

namespace Pending

def one (x : α) : Pending α := .next x (fun _ => .done)

def append (right : Unit → Pending α) : Pending α → Pending α
  | .done => right ()
  | .cutoff => .cutoff
  | .next x more => .next x (fun u => append right (more u))

def map (f : α → β) : Pending α → Pending β
  | .done => .done
  | .cutoff => .cutoff
  | .next x more => .next (f x) (fun u => map f (more u))

def schedule (f : α → Pending β) : List α → Pending β
  | [] => .done
  | x :: xs => (f x).append fun _ => schedule f xs

/-- Force all saved alternatives only for the comparison with the list model. -/
def drain : Pending α → Option (List α)
  | .done => some []
  | .cutoff => none
  | .next x more => (drain (more ())).map (x :: ·)

theorem drain_map (f : α → β) (xs : Pending α) :
    (xs.map f).drain = xs.drain.map (List.map f) := by
  induction xs with
  | done | cutoff =>
    rfl
  | next x more ih =>
    simp [drain, map, ih, Function.comp_def]

theorem drain_append (left : Pending α) (right : Unit → Pending α) :
    (left.append right).drain = do
      let xs ← left.drain
      let ys ← (right ()).drain
      return xs ++ ys := by
  induction left with
  | done =>
    cases h : (right ()).drain
    all_goals simp [append, drain, h]
  | cutoff =>
    rfl
  | next x more ih =>
    simp only [append, drain, ih]
    cases (more ()).drain
    all_goals cases (right ()).drain
    all_goals rfl

theorem drain_schedule (f : α → Pending β) (xs : List α) :
    (schedule f xs).drain = collect (fun x => (f x).drain) xs := by
  induction xs with
  | nil =>
    rfl
  | cons x xs ih =>
    simp only [schedule, drain_append, ih, collect]

def prepend (right : Unit → Pending α) : List α → Pending α
  | [] => right ()
  | x :: xs => .next x (fun _ => prepend right xs)

theorem drain_prepend (right : Unit → Pending α) (xs : List α) :
    (prepend right xs).drain = (right ()).drain.map (xs ++ ·) := by
  induction xs with
  | nil =>
    cases h : (right ()).drain
    all_goals simp [prepend, h]
  | cons x xs ih =>
    simp [prepend, drain, ih, Function.comp_def]

end Pending

/-- Only successful action sequences yield a successor. -/
def deliver (act : Execute) (t : Symbol) (move : Move) : Pending Route → Pending Outcome
  | .done => .done
  | .cutoff => .cutoff
  | .next r more => match act t r with
    | none => deliver act t move (more ())
    | some s => .next (move, s) (fun u => deliver act t move (more u))

theorem drain_deliver (act : Execute) (t : Symbol) (move : Move) (rs : Pending Route) :
    (deliver act t move rs).drain =
      rs.drain.map (fun xs => (xs.filterMap (act t)).map (move, ·)) := by
  induction rs with
  | done | cutoff =>
    rfl
  | next r more ih =>
    cases hr : act t r
    all_goals cases h : (more ()).drain
    all_goals simp [deliver, hr, Pending.drain, ih, h, List.filterMap]

/-- A suspended error action retains the original terminal. Retry once
    after the synthetic shift, with no path back into the ordinary gate. -/
def resumeError (p : Probe) (act : Execute) (t : Symbol) (path : Nat × Route) :
    Pending Outcome :=
  let (n, r) := path
  match act errorToken r with
  | none => .done
  | some s => match p t s with
    | none => .cutoff
    | some [] => .one (.discard n, s)
    | some rs => deliver act t (.retry n) (Pending.prepend (fun _ => .done) rs)

def candidate (p : Probe) (act : Execute) (t : Symbol) (s : Stack) : Pending Outcome :=
  match unwind p s with
  | none => .cutoff
  | some paths => Pending.schedule (resumeError p act t) paths

theorem drain_candidate (p : Probe) (act : Execute) (t : Symbol) (s : Stack) :
    (candidate p act t s).drain = recover p act t s := by
  unfold candidate recover
  cases unwind p s with
  | none =>
    rfl
  | some paths =>
    rw [Pending.drain_schedule]
    simp only [bind, Option.bind]
    apply congrArg (fun f => collect f paths)
    funext ⟨n, r⟩
    simp only [resumeError]
    cases act errorToken r with
    | none =>
      rfl
    | some next =>
      cases h : p t next with
      | none =>
        simp [retry, h, Pending.drain]
      | some rs =>
        cases rs
        all_goals simp [retry, h, Pending.one, Pending.drain, drain_deliver, Pending.drain_prepend]

/-- After the first viable plan the gate is closed, even if its action
    rejects. Buffered failures then drop out without contributing candidates. -/
def remaining (p : Probe) (t : Symbol) : Pending Stack → Pending Route
  | .done => .done
  | .cutoff => .cutoff
  | .next s more => match p t s with
    | none => .cutoff
    | some rs => Pending.prepend (fun _ => remaining p t (more ())) rs

theorem drain_remaining (p : Probe) (t : Symbol) (jobs : Pending Stack) :
    (remaining p t jobs).drain = jobs.drain >>= collect (p t) := by
  induction jobs with
  | done | cutoff =>
    rfl
  | next s more ih =>
    cases h : p t s
    all_goals cases k : (more ()).drain
    all_goals simp [remaining, h, Pending.drain_prepend, ih, k, Pending.drain, collect]
    rename_i ss
    cases collect (p t) ss
    all_goals rfl

/-- Search up to the first viable plan. Save the intact stacks in reverse
    order and present them in encounter order only on exhaustion. -/
def inspect (p : Probe) (enabled : Bool) (t : Symbol) (saved : List Stack) :
    Pending Stack → Decision (Pending Route)
  | .cutoff => .ordinary .cutoff
  | .done => if enabled && t.1 == 0 && !saved.isEmpty then .panic saved.reverse else .ordinary .done
  | .next s more => match p t s with
    | none => .ordinary .cutoff
    | some [] => inspect p enabled t (s :: saved) (more ())
    | some (r :: rs) =>
      .ordinary (.next r fun _ => Pending.prepend (fun _ => remaining p t (more ())) rs)

def observe : Decision (Pending Route) → Option (Decision (List Route))
  | .ordinary rs => rs.drain.map .ordinary
  | .panic ss => some (.panic ss)

private theorem observe_inspect (p : Probe) (enabled : Bool) (t : Symbol)
    (saved : List Stack) (jobs : Pending Stack) :
    observe (inspect p enabled t saved jobs) = do
      let ss ← jobs.drain
      let rs ← collect (p t) ss
      let all := saved.reverse ++ ss
      return if enabled && t.1 == 0 && !all.isEmpty && rs.isEmpty then
        .panic all else .ordinary rs := by
  induction jobs generalizing saved with
  | cutoff =>
    rfl
  | done =>
    simp [inspect, Pending.drain, collect]
    split
    all_goals rfl
  | next s more ih =>
    simp only [inspect, Pending.drain]
    cases h : p t s with
    | none =>
      cases (more ()).drain
      all_goals simp [observe, collect, h, Pending.drain]
    | some rs =>
      cases rs with
      | nil =>
        simp only [ih]
        cases (more ()).drain
        all_goals simp [collect, h, List.append_assoc]
      | cons r rs =>
        simp only [observe, Pending.drain, Pending.drain_prepend, drain_remaining]
        cases (more ()).drain with
        | none =>
          rfl
        | some ss =>
          cases tail : collect (p t) ss
          all_goals simp [collect, h, tail]

theorem inspect_eq (p : Probe) (enabled : Bool) (t : Symbol) (jobs : Pending Stack) :
    observe (inspect p enabled t [] jobs) = jobs.drain >>= choose p enabled t := by
  rw [observe_inspect]
  cases jobs.drain
  all_goals rfl

/-- Entry into recovery is observable even when every candidate will fail.
    The candidates are exactly the current stacks, with their multiplicity. -/
theorem panic_iff {p : Probe} {enabled : Bool} {t : Symbol} {jobs : Pending Stack}
    {ss : List Stack} :
    inspect p enabled t [] jobs = .panic ss ↔
      jobs.drain = some ss ∧ enabled = true ∧ t.1 = 0 ∧ ss ≠ [] ∧
        collect (p t) ss = some [] := by
  have detect (d : Decision (Pending Route)) : d = .panic ss ↔ observe d = some (.panic ss) := by
    cases d with
    | panic =>
      simp [observe]
    | ordinary rs =>
      cases h : rs.drain
      all_goals simp [observe, h]
  rw [detect, inspect_eq]
  cases jobs.drain with
  | none =>
    simp
  | some stacks =>
    by_cases eq : stacks = ss
    · subst stacks
      cases h : collect (p t) ss
      all_goals simp [choose, h, and_assoc]
    · cases h : collect (p t) stacks
      all_goals simp [choose, h, eq, Decision.test]

def scan (p : Probe) (act : Execute) (enabled : Bool) (t : Symbol)
    (jobs : Pending Stack) : Pending Outcome :=
  match inspect p enabled t [] jobs with
  | .ordinary rs => deliver act t .normal rs
  | .panic ss => Pending.schedule (candidate p act t) ss

theorem scan_success {p : Probe} {act : Execute} {t : Symbol} {s : Stack}
    {more : Unit → Pending Stack} {r : Route} {rs : List Route} {after : Stack}
    (plan : p t s = some (r :: rs)) (shift : act t r = some after) (enabled : Bool) :
    scan p act enabled t (.next s more) =
      .next (.normal, after) (fun _ => deliver act t .normal
        (Pending.prepend (fun _ => remaining p t (more ())) rs)) := by
  simp [scan, inspect, plan, deliver, shift]

theorem scan_eq (p : Probe) (act : Execute) (enabled : Bool) (t : Symbol)
    (jobs : Pending Stack) :
    (scan p act enabled t jobs).drain = jobs.drain >>= advance p act enabled t := by
  have gate := inspect_eq p enabled t jobs
  unfold scan
  cases d : inspect p enabled t [] jobs with
  | ordinary rs =>
    rw [drain_deliver]
    rw [d, observe] at gate
    cases j : jobs.drain
    all_goals cases r : rs.drain
    all_goals simp [j, r] at gate ⊢
    all_goals simp [advance, ← gate]
  | panic ss =>
    rw [d, observe] at gate
    cases j : jobs.drain
    all_goals simp [j] at gate ⊢
    simp [advance, ← gate, Pending.drain_schedule, drain_candidate]

/-- Each step consumes exactly one logical position. The next scan can only
    see a saved branch after it succeeded at every earlier position. -/
def replay (p : Probe) (act : Execute) (enabled : Bool) :
    List Symbol → Pending Outcome → Pending Outcome
  | [], jobs => jobs
  | t :: ts, jobs => replay p act enabled ts (scan p act enabled t (jobs.map Prod.snd))

def eager (p : Probe) (act : Execute) (enabled : Bool) :
    List Symbol → List Outcome → Option (List Outcome)
  | [], xs => some xs
  | t :: ts, xs => do
    let ys ← advance p act enabled t (xs.map Prod.snd)
    eager p act enabled ts ys

theorem replay_eq (p : Probe) (act : Execute) (enabled : Bool) (ts : List Symbol)
    (jobs : Pending Outcome) :
    (replay p act enabled ts jobs).drain = jobs.drain >>= eager p act enabled ts := by
  induction ts generalizing jobs with
  | nil =>
    cases h : jobs.drain
    all_goals simp [replay, eager, h]
  | cons t ts ih =>
    rw [replay, ih, scan_eq, Pending.drain_map]
    cases jobs.drain
    all_goals rfl

/-- At logical position word.length no index tags are assumed. Derive the
    current stacks by replaying the entire prefix from the virtual start.
    Even if recovery produces no result, its original candidates are fixed. -/
theorem prefix_panic_iff {m : Model} {word : List Nat} {wide : Bool} {fuel : Nat}
    {act : Execute} {enabled : Bool} {start : Nat} {t : Symbol} {current : List Outcome}
    {rs : List Route} {candidates : List Stack}
    (ran : eager (plans m wide fuel) act enabled ((3, start) :: word.map (0, ·))
      [(.normal, [0])] = some current)
    (probed : collect (plans m wide fuel t) (current.map Prod.snd) = some rs) :
    inspect (plans m wide fuel) enabled t []
      ((replay (plans m wide fuel) act enabled ((3, start) :: word.map (0, ·))
        (.one (.normal, [0]))).map Prod.snd) = .panic candidates ↔
      current.map Prod.snd = candidates ∧ enabled = true ∧ t.1 = 0 ∧ current ≠ [] ∧
        ∀ o ∈ current, NoAction m wide t o.2 := by
  rw [panic_iff, Pending.drain_map, replay_eq]
  simp [Pending.one, Pending.drain, ran]
  by_cases h : current.map Prod.snd = candidates
  · subst candidates
    simp [probed, empty_iff probed]
    intro _ _ _
    exact forall_comm
  · simp [h]

theorem Compatible.eager {p p' : Probe} (same : Compatible p p') (act : Execute)
    (enabled : Bool) (ts : List Symbol) (xs : List Outcome) :
    Agree (Recovery.eager p act enabled ts xs) (Recovery.eager p' act enabled ts xs) := by
  induction ts generalizing xs with
  | nil =>
    apply Agree.refl
  | cons t ts ih =>
    exact (same.advance act enabled t (List.map Prod.snd xs)).bind ih

/-- A checked merge preserves both the drained results after any prefix
    and the next decision, including the ordered candidates even if no
    recovery will succeed. Both probes must finish, but may use different
    bounds. The pure action oracle and original state IDs are shared. -/
theorem checked_replay {rules : Array (Nat × Nat)} {w : Tables.Witness}
    (ok : Lookahead.check rules w = .ok ()) :
    ∃ m, prepare rules w = .ok m ∧ ∀ k k' act enabled ts jobs,
      let a := replay (plans m false k) act enabled ts jobs
      let b := replay (plans m true k') act enabled ts jobs
      Agree a.drain b.drain ∧ ∀ t,
        Agree (observe (inspect (plans m false k) enabled t [] (a.map Prod.snd)))
          (observe (inspect (plans m true k') enabled t [] (b.map Prod.snd))) := by
  obtain ⟨m, prep, choices, same, _, _⟩ := Lookahead.check_sound ok
  refine ⟨m, prep, ?_⟩
  intro k k' act enabled ts jobs a b
  have compat := compatible_plans choices same k k'
  have results : Agree a.drain b.drain := by
    unfold a b
    rw [replay_eq, replay_eq]
    exact (Agree.refl jobs.drain).bind (compat.eager act enabled ts)
  refine ⟨results, fun t => ?_⟩
  rw [inspect_eq, inspect_eq, Pending.drain_map, Pending.drain_map]
  refine Agree.bind ?_ (compat.choose enabled t)
  intro x y hx hy
  obtain ⟨i, hi, rfl⟩ := Option.map_eq_some_iff.mp hx
  obtain ⟨j, hj, rfl⟩ := Option.map_eq_some_iff.mp hy
  rw [results i j hi hj]

end RustyLR.Recovery
