import RustyLR.DFS

/-! Incremental syntax search. Every saved job contains the suffix of
    tokens it has already received. When a job needs another token, make
    the next chunk visible to all jobs, including older checkpoints.
    Preview sees only received input. -/
namespace RustyLR.DFS.Chunks

def feed (xs : List Nat) (c : Config) := {c with input := c.input ++ xs}

def extend (xs : List Nat) : Job → Job
  | .visit c => .visit (feed xs c)
  | .choose c p => .choose (feed xs c) p

private theorem extend_append (xs ys : List Nat) (j : Job) :
    extend ys (extend xs j) = extend (xs ++ ys) j := by
  cases j
  all_goals simp [extend, feed, List.append_assoc]

def waiting : Job → Bool
  | .visit c | .choose c _ => c.input.isEmpty

private def plain : Window := fun _ => 0

variable {t : Machine} {w : Window}

private theorem child_feed (m : Move) (xs : List Nat) (c : Config) (ready : c.input ≠ []) :
    child t (feed xs c) m = feed xs (child t c m) := by
  rcases c with ⟨stack, input, history⟩
  cases input with
  | nil =>
    contradiction
  | cons a rest =>
    cases stack with
    | nil =>
      rfl
    | cons q stack =>
      cases m with
      | reduce id =>
        cases r : t.rule id with
        | none =>
          simp [child, transition, feed, r]
        | some pair =>
          obtain ⟨lhs, n⟩ := pair
          simp only [child, transition, feed, List.cons_append, r, bind, Option.bind]
          split
          · rename_i s _ _
            cases t.goto s lhs
            all_goals rfl
          · rfl
      | shift =>
        cases e : (t.lookup q a).edge with
        | none =>
          simp [child, transition, feed, e]
        | some edge =>
          simp only [child, transition, feed, List.cons_append, e, bind, Option.bind]
          cases edge.append with
          | none =>
            rfl
          | some n =>
            by_cases ok : ((List.drop n (q :: stack)).head? == some edge.target) = true
            all_goals simp only [guard, ok, ↓reduceIte]
            all_goals rfl

private theorem moves_feed (xs : List Nat) (c : Config) (ready : c.input ≠ []) :
    moves t (feed xs c) = moves t c := by
  rcases c with ⟨stack, input, h⟩
  cases input with
  | nil =>
    contradiction
  | cons =>
    cases stack
    all_goals rfl

/-- A preview can stop at the end of the current chunk. A negative answer
    before that boundary stays negative for every possible future suffix. -/
theorem dead_suffix (c : Config) (xs : List Nat) (b : Nat)
    (dead : viable t b c = false) : viable t b (feed xs c) = false := by
  induction b generalizing c with
  | zero =>
    simp [viable] at dead
  | succ b ih =>
    by_cases ready : c.input = []
    · cases h : c.stack with
      | nil =>
        simp [viable, accepted, moves, feed, h, order]
      | cons =>
        simp [viable, accepted, h, ready] at dead
    have a : accepted c = false := by
      simp [accepted, ready]
    have a' : accepted (feed xs c) = false := by
      simp [accepted, feed, ready]
    simp only [viable, a, a', Bool.false_eq_true, ↓reduceIte, moves_feed xs c ready] at dead ⊢
    cases h : order (moves t c) with
    | nil =>
      rfl
    | cons m ms =>
      cases ms with
      | nil =>
        simp [h] at dead
        simp only [child_feed m xs c ready]
        exact ih (child t c m) dead
      | cons =>
        simp [h] at dead

private theorem empty_cursor {p : Cursor} (empty : expose p = []) : p = none := by
  rcases p with _ | ⟨a, s⟩
  · rfl
  · simp [expose] at empty

/-- A rejected preview skips a finite sequence of steps that would have
    produced no output in the unpruned machine. -/
private theorem silent (c : Config) (b : Nat) (dead : viable t b c = false) (js : List Job) :
    Runs t plain (.visit c :: js) [] js := by
  induction b generalizing c js with
  | zero =>
    simp [viable] at dead
  | succ b ih =>
    cases a : accepted c with
    | true =>
      simp [viable, a] at dead
    | false =>
      suffices run : Runs t plain (.choose c (enter (moves t c)) :: js) [] js by
        simpa [tick, a] using
          (Runs.step (t := t) (w := plain) (.visit c) js (xs := []) (after := js)
            (by simpa [tick, a] using run))
      simp only [viable, a, Bool.false_eq_true, ↓reduceIte] at dead
      have eqn := enter_order (moves t c)
      cases ec : enter (moves t c) with
      | none =>
        exact .step (Job.choose c none) js (.stop js)
      | some pair =>
        obtain ⟨m, s⟩ := pair
        rw [ec, expose] at eqn
        rw [← eqn] at dead
        cases h : rest s with
        | cons =>
          simp [h] at dead
        | nil =>
          simp [h] at dead
          have done := empty_cursor ((resume_order s).trans h)
          have tail := ih (child t c m) dead (.choose c none :: js)
          have endRun : Runs t plain (.choose c none :: js) [] js := by
            exact .step (Job.choose c none) js (.stop js)
          refine Runs.step (Job.choose c (some (m, s))) js (xs := []) ?_
          simpa [tick, plain, viable, done] using tail.thenRun endRun

private theorem tick_feed (w : Window) (j : Job) (js : List Job) (xs : List Nat)
    (ready : waiting j = false ∨ xs = []) :
    (tick t plain (extend xs j)).1 = (tick t w j).1 ∧
    Runs t plain ((tick t plain (extend xs j)).2 ++ js) []
      (((tick t w j).2.map (extend xs)) ++ js) := by
  cases j with
  | visit c =>
    have act : accepted (feed xs c) = accepted c ∧ moves t (feed xs c) = moves t c := by
      rcases ready with h | rfl
      · simp [waiting] at h
        refine ⟨?_, moves_feed xs c h⟩
        cases hi : c.input
        all_goals simp_all [accepted, feed]
      · simp [feed]
    simp only [extend, tick, act.1, act.2]
    split
    all_goals exact ⟨rfl, .stop _⟩
  | choose c cursor =>
    rcases cursor with _ | ⟨m, s⟩
    · exact ⟨rfl, .stop _⟩
    have commute : child t (feed xs c) m = feed xs (child t c m) := by
      rcases ready with h | rfl
      · simp [waiting] at h
        exact child_feed m xs c h
      · simp [feed]
    simp only [extend, tick, commute, plain, viable, ↓reduceIte]
    cases test : viable t (w (child t c m)) (child t c m) with
    | true =>
      exact ⟨rfl, .stop _⟩
    | false =>
      -- Feeding more input cannot rescue a branch rejected by preview.
      let next := child t c m
      have dead := dead_suffix next xs (w next) test
      refine ⟨rfl, ?_⟩
      apply silent (feed xs next) (w next) dead

/-- Skipping silent steps cannot use up a previously sufficient budget. -/
private theorem skip {before after : List Job} (run : Runs t plain before [] after)
    {n k : Nat} {ans : List Trace} (got : pull t plain n k before = some ans) :
    pull t plain n k after = some ans := by
  generalize out : ([] : List Trace) = xs at run
  induction run generalizing n with
  | stop =>
    exact got
  | step j js _ ih =>
    obtain ⟨empty, rest⟩ := List.append_eq_nil_iff.mp out.symm
    cases k with
    | zero =>
      simpa [pull] using got
    | succ k =>
      cases n with
      | zero =>
        simp [pull] at got
      | succ n =>
        simp [pull, empty] at got
        exact pull_more (ih got rest.symm) 1

/-- One round consumes either one chunk or one scheduler step.
    A suspended sibling must receive the same newly arrived suffix. -/
def round (t : Machine) (w : Window) (j : Job) (js : List Job)
    (chunks : List (List Nat)) : List Trace × List Job × List (List Nat) :=
  match waiting j, chunks with
  | true, part :: rest => ([], (j :: js).map (extend part), rest)
  | _, _ =>
    let (now, pending) := tick t w j
    (now, pending ++ js, chunks)

def run (t : Machine) (w : Window) : Nat → Nat → List Job → List (List Nat) → Option (List Trace)
  | _, 0, _, _ | _, _, [], _ => some []
  | 0, _ + 1, _ :: _, _ => none
  | fuel + 1, k + 1, j :: js, chunks =>
    let (now, pending, rest) := round t w j js chunks
    (run t w fuel (k + 1 - now.length) pending rest).map (now ++ ·)

private theorem more {n k : Nat} {jobs : List Job} {chunks : List (List Nat)} {ans : List Trace}
    (got : run t w n k jobs chunks = some ans) (extra : Nat) :
    run t w (n + extra) k jobs chunks = some ans := by
  induction n generalizing k jobs chunks ans with
  | zero =>
    cases k
    all_goals cases jobs
    all_goals simp_all [run]
  | succ n ih =>
    cases k with
    | zero =>
      simpa only [run] using got
    | succ k =>
      cases jobs with
      | nil =>
        simpa only [run] using got
      | cons j js =>
        rw [Nat.succ_add, run]
        rw [run] at got
        obtain ⟨ys, found, rfl⟩ := Option.map_eq_some_iff.mp got
        exact Option.map_eq_some_iff.mpr ⟨ys, ih found, rfl⟩

/-- Each visible scheduler step simulates one full-input step and
    possibly skips a dead branch. Each refill consumes exactly one chunk.
    The step bound pays for empty chunks as well. -/
theorem transfer {n k : Nat} {jobs : List Job} {chunks : List (List Nat)} {ans : List Trace}
    (w : Window)
    (got : pull t plain n k (jobs.map (extend chunks.flatten)) = some ans)
    {fuel : Nat} (enough : n + chunks.length ≤ fuel) :
    run t w fuel k jobs chunks = some ans := by
  induction fuel generalizing n k jobs chunks ans with
  | zero =>
    have : n = 0 := by
      omega
    subst n
    cases k
    all_goals cases jobs
    all_goals simp_all [pull, run]
  | succ f ih =>
    cases k with
    | zero =>
      simpa only [run, pull] using got
    | succ k =>
      cases jobs with
      | nil =>
        simpa only [run, List.map_nil, pull] using got
      | cons j js =>
        rw [run]
        by_cases ready : waiting j = false ∨ chunks = []
        · have active : round t w j js chunks =
              ((tick t w j).1, (tick t w j).2 ++ js, chunks) := by
            rcases ready with h | rfl
            · simp [round, h]
            · simp [round]
          rw [active]
          have available : waiting j = false ∨ chunks.flatten = [] := by
            rcases ready with h | rfl
            · exact .inl h
            · exact .inr rfl
          obtain ⟨same, skipped⟩ := tick_feed (t := t) w j (js.map (extend chunks.flatten))
            chunks.flatten available
          cases n with
          | zero =>
            simp [pull] at got
          | succ n =>
            rw [List.map_cons, pull] at got
            simp only [same] at got
            obtain ⟨out, found, rfl⟩ := Option.map_eq_some_iff.mp got
            apply Option.map_eq_some_iff.mpr
            refine ⟨out, ih (n := n) ?_ (by omega), rfl⟩
            rw [List.map_append]
            exact skip skipped found
        · obtain ⟨blocked, more⟩ := not_or.mp ready
          cases chunks with
          | nil =>
            contradiction
          | cons part rest =>
            have wait : waiting j = true := by
              simp_all
            simp only [round, wait, List.length_nil, Nat.sub_zero, List.nil_append]
            -- Reading this chunk spends one step without advancing the search.
            have remaining : n + rest.length ≤ f := by
              simp only [List.length_cons] at enough
              omega
            have available : pull t plain n (k + 1)
                (((j :: js).map (extend part)).map (extend rest.flatten)) = some ans := by
              simpa only [List.map_map, Function.comp_def, extend_append, List.flatten_cons] using got
            have go := ih available remaining
            simpa using go

/-- Start with an empty input buffer. The chunks include the virtual
    start and EOF, and may also include arbitrarily many empty lists. -/
def observe (t : Machine) (w : Window) (c : Config) (chunks : List (List Nat)) (fuel k : Nat) :=
  (run t w fuel (max 1 k) [.visit {c with input := []}] chunks).map (requested k)

theorem ordered (t : Machine) (w : Window) (c : Config) (depth : Nat)
    (finite : covered t depth c = true) (chunks : List (List Nat))
    (same : chunks.flatten = c.input) :
    Agrees (paths t depth c) (observe t w c chunks) := by
  obtain ⟨bound, full⟩ := ordered_prefix t plain c depth finite
  -- Budget one step to read each chunk, including empty chunks.
  let budget := bound + chunks.length
  have complete : ∀ f ≥ budget, ∀ k, observe t w c chunks f k =
      some (requested k (paths t depth c)) := by
    intro f ge k
    obtain ⟨ys, h, result⟩ := Option.map_eq_some_iff.mp (full bound (Nat.le_refl bound) k)
    apply Option.map_eq_some_iff.mpr
    refine ⟨ys, transfer (n := bound) w ?_ ge, result⟩
    simpa [same, extend, feed] using h

  -- An earlier result persists when we add the full budget.
  refine ⟨?_, budget, complete⟩
  intro fuel k r found
  obtain ⟨xs, got, rfl⟩ := Option.map_eq_some_iff.mp found
  have result := complete (fuel + budget) (Nat.le_add_left budget fuel) k
  simpa [observe, more got budget] using result

/-- With an open stream there is no EOF implied by an empty buffer.
    Return the cost and current jobs when the next chunk is needed.
    An empty job list means the prefix already failed. -/
def suspend (t : Machine) (w : Window) :
    Nat → List Job → List (List Nat) → Option (Nat × List Job)
  | _, [], _ => some (0, [])
  | 0, _ :: _, _ => none
  | n + 1, j :: js, parts =>
    if waiting j && parts.isEmpty then some (0, j :: js)
    else
      let (_, jobs, rest) := round t w j js parts
      (suspend t w n jobs rest).map fun (spent, paused) => (spent + 1, paused)

def Blocked : List Job → Prop
  | [] => True
  | j :: _ => waiting j = true

/-- Every suspension is reachable on any completion, after appending
    the remaining input to all saved jobs. Preview can skip dead branches
    which the complete execution visits before reaching these jobs. -/
theorem suspend_runs {jobs : List Job} {parts : List (List Nat)} {n spent : Nat} {paused : List Job}
    (ok : suspend t w n jobs parts = some (spent, paused)) (later : List Nat) :
    ∃ traces, Runs t (fun _ => 0) (jobs.map (extend (parts.flatten ++ later)))
      traces (paused.map (extend later)) := by
  induction n generalizing jobs parts spent paused with
  | zero =>
    cases jobs
    all_goals simp [suspend] at ok
    obtain ⟨rfl, rfl⟩ := ok
    exact ⟨[], .stop []⟩
  | succ n ih =>
    cases jobs with
    | nil =>
      simp [suspend] at ok
      obtain ⟨rfl, rfl⟩ := ok
      exact ⟨[], .stop []⟩
    | cons j js =>
      rw [suspend] at ok
      split at ok
      · rename_i blocked
        simp at blocked ok
        obtain ⟨_, rfl⟩ := blocked
        obtain ⟨rfl, rfl⟩ := ok
        exact ⟨[], .stop _⟩
      · rename_i go
        obtain ⟨⟨cost, next⟩, found, eqn⟩ := Option.map_eq_some_iff.mp ok
        cases eqn
        cases ready : waiting j with
        | true =>
          cases parts with
          | nil =>
            simp [ready] at go
          | cons part rest =>
            simp only [ready] at found
            simpa only [List.map_map, Function.comp_def, extend_append, List.flatten_cons,
              List.append_assoc] using ih found
        | false =>
          simp only [ready] at found
          obtain ⟨_, tail⟩ := ih found
          rw [List.map_append] at tail
          let xs := parts.flatten ++ later
          have skip := (tick_feed (t := t) w j (js.map (extend xs)) xs (.inl ready)).2
          exact ⟨_, .step (extend (parts.flatten ++ later) j) _ (skip.thenRun tail)⟩

private theorem local_step (t : Machine) (w : Window) (j : Job) (js : List Job)
    (parts later : List (List Nat)) (go : ¬(waiting j && parts.isEmpty) = true) :
    let (_, jobs, rest) := round t w j js parts
    round t w j js (parts ++ later) = ([], jobs, rest ++ later) := by
  cases h : waiting j with
  | true =>
    cases parts with
    | nil =>
      simp [h] at go
    | cons =>
      simp [round, h]
  | false =>
    have blank : (tick t w j).1 = [] := by
      cases j with
      | visit c =>
        simp [waiting] at h
        simp [tick, accepted, h]
      | choose c p =>
        rcases p with _ | ⟨m, s⟩
        · rfl
        · simp [tick]
          split
          all_goals rfl
    simp [round, h, blank]

/-- No unreceived input is consulted. Every completion of the same prefix
    resumes from the same checkpoints, with exactly the remaining fuel. -/
theorem resume {jobs : List Job} {parts : List (List Nat)} {n spent : Nat} {paused : List Job}
    (ok : suspend t w n jobs parts = some (spent, paused)) :
    Blocked paused ∧ ∀ later f k,
      run t w (spent + f) k jobs (parts ++ later) = run t w f k paused later := by
  induction n generalizing jobs parts spent paused with
  | zero =>
    cases jobs
    all_goals simp [suspend] at ok
    obtain ⟨rfl, rfl⟩ := ok
    exact ⟨trivial, by
        intro _ _ k
        cases k
        all_goals simp [run]⟩
  | succ n ih =>
    cases jobs with
    | nil =>
      simp [suspend] at ok
      obtain ⟨rfl, rfl⟩ := ok
      exact ⟨trivial, by
          intro _ _ k
          cases k
          all_goals simp [run]⟩
    | cons j js =>
      rw [suspend] at ok
      split at ok
      · rename_i pause
        simp at ok
        obtain ⟨rfl, rfl⟩ := ok
        simp at pause
        simp [Blocked, pause.1, pause.2]
      · rename_i go
        obtain ⟨⟨cost, next⟩, found, eqn⟩ := Option.map_eq_some_iff.mp ok
        cases eqn
        obtain ⟨blocked, same⟩ := ih found
        refine ⟨blocked, ?_⟩
        intro later f k
        cases k with
        | zero =>
          simp [run]
        | succ k =>
          simp [Nat.succ_add, run, local_step t w j js parts later go]
          exact same later f (k + 1)

theorem reaches_pause {jobs : List Job} {parts later : List (List Nat)} {n : Nat} {xs : List Trace}
    (endRun : run t w n 1 jobs (parts ++ later) = some xs) :
    (suspend t w (n + 1) jobs parts).isSome = true := by
  induction n generalizing jobs parts with
  | zero =>
    cases jobs
    all_goals simp_all [run, suspend]
  | succ n ih =>
    cases jobs with
    | nil =>
      rfl
    | cons j js =>
      rw [suspend]
      split
      · rfl
      · rename_i go
        simp [run, local_step t w j js parts later go] at endRun
        simpa using ih endRun

/-- The second call supplies the rest of the tokens and the explicit EOF. -/
def finish (t : Machine) (w : Window) (paused : List Job) (later : List (List Nat))
    (fuel k : Nat) :=
  (run t w fuel (max 1 k) paused later).map (requested k)

def Online (t : Machine) (w : Window) (c : Config) : Prop :=
  ∀ parts : List (List Nat),
  ∃ n cost paused, suspend t w n [.visit {c with input := []}] parts = some (cost, paused) ∧
    Blocked paused ∧ ∀ later : List (List Nat),
    let completed := {c with input := (parts ++ later).flatten}
    (∃ d, covered t d completed = true) ∧
    ∀ d, covered t d completed = true → Agrees (paths t d completed) (finish t w paused later)

/-- Obtain a suspension from the prefix alone. One checkpoint list works
    for every future suffix, at every sufficient reference depth. -/
theorem online (t : Machine) (w : Window) (c : Config)
    (finite : ∀ input, ∃ n, covered t n {c with input} = true) : Online t w c := by
  intro parts
  obtain ⟨n, cut⟩ := finite (parts ++ []).flatten
  obtain ⟨_, b, done⟩ := ordered t w _ n cut (parts ++ []) rfl
  obtain ⟨_, endRun, _⟩ := Option.map_eq_some_iff.mp (done b (by omega) 1)
  obtain ⟨⟨spent, paused⟩, ok⟩ := Option.isSome_iff_exists.mp
    (reaches_pause (parts := parts) (later := []) endRun)
  refine ⟨b + 1, spent, paused, ok, (resume ok).1, ?_⟩
  intro later
  refine ⟨finite _, ?_⟩
  intro depth full
  obtain ⟨early, bound, all⟩ := ordered t w _ depth full (parts ++ later) rfl
  have same := (resume ok).2 later
  refine ⟨?_, bound, ?_⟩
  · intro fuel k result answer
    apply early (spent + fuel) k
    simpa only [observe, finish, same] using answer
  · intro fuel ge k
    simpa only [observe, finish, same] using all (spent + fuel) (by omega) k

end RustyLR.DFS.Chunks
