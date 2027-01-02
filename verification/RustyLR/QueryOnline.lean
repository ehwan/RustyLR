import RustyLR.QueryAnswers
import RustyLR.Chunks

/-! Project a paused incremental DFS into one query snapshot. The head
    is the active stack. The tail contains untried siblings at different
    positions in the same prefix. Preview may have skipped dead branches. -/
namespace RustyLR.Queries.Online
open DFS DFS.Chunks

-- A query ignores traversal order. This also works for a cursor that
-- offers a shift before its reductions.
def pending : Cursor → Saved
  | none => ⟨[], false⟩
  | some (.shift, s) => {s with late := true}
  | some (.reduce i, s) => {s with ids := s.ids ++ [i]}

theorem pending_iff (p : Cursor) (m : Move) :
    m ∈ rest (pending p) ↔ m ∈ expose p := by
  rcases p with _ | ⟨m', s⟩
  · simp [rest, pending, expose]
  cases m'
  all_goals cases h : s.late
  all_goals simp [pending, rest, expose, h, or_comm]

def checkpoint (buf : List Nat) : Job → Checkpoint
  | .choose c p => ⟨c.stack, buf.length - c.input.length, .pending (pending p)⟩
  | .visit c => ⟨c.stack, buf.length, .pending (pending none)⟩

def snapshot (buf : List Nat) : List Job → Snapshot
  | .visit c :: js => ⟨some c.stack, (js.map (checkpoint buf)).reverse, 0, buf⟩
  | _ => ⟨none, [], 0, buf⟩

theorem buffer (buf : List Nat) (js : List Job) : (snapshot buf js).buffer = buf := by
  rcases js with _ | ⟨_ | _, _⟩
  all_goals rfl

private def config : Job → Config
  | .visit c | .choose c _ => c

-- Every suspended sibling has already lost at least its first choice.
private def saved (t : Machine) : Job → Prop
  | .visit _ => False
  | .choose c p => ∃ pre m, order (moves t c) = pre ++ m :: expose p

private def legal (t : Machine) : Job → Prop
  | .visit _ => True
  | .choose c p => c.input ≠ [] ∧ ∃ pre, order (moves t c) = pre ++ expose p

private def Good (e : Engine) (buf more : List Nat) (j : Job) :=
  let c := config j
  e.valid c.stack ∧ (∃ pre, buf = pre ++ (c.input ++ more)) ∧ legal e.control j

-- The first job can be active or about to restore a cursor.
private def Ready (e : Engine) (buf more : List Nat) (js : List Job) :=
  (∀ j ∈ js, Good e buf more j) ∧ ∀ j ∈ js.tail, saved e.control j

private def From (t : Machine) (more : List Nat) (s : Stack) : Job → Prop
  | .visit c => Reads t c.stack (c.input ++ more) s
  | .choose c p =>
    match c.input with
    | [] => False
    | a :: tail => ∃ u, Selected t c.stack a (expose p) u ∧ Reads t u (tail ++ more) s

private def Possible (t : Machine) (more : List Nat) (js : List Job) (s : Stack) :=
  ∃ j ∈ js, From t more s j

variable {e : Engine} {buf more : List Nat} {j : Job} {js : List Job} {s : Stack} {w : Window}

private theorem refilled {part : List Nat} (ready : Ready e buf (part ++ more) js) :
    Ready e buf more (js.map (extend part)) ∧
    (Possible e.control more (js.map (extend part)) s ↔
     Possible e.control (part ++ more) js s) := by
  have same : ∀ j ∈ js, Good e buf more (extend part j) ∧
      (From e.control more s (extend part j) ↔ From e.control (part ++ more) s j) := by
    intro j mem
    have job_ready := ready.1 j mem
    rcases j with ⟨c⟩ | ⟨⟨stack, _ | ⟨a, tail⟩, job_ready⟩, p⟩
    · simpa [Good, config, legal, From, extend, feed] using job_ready
    · exact absurd rfl job_ready.2.2.1
    · cases stack
      all_goals simpa [Good, config, legal, From, extend, feed, moves] using job_ready
  refine ⟨⟨?_, ?_⟩, ?_⟩
  · intro j mem
    obtain ⟨j, h, rfl⟩ := List.mem_map.mp mem
    exact (same j h).1
  · intro j mem
    rw [show (js.map (extend part)).tail = js.tail.map (extend part) by
        cases js
        all_goals rfl] at mem
    obtain ⟨j, h, rfl⟩ := List.mem_map.mp mem
    have was := ready.2 j h
    rcases j with c | ⟨⟨stack, _ | ⟨a, tail⟩, hist⟩, p⟩
    · contradiction
    · exact absurd rfl (ready.1 _ (List.mem_of_mem_tail h)).2.2.1
    · cases stack
      all_goals simpa [saved, extend, feed, moves] using was
  · simp only [Possible, List.mem_map]
    constructor
    · rintro ⟨_, ⟨j, h, rfl⟩, p⟩
      exact ⟨j, h, (same j h).2.mp p⟩
    · rintro ⟨j, h, p⟩
      exact ⟨(extend part j), ⟨j, h, rfl⟩, (same j h).2.mpr p⟩

private theorem visit_iff (t : Machine) (stack : Stack) (a : Nat) (tail more : List Nat)
    (h : Trace) (s : Stack) :
    From t more s (.visit ⟨stack, a :: tail, h⟩) ↔
    From t more s (.choose ⟨stack, a :: tail, h⟩ (enter (moves t ⟨stack, a :: tail, h⟩))) := by
  have same : order (moves t ⟨stack, a :: tail, h⟩) = choices t stack a := by
    cases stack
    all_goals rfl
  simp only [From, List.cons_append, enter_order, same, all_choices]
  constructor
  · intro p
    cases p with
    | cons first rest =>
      exact ⟨_, first, rest⟩
  · rintro ⟨_, first, rest⟩
    exact .cons first rest

private theorem selected_iff (t : Machine) (stack : Stack) (a : Nat) (tail more : List Nat)
    (h : Trace) (s : Stack) (m : Move) (todo : Saved)
    (hit : m ∈ choices t stack a) :
    let c : Config := ⟨stack, a :: tail, h⟩
    From t more s (.choose c (some (m, todo))) ↔
    Reads t (next t stack a m) ((if m = .shift then tail else a :: tail) ++ more) s ∨
      From t more s (.choose c (resume todo)) := by
  simp only [From, resume_order]
  rw [show expose (some (m, todo)) = m :: rest todo from rfl]
  constructor
  · rintro ⟨u, ⟨k, hk, enabled, via⟩, rest⟩
    rcases List.mem_cons.mp hk with eq | mem
    · subst m
      left
      cases k with
      | shift =>
        obtain rfl := Outcome.shifted.inj via
        exact rest
      | reduce i =>
        exact .cons via rest
    · exact .inr ⟨u, ⟨k, mem, enabled, via⟩, rest⟩
  · rintro (run | ⟨_, ⟨_, mem, enabled, via⟩, rest⟩)
    · cases m with
      | shift =>
        exact ⟨_, ⟨Move.shift, List.mem_cons_self, hit, rfl⟩, run⟩
      | reduce i =>
        change Reads t (next t stack a (Move.reduce i)) (a :: (tail ++ more)) s at run
        cases run with
        | cons first rest =>
          exact ⟨_, ⟨(Move.reduce i), List.mem_cons_self, hit, first⟩, rest⟩
    · exact ⟨_, ⟨_, List.mem_cons_of_mem m mem, enabled, via⟩, rest⟩

private theorem possible_cons (t : Machine) (more : List Nat) (j : Job) (js : List Job)
    (s : Stack) :
    Possible t more (j :: js) s ↔ From t more s j ∨ Possible t more js s := by
  simp [Possible, or_and_right, exists_or]

private theorem next_job (ok : e.safe) (ready : Ready e buf more (j :: js))
    (busy : waiting j = false) :
    let todo := (tick e.control w j).2 ++ js
    Ready e buf more todo ∧
      (Possible e.control more todo s ↔ Possible e.control more (j :: js) s) := by
  have valid := ready.1 j (by simp)
  have tail : ∀ k ∈ js, Good e buf more k := by
    intro k h
    exact ready.1 k (List.mem_cons_of_mem j h)
  have all : ∀ k ∈ js, saved e.control k := by
    exact ready.2
  have push {k} (h : Good e buf more k) : Ready e buf more (k :: js) :=
    ⟨List.forall_mem_cons.mpr ⟨h, tail⟩, all⟩
  rw [possible_cons]
  rcases j with ⟨⟨stack, _ | ⟨a, as⟩, h⟩⟩ | ⟨⟨stack, _ | ⟨a, as⟩, h⟩, p⟩
  · contradiction
  · have fresh : Good e buf more (.choose ⟨stack, a :: as, h⟩
        (enter (moves e.control ⟨stack, a :: as, h⟩))) :=
      ⟨valid.1, valid.2.1, by simp [legal, enter_order]⟩
    simp only [tick, accepted, List.isEmpty_cons, Bool.and_false, Bool.false_eq_true,
      ↓reduceIte, List.singleton_append, possible_cons]
    exact ⟨push fresh, or_congr (visit_iff ..).symm Iff.rfl⟩
  · contradiction
  · let c : Config := ⟨stack, a :: as, h⟩
    have row : order (moves e.control c) = choices e.control stack a := by
      cases stack
      all_goals rfl
    rcases p with _ | ⟨m, todo⟩
    · have restOK : Ready e buf more js :=
        ⟨tail, fun k h => all k (List.mem_of_mem_tail h)⟩
      simpa [tick, From, expose, Selected] using restOK
    obtain ⟨tried, suffix⟩ := valid.2.2.2
    have prior : order (moves e.control c) = tried ++ m :: expose (resume todo) := by
      rw [resume_order]
      exact suffix
    have hit : m ∈ choices e.control stack a := by
      rw [← row, prior]
      simp
    have sibling : Good e buf more (.choose c (resume todo)) := by
      refine ⟨valid.1, valid.2.1, by simp [c], tried ++ [m], ?_⟩
      simp [prior]
    obtain ⟨defd, after, _⟩ := Engine.step (s := stack) ok valid.1 hit
    have moved := Engine.transfer defd as h
    let nextJob := child e.control c m
    have childOK : Good e buf more (.visit nextJob) := by
      obtain ⟨pre, eq⟩ := valid.2.1
      refine ⟨?_, ?_, trivial⟩
      · change e.valid (child e.control ⟨stack, a :: as, h⟩ m).stack
        rw [moved]
        exact after
      change ∃ pre, buf = pre ++ ((child e.control ⟨stack, a :: as, h⟩ m).input ++ more)
      rw [moved]
      change buf = pre ++ ((a :: as) ++ more) at eq
      cases m with
      | reduce =>
        exact ⟨pre, eq⟩
      | shift =>
        exact ⟨pre ++ [a], by simpa using eq⟩
    have choicesOK : Ready e buf more (.visit nextJob :: .choose c (resume todo) :: js) :=
      ⟨List.forall_mem_cons.mpr ⟨childOK, (push sibling).1⟩, List.forall_mem_cons.mpr ⟨⟨tried, m, prior⟩, all⟩⟩
    have branches : From e.control more s (.choose c (some (m, todo))) ↔
        From e.control more s (.visit nextJob) ∨ From e.control more s (.choose c (resume todo)) := by
      unfold nextJob c
      rw [moved]
      exact selected_iff e.control stack a as more h s m todo hit
    change Ready e buf more ((tick e.control w (.choose c (some (m, todo)))).2 ++ js) ∧
      (Possible e.control more ((tick e.control w (.choose c (some (m, todo)))).2 ++ js) s ↔
        From e.control more s (.choose c (some (m, todo))) ∨ Possible e.control more js s)
    rw [branches]
    cases preview : viable e.control (w nextJob) nextJob with
    | true =>
      simp only [tick, show child e.control c m = nextJob from rfl, preview, ↓reduceIte,
        List.cons_append, List.nil_append, possible_cons, or_assoc]
      exact ⟨choicesOK, trivial⟩
    | false =>
      have dead : ¬From e.control more s (.visit nextJob) := by
        intro run
        have bad := dead_suffix nextJob more (w nextJob) preview
        have accept : Succeeds e.control (feed more nextJob) :=
          (Engine.succeeds ok childOK.1 (nextJob.input ++ more) nextJob.history).mpr ⟨s, run⟩
        obtain ⟨n, nonempty⟩ := accept
        exact nonempty (prune_sound e.control (w nextJob) (feed more nextJob) bad n)
      simp only [tick, show child e.control c m = nextJob from rfl, preview, Bool.false_eq_true,
        ↓reduceIte, List.cons_append, List.nil_append, possible_cons, dead, false_or]
      exact ⟨push sibling, trivial⟩

private theorem advance_round (ok : e.safe) {parts : List (List Nat)}
    (ready : Ready e buf parts.flatten (j :: js))
    (go : ¬(waiting j && parts.isEmpty) = true) :
    let (_, todo, rest) := round e.control w j js parts
    Ready e buf rest.flatten todo ∧
      (Possible e.control rest.flatten todo s ↔ Possible e.control parts.flatten (j :: js) s) := by
  cases busy : waiting j with
  | false =>
    simp only [round, busy]
    exact next_job ok ready busy
  | true =>
    cases parts with
    | nil =>
      simp [busy] at go
    | cons part parts =>
      simp only [round, busy, List.flatten_cons]
      exact refilled (part := part) ready

private theorem suspended (ok : e.safe) {parts : List (List Nat)} {n spent : Nat}
    {paused : List Job}
    (ready : Ready e buf parts.flatten js)
    (stop : suspend e.control w n js parts = some (spent, paused)) :
    Ready e buf [] paused ∧
      (Possible e.control [] paused s ↔ Possible e.control parts.flatten js s) := by
  induction n generalizing js parts spent paused with
  | zero =>
    cases js
    all_goals simp [suspend] at stop
    obtain ⟨rfl, rfl⟩ := stop
    simp [Ready, Possible]
  | succ n ih =>
    cases js with
    | nil =>
      simp [suspend] at stop
      obtain ⟨rfl, rfl⟩ := stop
      simp [Ready, Possible]
    | cons j js =>
      rw [suspend] at stop
      split at stop
      · rename_i pause
        simp at pause stop
        obtain ⟨_, rfl⟩ := pause
        obtain ⟨rfl, rfl⟩ := stop
        exact ⟨ready, Iff.rfl⟩
      · rename_i go
        obtain ⟨⟨_, _⟩, found, eq⟩ := Option.map_eq_some_iff.mp stop
        cases eq
        obtain ⟨valid, same⟩ := advance_round (w := w) (s := s) ok ready go
        obtain ⟨done, eq⟩ := ih valid found
        exact ⟨done, eq.trans same⟩

private theorem checkpoint_iff {err : Nat} (ok : Good e buf [] j)
    (isSaved : saved e.control j) (x : Snapshot)
    (base : x.base = 0) (input : x.buffer = buf) :
    Resumed e.control err x (checkpoint buf j) s ↔ From e.control [] s j := by
  rcases j with c | ⟨⟨stack, _ | ⟨a, as⟩, h⟩, p⟩
  · contradiction
  · exact absurd rfl ok.2.2.1
  obtain ⟨pre, eq⟩ := ok.2.1
  change buf = pre ++ ((a :: as) ++ []) at eq
  rw [List.append_nil] at eq
  have idx : (checkpoint buf (.choose ⟨stack, a :: as, h⟩ p)).index = x.base + pre.length := by
    simp [checkpoint, eq, base]
  simp only [Resumed, From, Start, checkpoint, Selected, pending_iff, List.append_nil]
  constructor
  · rintro ⟨before, b, bs, u, buf', pos, next, run⟩
    have same : b :: bs = a :: as := by
      have first := (Engine.remaining_iff x (buf.length - (a :: as).length) b bs).mpr ⟨before, buf', pos⟩
      have last := (Engine.remaining_iff x _ a as).mpr ⟨pre, input.trans eq, idx⟩
      exact first.symm.trans last
    cases same
    exact ⟨u, next, run⟩
  · rintro ⟨u, next, run⟩
    exact ⟨pre, a, as, u, input.trans eq, idx, next, run⟩

private theorem projection (ready : Ready e buf [] js) (blocked : Blocked js) (err : Nat) :
    e.Ready (snapshot buf js) ∧
      ∀ s, Current e.control err (snapshot buf js) s ↔ Possible e.control [] js s := by
  rcases js with _ | ⟨j, js⟩
  · simp [snapshot, Engine.Ready, Current, Possible]
  have head := ready.1 j (by simp)
  have tail := fun k (h : k ∈ js) => ready.1 k (List.mem_cons_of_mem j h)
  have savedAll : ∀ k ∈ js, saved e.control k := by
    exact ready.2
  cases j with
  | choose c p =>
    have blank : c.input = [] := by
      exact List.isEmpty_iff.mp blocked
    exact absurd blank head.2.2.1
  | visit c =>
    have blank : c.input = [] := by
      exact List.isEmpty_iff.mp blocked
    refine ⟨⟨?_, ?_⟩, ?_⟩
    · simpa [snapshot] using (show e.valid c.stack from head.1)
    · intro cp mem
      simp only [snapshot, List.mem_reverse, List.mem_map] at mem
      obtain ⟨k, h, rfl⟩ := mem
      have good := (tail k h).1
      cases k
      all_goals exact good
    intro s
    have active : From e.control [] s (.visit c) ↔ s = c.stack := by
      simp only [From, blank, List.append_nil]
      exact ⟨by
          intro h
          cases h
          rfl, by
          rintro rfl
          exact .nil c.stack⟩
    rw [possible_cons, active]
    simp only [Current, snapshot, Option.some.injEq, exists_eq_left', List.mem_reverse, List.mem_map]
    apply or_congr_right
    constructor
    · rintro ⟨_, ⟨k, h, rfl⟩, live⟩
      exact ⟨k, h, (checkpoint_iff (tail k h) (savedAll k h) _ rfl rfl).mp live⟩
    · rintro ⟨k, h, live⟩
      exact ⟨(checkpoint buf k), ⟨k, h, rfl⟩, (checkpoint_iff (tail k h) (savedAll k h) _ rfl rfl).mpr live⟩

private theorem split {t : Machine} {stack : Stack} {pre tail : List Nat} {u : Stack}
    (run : Reads t stack (pre ++ tail) u) :
    ∃ b, Reads t stack pre b ∧ Reads t b tail u := by
  induction pre generalizing stack with
  | nil =>
    exact ⟨stack, .nil stack, run⟩
  | cons a xs ih =>
    rw [List.cons_append] at run
    cases run with
    | cons p rest =>
      obtain ⟨_, left, right⟩ := ih rest
      exact ⟨_, .cons p left, right⟩

/-- Exhaustive suspended snapshots give the same answer as starting
    from the root and reading the whole prefix plus the proposed suffix. -/
theorem continuation (ok : e.safe) {x : Snapshot} {err : Nat}
    (ready : e.Ready x) (same : ∀ s, Current e.control err x s ↔ Reads e.control [(0, 0)] buf s)
    (tail : List Nat) :
    (∃ s, Current e.control err x s ∧ Succeeds e.control ⟨s, tail, []⟩) ↔
    Succeeds e.control ⟨[(0, 0)], buf ++ tail, []⟩ := by
  rw [Engine.succeeds ok .root]
  constructor
  · rintro ⟨s, live, accepted⟩
    obtain ⟨u, run⟩ := (Engine.succeeds ok (Engine.current_valid ok ready live) tail []).mp accepted
    exact ⟨u, ((same s).mp live).append run⟩
  · rintro ⟨u, run⟩
    obtain ⟨s, left, right⟩ := split run
    have live := (same s).mpr left
    exact ⟨s, live, (Engine.succeeds ok (Engine.current_valid ok ready live) tail []).mpr ⟨u, right⟩⟩

theorem prefix_iff (ok : e.safe) {d : Symbols} {x : Snapshot}
    (ready : e.Ready x) (same : ∀ s, Current e.control d.err x s ↔ Reads e.control [(0, 0)] buf s)
    (a : Nat) :
    e.canShift d x a = true ↔ Succeeds e.control ⟨[(0, 0)], buf ++ [a], []⟩ := by
  rw [Engine.shift_iff ok ready, ← continuation ok ready same, Shiftable]
  exact exists_congr fun _ => and_congr_right fun h =>
    (Engine.one_iff ok (Engine.current_valid ok ready h) a).symm

/-- A syntax session between incremental commands. Every saved job still
    points into the same buffer. The head is active or the list is empty. -/
def Paused (e : Engine) (buf : List Nat) (jobs : List Job) : Prop :=
  Ready e buf [] jobs ∧ Blocked jobs

/-- A finite bound exists and every successful suspension has the stated
    set of stacks. It may be empty when the remaining search fails. -/
def Suspends (e : Engine) (err : Nat) (buf : List Nat) (jobs : List Job)
    (w : Window) (parts : List (List Nat)) (states : Stack → Prop) : Prop :=
  (∃ n spent out, suspend e.control w n jobs parts = some (spent, out)) ∧
  ∀ n spent out, suspend e.control w n jobs parts = some (spent, out) →
    let input := buf ++ parts.flatten
    Paused e input out ∧ ∀ s, Current e.control err (snapshot input out) s ↔ states s

private theorem finite_jobs (ok : e.safe) (valid : ∀ j ∈ js, Good e buf [] j)
    (more : List Nat) (w : Window) :
    ∃ xs, Runs e.control w (js.map (extend more)) xs [] := by
  induction js with
  | nil =>
    exact ⟨[], .stop []⟩
  | cons j js ih =>
    have job_valid := valid j List.mem_cons_self
    obtain ⟨xs, tail⟩ := ih (fun k hk => valid k (List.mem_cons_of_mem j hk))
    let older := js.map (extend more)
    rcases j with c | ⟨c, cursor⟩
    · obtain ⟨depth, full⟩ := Ranking.complete ok (feed more c) job_valid.1
      have run := enumerate e.control w (feed more c) depth full older
      exact ⟨_, run.thenRun tail⟩

    -- A saved cursor only visits the suffix of moves that remains.
    obtain ⟨busy, pre, suffix⟩ := job_valid.2.2
    have allowed : ∀ m ∈ expose cursor, m ∈ order (moves e.control c) := by
      intro m hit
      rw [suffix]
      exact List.mem_append_right pre hit
    have live : accepted (feed more c) = false := by
      simp [accepted, feed, busy]
    have movesEq : moves e.control (feed more c) = moves e.control c := by
      rcases c with ⟨_ | _, _ | _, _⟩
      · contradiction
      · rfl
      · contradiction
      · rfl
    obtain ⟨_ | depth, full⟩ := Ranking.complete ok (feed more c) job_valid.1
    · contradiction
    rw [covered, live, Bool.false_or, List.all_eq_true, movesEq] at full
    have visit (m : Move) (hm : m ∈ expose cursor) (jobs : List Job) :=
      enumerate e.control w (child e.control (feed more c) m) depth
        (Bool.and_eq_true_iff.mp (full m (allowed m hm))).2 jobs
    have all := choose_all e.control w (feed more c) depth (expose cursor) cursor rfl visit older
    exact ⟨_, all.thenRun tail⟩

private theorem restart (ok : e.safe) (ready : Ready e buf [] js)
    (err : Nat) (w : Window) (parts : List (List Nat)) :
    Suspends e err buf js w parts (Possible e.control parts.flatten js) := by
  constructor
  · obtain ⟨_, run⟩ := finite_jobs ok ready.1 parts.flatten (fun _ => 0)
    obtain ⟨bound, h⟩ := run.prefix rfl
    have complete := Chunks.transfer (jobs := js) (chunks := parts) (t := e.control)
      w (h bound (by omega) 1) (Nat.le_refl (bound + parts.length))
    rw [← List.append_nil parts] at complete
    obtain ⟨⟨spent, out⟩, hit⟩ := Option.isSome_iff_exists.mp
      (reaches_pause (parts := parts) (later := []) complete)
    exact ⟨_, spent, out, hit⟩
  intro n spent out stop
  have all : Ready e (buf ++ parts.flatten) parts.flatten js := by
    refine ⟨?_, ready.2⟩
    intro k hk
    obtain ⟨valid, ⟨pre, eq⟩, allowed⟩ := ready.1 k hk
    exact ⟨valid, ⟨pre, by simp [eq]⟩, allowed⟩
  have done := (suspended (s := []) ok all stop).1
  have blocked := (Chunks.resume stop).1
  exact ⟨⟨done, blocked⟩, fun s => ((projection done blocked err).2 s).trans
    (suspended ok all stop).2⟩

private theorem from_append {t : Machine} {j : Job} {s : Stack} {more : List Nat} :
    From t more s j ↔ ∃ v, From t [] v j ∧ Reads t v more s := by
  cases j with
  | visit c =>
    simp only [From, List.append_nil]
    exact ⟨split, fun ⟨_, h, y⟩ => h.append y⟩
  | choose c p =>
    cases h : c.input with
    | nil =>
      simp [From, h]
    | cons a xs =>
      simp only [From, h, List.append_nil]
      constructor
      · rintro ⟨u, first, run⟩
        obtain ⟨v, left, right⟩ := split run
        exact ⟨v, ⟨u, first, left⟩, right⟩
      · rintro ⟨v, ⟨u, first, left⟩, right⟩
        exact ⟨u, first, left.append right⟩

theorem Paused.ready (h : Paused e buf js) : e.Ready (snapshot buf js) :=
  (projection h.1 h.2 0).1

/-- Feeding a further chunk extends just the still-live alternatives. -/
theorem Paused.extend (h : Paused e buf js) (ok : e.safe) (err : Nat)
    (w : Window) (parts : List (List Nat)) :
    Suspends e err buf js w parts (fun s =>
      ∃ u, Current e.control err (snapshot buf js) u ∧ Reads e.control u parts.flatten s) := by
  have eq : (fun s => ∃ u, Current e.control err (snapshot buf js) u ∧
      Reads e.control u parts.flatten s) = Possible e.control parts.flatten js := by
    funext s
    apply propext
    simp only [(projection h.1 h.2 err).2, Possible]
    constructor
    · rintro ⟨u, ⟨j, hj, first⟩, run⟩
      exact ⟨j, hj, from_append.mpr ⟨u, first, run⟩⟩
    · rintro ⟨j, hj, run⟩
      obtain ⟨u, first, rest⟩ := from_append.mp run
      exact ⟨u, ⟨j, hj, first⟩, rest⟩
  rw [eq]
  exact restart ok h.1 err w parts

/-- Drop the active job only. An unvisited sibling can reach an equal
    stack, so deleting a stack value from a set would be incorrect. -/
theorem Paused.discard {c : Config} (h : Paused e buf (.visit c :: js)) (ok : e.safe)
    (err : Nat) (w : Window) :
    let x := snapshot buf (.visit c :: js)
    Suspends e err buf js w [] (fun s => ∃ cp ∈ x.saved, Resumed e.control err x cp s) := by
  have tail : ∀ k ∈ js, Good e buf [] k :=
    fun k hk => h.1.1 k (List.mem_cons_of_mem (Job.visit c) hk)
  have all : ∀ k ∈ js, saved e.control k := by
    exact h.1.2
  have rest : Ready e buf [] js := by
    exact ⟨tail, fun k hk => all k (List.mem_of_mem_tail hk)⟩
  obtain ⟨term, after⟩ := restart ok rest err w []
  refine ⟨term, ?_⟩
  intro n spent out stop
  obtain ⟨pause, same⟩ := after n spent out stop
  refine ⟨pause, fun s => (same s).trans ?_⟩
  simp only [Possible, List.flatten_nil, snapshot, List.mem_reverse, List.mem_map]
  constructor
  · rintro ⟨k, hk, path⟩
    exact ⟨(checkpoint buf k), ⟨k, hk, rfl⟩, (checkpoint_iff (tail k hk) (all k hk) _ rfl rfl).mpr path⟩
  · rintro ⟨_, ⟨k, hk, rfl⟩, path⟩
    exact ⟨k, hk, (checkpoint_iff (tail k hk) (all k hk) _ rfl rfl).mp path⟩

theorem initial (e : Engine) : Paused e [] [.visit ⟨[(0, 0)], [], []⟩] :=
  ⟨⟨List.forall_mem_singleton.mpr ⟨.root, ⟨[], rfl⟩, trivial⟩, by simp⟩, rfl⟩

def Complete (e : Engine) (err : Nat) : Prop :=
  ∀ (w : Window) (parts : List (List Nat)),
    Suspends e err [] [.visit ⟨[(0, 0)], [], []⟩] w parts
      (Reads e.control [(0, 0)] parts.flatten)

theorem complete (ok : e.safe) (err : Nat) : Complete e err := by
  intro w parts
  simpa [Suspends, Possible, From] using restart ok (initial e).1 err w parts

/-- No assumption about externally supplied checkpoints is needed here.
    This covers arbitrary partitions, empty refills and preview windows
    of the syntax-only DFS up to its first pause at the end of the prefix. -/
theorem paused (ok : e.safe) {parts : List (List Nat)} {n spent : Nat} {jobs : List Job}
    (stop : suspend e.control w n [.visit ⟨[(0, 0)], [], []⟩] parts = some (spent, jobs))
    (err : Nat) :
    let x := snapshot parts.flatten jobs
    e.Ready x ∧ ∀ s, Current e.control err x s ↔ Reads e.control [(0, 0)] parts.flatten s := by
  have result := (complete ok err w parts).2 n spent jobs stop
  simp only [List.nil_append] at result
  exact ⟨result.1.ready, result.2⟩

private theorem lateLast (rs : List Nat) (before after : List Move)
    (eq : rs.map Move.reduce ++ [.shift] = before ++ .shift :: after) : after = [] := by
  induction before generalizing rs with
  | nil =>
    cases rs
    all_goals simp_all
  | cons _ xs ih =>
    cases rs with
    | nil =>
      simp at eq
    | cons i rs =>
      simp only [List.map_cons, List.cons_append, List.cons.injEq] at eq
      exact ih rs eq.2

/-- A cursor saved after an actual choice has no early shift left.
    The pending reduction stack and delayed-shift bit encode the exact
    ordered suffix, including repeated production IDs. -/
theorem pending_order {p : Plan} {before : List Move} {m : Move} {cursor : Cursor}
    (eq : order p = before ++ m :: expose cursor) : rest (pending cursor) = expose cursor := by
  rcases cursor with _ | ⟨act, todo⟩
  · rfl
  cases act with
  | reduce =>
    cases h : todo.late
    all_goals simp [expose, pending, rest, h]
  | shift =>
    have tail : Move.shift ∈ (order p).tail := by
      rw [eq]
      cases before
      all_goals simp [expose]
    have last : rest todo = [] := by
      have yes := shift_in_order.mp (List.mem_of_mem_tail tail)
      by_cases first : p.first = true
      · simp [order, yes, first] at tail
      exact lateLast p.rules (before ++ [m]) (rest todo) (by simpa [order, yes, first, expose] using eq)
    rcases todo with ⟨ids, b⟩
    cases b
    all_goals simp [expose, rest, pending] at last ⊢
    simp [last]

def Stored (t : Machine) (x : Snapshot) :=
  ∀ c ∈ x.saved, ∃ pre a tail p before m,
    x.buffer = pre ++ a :: tail ∧ c.index = x.base + pre.length ∧ c.kind = .pending p ∧
    choices t c.stack a = before ++ m :: rest p

theorem Paused.stored (h : Paused e buf js) : Stored e.control (snapshot buf js) := by
  intro cp mem
  rcases js with _ | ⟨head, js⟩
  · simp [snapshot] at mem
  cases head with
  | choose =>
    simp [snapshot] at mem
  | visit c =>
    simp only [snapshot, List.mem_reverse, List.mem_map] at mem
    obtain ⟨j, hj, rfl⟩ := mem
    have good := h.1.1 j (List.mem_cons_of_mem (Job.visit c) hj)
    have sib : saved e.control j := by
      exact h.1.2 j hj
    rcases j with _ | ⟨⟨stack, _ | ⟨a, tail⟩, hist⟩, cursor⟩
    · contradiction
    · exact absurd rfl good.2.2.1
    obtain ⟨pre, input⟩ := good.2.1
    change buf = pre ++ ((a :: tail) ++ []) at input
    rw [List.append_nil] at input
    obtain ⟨before, m, prior⟩ := sib
    refine ⟨pre, a, tail, pending cursor, before, m, input, by simp [snapshot, checkpoint, input], rfl, ?_⟩
    rw [pending_order prior, ← prior]
    cases stack
    all_goals rfl

/-- Removing a prefix preserves the exact input position and pending
    suffix of every retained checkpoint, in the new coordinates. -/
theorem Stored.compact {t : Machine} {x : Snapshot} {n : Nat} (h : Stored t x)
    (drop : x.canDrop n = true) (base : Nat) :
    Stored t (x.compact n base) := by
  intro cp mem
  obtain ⟨c, hc, rfl⟩ := List.mem_map.mp mem
  obtain ⟨inSaved, live⟩ := List.mem_filter.mp hc
  obtain ⟨pre, a, tail, p, before, m, input, idx, kind, suffix⟩ := h c inSaved
  have bound := List.all_eq_true.mp drop c inSaved
  simp only [live, Bool.not_true, Bool.false_or, decide_eq_true_eq, idx] at bound
  refine ⟨pre.drop n, a, tail, p, before, m, ?_, ?_, kind, suffix⟩
  · simp only [Snapshot.compact, input, List.drop_append_of_le_length (show n ≤ pre.length by omega)]
  · simp [Snapshot.compact, idx]
    omega

/-- A column with at most one choice cannot have an untried sibling
    at the first buffer position. -/
theorem Stored.drop_start {t : Machine} {x : Snapshot} {a : Nat} {xs : List Nat}
    (h : Stored t x) (first : x.buffer = a :: xs)
    (single : ∀ s, (choices t s a).length ≤ 1) : x.canDrop 1 = true := by
  apply List.all_eq_true.mpr
  intro cp mem
  obtain ⟨pre, b, tail, p, before, m, input, idx, kind, suffix⟩ := h cp mem
  by_cases live : cp.pending = true
  · simp only [live, Bool.not_true, Bool.false_or, decide_eq_true_eq, idx]
    cases pre with
    | cons =>
      simp
    | nil =>
      simp only [List.nil_append, first, List.cons.injEq] at input
      have limit := single cp.stack
      rw [input.1, suffix, List.length_append, List.length_cons] at limit
      have nonempty : rest p ≠ [] := by
        simpa [Checkpoint.pending, kind] using live
      cases rem : rest p with
      | nil =>
        exact absurd rem nonempty
      | cons =>
        simp [rem] at limit
        omega
  · simp [live]

structure Incremental (e : Engine) (err : Nat) : Prop where
  first : Complete e err
  stored : ∀ buf js, Paused e buf js → Stored e.control (snapshot buf js)
  extend : ∀ buf js, Paused e buf js → e.Ready (snapshot buf js) ∧
    ∀ w parts, Suspends e err buf js w parts (fun s =>
      ∃ u, Current e.control err (snapshot buf js) u ∧ Reads e.control u parts.flatten s)
  discard : ∀ buf c js, Paused e buf (.visit c :: js) → ∀ w,
    let x := snapshot buf (.visit c :: js)
    Suspends e err buf js w [] (fun s => ∃ cp ∈ x.saved, Resumed e.control err x cp s)

theorem incremental (ok : e.safe) (err : Nat) : Incremental e err where
  first := complete ok err
  stored _ _ h := h.stored
  extend _ _ h := ⟨h.ready, h.extend ok err⟩
  discard _ _ _ h := h.discard ok err

end RustyLR.Queries.Online
