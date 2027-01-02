import RustyLR.RecoveryCheckpoint

/-! Boundary observations emitted by the Rust verification fixture. -/
namespace RustyLR.Recovery.Checkpoint
open Storage

abbrev Frames := List Nat × Nat
abbrev Gate := Nat × List Frames

structure Cut where
  node : Nat
  keep : Nat
  popped : Nat
  routes : List (List Nat × DFS.Position)
  after : Path
  saved : List Path
  deriving Lean.FromJson

structure Snapshot where
  active : Path
  saved : List Saved
  start : Nat
  next : Nat
  buffer : List Nat
  resumed : List Resumed
  alternatives : List Frames
  cut : Option Cut
  deriving Lean.FromJson

def frames (s : Stack) : Frames :=
  let positions := s.map unpack
  (erase positions, (positions.headD (0, 0)).2)

def physical (p : Path) : Frames := (raw p, offset p)

def Snapshot.observed (s : Snapshot) (e : Env) :=
  e.stack s.active :: s.alternatives.map fun v => (decode e.width v.1).map pack

/-- The observation at the real recover_terminal call includes precisely
    the candidate list in encounter order, even if recovery later fails. -/
def gate (e : Env) (enabled : Bool) (k : Nat) (sym : Encoding.Symbol)
    (stacks : List Stack) : Option (List Gate) := do
  match ← choose e.probe enabled sym stacks with
  | .ordinary _ => return []
  | .panic ss => return [(k, ss.map frames)]

theorem restored_gate {s : Snapshot} {e : Env} {jobs : List Job}
    (log : drain s.saved.reverse s.resumed = some jobs)
    (replayed : collect (restore e s.start s.buffer) (s.saved.reverse.flatMap Saved.jobs) =
      some (s.observed e).tail) (enabled : Bool) (sym : Encoding.Symbol) (ss : List Stack) :
    inspect e.probe enabled sym [] (frontier e s.start s.buffer s.active jobs) = .panic ss ↔
      s.observed e = ss ∧ enabled = true ∧ sym.1 = 0 ∧
      ∀ stack ∈ ss, let c := Table.request (Table.terminal e.count sym) stack
                    DFS.covered e.machine (e.depth + 1) c = true ∧ ¬ ∃ ms, DFS.Exec e.machine c ms := by
  rw [Env.probe, Table.gate, frontier_eq log, replayed]
  by_cases eq : s.observed e = ss
  · subst ss
    simp [Snapshot.observed]
  · unfold Snapshot.observed at eq
    simp [eq, Snapshot.observed]

/-- Search stops at the first *complete* plan, before semantic filtering. -/
theorem nearest {p : Probe} {s : Stack} {k : Nat} {r : Route} {out : List (Nat × Route)}
    (ok : unwind p s = some out) (hit : (k, r) ∈ out) :
    (∀ i < k, p errorToken (s.drop i) = some []) ∧
    ∃ rs, p errorToken (s.drop k) = some rs ∧ r ∈ rs ∧ out.map Prod.snd = rs := by
  induction s generalizing k out with
  | nil =>
    cases ok
    contradiction
  | cons q xs ih =>
    cases top : p errorToken (q :: xs) with
    | none =>
      simp [unwind, top] at ok
    | some rs =>
      cases rs with
      | nil =>
        simp [unwind, top, Option.bind_eq_some_iff] at ok
        obtain ⟨lower, done, rfl⟩ := ok
        obtain ⟨⟨n, a⟩, mem, eq⟩ := List.mem_map.mp hit
        cases eq
        obtain ⟨miss, found⟩ := ih done mem
        refine ⟨?_, by simpa [Function.comp_def] using found⟩
        intro i lt
        cases i with
        | zero =>
          exact top
        | succ i =>
          simpa using miss i (by omega)
      | cons a as =>
        simp [unwind, top, -List.map_cons] at ok
        subst out
        obtain ⟨_, mem, eq⟩ := List.mem_map.mp hit
        cases eq
        exact ⟨by simp, (a :: as), top, mem, by simp [Function.comp_def]⟩

def Cut.parent (c : Cut) := (c.after[1]?.map Segment.id).getD 0

/-- Reconstruct the three successful exits of unwind_node_preserving_shared.
    A freed child may supply the ID of the new parent. Only nodes still
    reachable from another checkpoint are excluded from reuse here. -/
def layout (s : Snapshot) (c : Cut) : Bool := Id.run do
  let n :: ns := atNode c.node s.active | return false
  let paths := s.saved.map Saved.path
  let kept := n.states.take c.keep
  if paths.all (fun p => (atNode c.node p).isEmpty) then
    return c.after == {n with states := kept, offset := 0} :: ns
  let child :: _ := c.after | return false
  let fresh := fun id => paths.all fun p => p.all (·.id != id)
  unless fresh child.id do return false
  let empty : Segment := ⟨child.id, [], 0, 0⟩
  if c.keep == n.states.length then return c.after == empty :: n :: ns
  return fresh c.parent && c.after == empty :: ⟨c.parent, kept, 0, 0⟩ :: ns

/-- Reconstruct each stored path, including its segment boundaries.
    Preservation of its logical contents follows from split_shared. -/
def retained (s : Snapshot) (c : Cut) : Bool :=
  retain c.node c.keep s.active == some (c.popped, raw c.after) &&
  offset c.after == 0 &&
  c.saved == s.saved.map (fun cp => reparent c.node c.keep c.parent cp.path)

theorem retained_sound {s : Snapshot} {c : Cut} (ok : retained s c = true) (e : Env) :
    c.popped < (raw s.active).length ∧
    e.stack c.after = (e.stack s.active).drop c.popped ∧ offset c.after = 0 ∧
    c.saved.map e.stack = s.saved.map (fun cp => e.stack cp.path) := by
  simp only [retained, Bool.and_eq_true, beq_iff_eq] at ok
  obtain ⟨⟨keep, zero⟩, same⟩ := ok
  obtain ⟨lt, drop⟩ := retain_drop keep
  refine ⟨lt, ?_, zero, ?_⟩
  · simp only [Env.stack, drop, decode_drop _ (raw s.active) (Nat.le_of_lt lt), List.map_drop]
  · rw [same, List.map_map]
    apply List.map_congr_left
    intro cp _
    simp only [Function.comp_apply, Env.stack, (split_shared c.node c.keep c.parent cp.path).1]

/-- Join the Rust target (node, local length) to the first syntactically
    feedable prefix in the decoded DFS machine. Every more recent frame
    is excluded by the absence of *any* successful DFS execution. -/
theorem cut_sound {s : Snapshot} {c : Cut} {e : Env} {r : Route} {out : List (Nat × Route)}
    (ok : retained s c = true)
    (search : unwind e.probe (e.stack s.active) = some out) (hit : (c.popped, r) ∈ out) :
    (∀ i < c.popped, ¬ ∃ ms, DFS.Exec e.machine
      (Table.request e.count ((e.stack s.active).drop i)) ms) ∧
    ∃ rs, e.probe errorToken (e.stack c.after) = some rs ∧ r ∈ rs ∧ out.map Prod.snd = rs := by
  obtain ⟨miss, found⟩ := nearest search hit
  rw [(retained_sound ok e).2.1]
  exact ⟨fun i lt => (Table.query_empty.mp (miss i lt)).2, found⟩

/-- Read a physical path including its cursor, and validate that the
    reconstructed stack belongs to the checked predecessor graph. -/
def framesOK (w : Width) (g : DFS.Ranking) (v : Frames) : Bool :=
  !v.1.isEmpty && v.2 == cursor w v.1 && fits g (decode w v.1)

def pathOK (e : Env) (g : DFS.Ranking) (cs : List Saved) (p : Path) : Bool :=
  framesOK e.width g (physical p) && decide (p.map (·.id)).Nodup &&
    p.all fun n => n.pins == pins cs n.id

/-- A delayed shift is restored with zero offset and FoldAction::None. -/
def shiftOK (src : Encoding.Source) (cfg : DFS.Config) (sym : Encoding.Symbol)
    (target : Target) : Bool := Id.run do
  let some shift := target | return true
  let (q, 0) :: _ := cfg.stack | return false
  let some row := src.states[q]? | return false
  return row.shifts.any fun edge =>
    edge.term == sym && (edge.dst, edge.push) == shift && edge.fold == #[0, 0, 0]

/-- A saved cursor must be a proper nonempty suffix of the syntactically
    viable siblings. A parked panic candidate must have missed on the
    real lookahead at its saved position. -/
def choiceOK (src : Encoding.Source) (e : Env) (look : Encoding.Symbol) (c : Saved) : Bool :=
  if c.kind == .panic then
    look.1 == 0 && c.rules.isEmpty && c.shift.isNone && c.span.isNone &&
      e.probe look (e.stack c.path) == some []
  else
    let sym := if c.kind == .error then errorToken else look
    let cfg := Table.request (Table.terminal e.count sym) (e.stack c.path)
    (if c.kind == .error then look.1 == 0 else c.span.isNone) &&
      shiftOK src cfg sym c.shift && siblings e.machine e.depth cfg c.cursor

def Eligible (e : Env) (look : Encoding.Symbol) (j : Job) : Prop :=
  let sym := if j.kind == .error then errorToken else look
  let cfg := Table.request (Table.terminal e.count sym) (e.stack j.path)
  if j.kind == .panic then
    look.1 = 0 ∧ j.move = none ∧ ¬ ∃ ms, DFS.Exec e.machine cfg ms
  else
    (j.kind = .error → look.1 = 0) ∧
      ∃ m ms, j.move = some m ∧ DFS.Exec e.machine cfg (m :: ms)

theorem choice_sound {src : Encoding.Source} {e : Env} {look : Encoding.Symbol} {c : Saved}
    (ok : choiceOK src e look c = true) :
    c.jobs ≠ [] ∧ ∀ j ∈ c.jobs, Eligible e look j := by
  unfold choiceOK at ok
  split at ok
  · rename_i kind
    simp only [Bool.and_eq_true, beq_iff_eq] at ok
    have miss := (Table.query_empty.mp ok.2).2
    simp [Saved.jobs, beq_iff_eq.mp kind, Eligible, Saved.job, ok.1.1.1.1, not_exists.mp miss]
  · rename_i kind
    simp only [Bool.and_eq_true] at ok
    have live := ok.2
    simp only [siblings, Bool.and_eq_true] at ok
    simp only [Saved.jobs, kind]
    refine ⟨by simpa using ok.2.1.1.2, ?_⟩
    intro j mem
    obtain ⟨m, hit, rfl⟩ := List.mem_map.mp mem
    obtain ⟨ms, run⟩ := sibling_exec live hit
    simp only [Eligible, Saved.job, kind]
    refine ⟨fun err => ?_, m, ms, rfl, run⟩
    simpa [err] using ok.1.1

def savedOK (src : Encoding.Source) (e : Env) (s : Snapshot) (c : Saved) : Bool := Id.run do
  unless s.start ≤ c.index && c.index < s.next do return false
  if let some span := c.span then
    let some (beginPos, endPos) := span.bounds | return false
    unless beginPos ≤ endPos do return false
  let some a := s.buffer[c.index - s.start]? | return false
  return choiceOK src e (0, a) c

/-- The saved index selects the lookahead, even when the driver is
    already processing a later token. Only an ordinary job can start at EOF. -/
def checkStep (src : Encoding.Source) (e : Env) (g : DFS.Ranking) (word : List Nat)
    (s : Step) : Bool :=
  let pool := coherent e.width (s.before.map Saved.path) && coherent e.width (s.after.map Saved.path)
  let ordered := decide ((s.before.map Saved.index).Pairwise (· ≤ ·))
  pool && ordered && (s.matchesPop && s.position ≤ word.length &&
    s.before.all fun c => c.index ≤ s.position && pathOK e g s.before c.path &&
      choiceOK src e (DFS.symbol src (word[c.index]?.getD (src.terminals + 1))) c)

private theorem job_fields {c : Saved} {j : Job} (mem : j ∈ c.jobs) :
    j.index = c.index ∧ j.path = c.path := by
  unfold Saved.jobs at mem
  split at mem
  · rw [List.mem_singleton.mp mem]
    exact ⟨rfl, rfl⟩
  · obtain ⟨_, _, rfl⟩ := List.mem_map.mp mem
    exact ⟨rfl, rfl⟩

/-- A live pop consumes exactly one eligible job and preserves the
    complete order of the remaining controls and decoded stacks. -/
theorem checked_step {src : Encoding.Source} {e : Env} {r : DFS.Ranking} {word : List Nat}
    {s : Step}
    (ok : checkStep src e (restrict e.width r) word s = true) :
    ∃ j, j.index ≤ s.position ∧ s.position ≤ word.length ∧ j.view = s.event.view ∧
      DFS.Ranking.Valid (restrict e.width r) ((e.stack j.path).map unpack) ∧
      Eligible e (DFS.symbol src (word[j.index]?.getD (src.terminals + 1))) j ∧
      (s.before.reverse.flatMap Saved.jobs).map (Job.control e) =
        j.control e :: (s.after.reverse.flatMap Saved.jobs).map (Job.control e) := by
  simp only [checkStep, List.all_eq_true, Bool.and_eq_true, decide_eq_true_eq] at ok
  obtain ⟨_, ok⟩ := ok
  obtain ⟨c, older, j, tail, before, post, order, action, _⟩ := step_sound ok.1.1
  have mem : c ∈ s.before := by
    apply List.mem_reverse.mp
    rw [before]
    simp
  obtain ⟨⟨le, path⟩, choice⟩ := ok.2 c mem
  obtain ⟨live, legal⟩ := choice_sound choice
  have job : j ∈ c.jobs := by
    rw [before, List.flatMap_cons] at order
    cases h : c.jobs with
    | nil =>
      contradiction
    | cons a rest =>
      rw [h, List.cons_append] at order
      exact List.mem_cons.mpr (.inl (List.cons.inj order).1.symm)
  obtain ⟨idx, stack⟩ := job_fields job
  simp only [pathOK, framesOK, physical, Bool.and_eq_true] at path
  have valid := fits_sound path.1.1.2
  refine ⟨j, idx ▸ le, ok.1.2, action.symm, ?_, ?_, ?_⟩
  · rw [stack, Env.stack, (represented valid).2]
    exact valid
  · rw [idx]
    exact legal j job
  · rw [order, post, List.map_cons, repin_order]

def queued (e : Env) (cs : List Saved) :=
  (cs.reverse.flatMap Saved.jobs).map (Job.control e)

/-- Between two live calls the driver may park fresh work ahead of the
    entire old queue. Compare decoded controls, since a shared segment
    may have split. Only check exhaustion when the iterator ran to the end. -/
def schedule (e : Env) : Nat → List (View × Stack) → List Step → Bool
  | _, waiting, [] => waiting.isEmpty
  | pos, waiting, s :: ss =>
    let now := queued e s.before
    pos ≤ s.position && now.drop (now.length - waiting.length) == waiting &&
      schedule e s.position (queued e s.after) ss

/-- Every pending occurrence at every observed pop appears in the
    remainder of the log in DFS order. Sublist allows new work in between
    but requires distinct events even for identical saved controls. -/
theorem checked_log {src : Encoding.Source} {e : Env} {r : DFS.Ranking} {word : List Nat}
    {steps : List Step} {i : Nat} {waiting : List (View × Stack)}
    (valid : steps.all (checkStep src e (restrict e.width r) word) = true)
    (ok : schedule e i waiting steps = true) :
    (waiting.map Prod.fst).Sublist (steps.map (·.event.view)) ∧
    ∀ pre s later, steps = pre ++ s :: later →
      ((queued e s.before).map Prod.fst).Sublist ((s :: later).map (·.event.view)) := by
  induction steps generalizing i waiting with
  | nil =>
    simp [schedule] at ok
    simp [ok]
  | cons s ss ih =>
    simp only [schedule, Bool.and_eq_true, beq_iff_eq] at ok
    rw [List.all_cons, Bool.and_eq_true] at valid
    obtain ⟨step, good⟩ := valid
    obtain ⟨tail, more⟩ := ih good ok.2
    obtain ⟨j, _, _, event, _, _, first⟩ := checked_step step
    have current : ((queued e s.before).map Prod.fst).Sublist ((s :: ss).map (·.event.view)) := by
      rw [queued, first, List.map_cons, List.map_cons, Job.control]
      simp only [event]
      exact .cons_cons s.event.view tail
    refine ⟨?_, ?_⟩
    · rw [← ok.1.2]
      exact (List.drop_sublist _ (queued e s.before)).map Prod.fst |>.trans current
    · rintro (_ | ⟨a, pre⟩) x later eq
      · cases eq
        exact current
      · exact more pre x later (List.cons.inj eq).2

def route (e : Env) (r : Route) : Option (List Nat × DFS.Position) := do
  let after ← DFS.transition e.machine (Table.request e.count r.2) .shift
  return (r.1, ← after.stack.head?)

/-- Compare the real find_panic_unwind_target and the mutation on a clone
    even at boundaries where the next ordinary token would not panic. -/
def checkCut (e : Env) (g : DFS.Ranking) (s : Snapshot) : Except String Unit := do
  let some out := unwind e.probe (e.stack s.active) | throw "incomplete unwind"
  match s.cut, out with
  | none, [] => return
  | some c, _ :: _ =>
    unless retained s c && pathOK e g s.saved c.after &&
        c.saved.all (pathOK e g s.saved) &&
        (layout s c && coherent e.width (c.after :: c.saved)) do
      throw "invalid retained stack or modified checkpoint"
    unless out.all (·.1 == c.popped) && (out.map Prod.snd).mapM (route e) == some c.routes do
      throw "wrong recovery target or plan order"
  | _, _ => throw "wrong recovery target availability"

def checkBoundary (src : Encoding.Source) (e : Env) (g : DFS.Ranking) (enabled : Bool)
    (word : List Nat) (s : Snapshot) : Except String Unit := do
  let indices := s.saved.map Saved.index
  let stored := word.all (· < src.terminals) && s.start == (indices.head?.getD s.next) &&
    decide (indices.Pairwise (· ≤ ·))
  unless s.next == word.length && stored && s.buffer == word.drop s.start &&
      s.saved.all (savedOK src e s) do throw "invalid replay buffer or saved cursor"
  unless pathOK e g s.saved s.active && s.saved.all (fun c => pathOK e g s.saved c.path) &&
      s.alternatives.all (framesOK e.width g) do throw "invalid path, pin count or chain offset"
  unless coherent e.width (s.active :: s.saved.map Saved.path) do throw "inconsistent shared path"
  let some jobs := drain s.saved.reverse s.resumed | throw "wrong checkpoint resume log"
  let live := frontier e s.start s.buffer s.active jobs
  unless live.drain == some (s.observed e) do throw "wrong buffered replay"
  let root := Pending.one (Move.normal, [0])
  let expected := replay e.probe e.act enabled ((3, 0) :: word.map (0, ·)) root
  unless (expected.map Prod.snd).drain == some (s.observed e) do
    throw "wrong order or multiplicity at token boundary"
  checkCut e g s

def Snapshot.candidates (s : Snapshot) : List Frames := physical s.active :: s.alternatives

/-- Invert a successful check, keeping the Rust log and the replay from
    the virtual start separate. Neither is an assumed input frontier. -/
theorem boundary_sound {src : Encoding.Source} {e : Env} {g : DFS.Ranking} {enabled : Bool}
    {word : List Nat} {s : Snapshot}
    (ok : checkBoundary src e g enabled word s = .ok ()) :
    s.next = word.length ∧ s.buffer = word.drop s.start ∧
    s.candidates.all (framesOK e.width g) = true ∧ checkCut e g s = .ok () ∧
    ∃ jobs, drain s.saved.reverse s.resumed = some jobs ∧ jobs = s.saved.reverse.flatMap Saved.jobs ∧
      (frontier e s.start s.buffer s.active jobs).drain = some (s.observed e) ∧
      ((replay e.probe e.act enabled ((3, 0) :: word.map (0, ·)) (.one (.normal, [0]))).map
        Prod.snd).drain = some (s.observed e) := by
  simp only [checkBoundary, bind, Except.bind] at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i buf
  split at ok
  case isFalse =>
    contradiction
  rename_i paths
  split at ok
  case isFalse =>
    contradiction
  split at ok
  all_goals try contradiction
  rename_i jobs log
  split at ok
  case isFalse =>
    contradiction
  rename_i live
  split at ok
  case isFalse =>
    contradiction
  rename_i expected
  simp only [Bool.and_eq_true, beq_iff_eq] at buf paths live expected
  refine ⟨buf.1.1.1, buf.1.2, ?_, ok, jobs, log, (drain_order log).1, live, expected⟩
  simp only [Snapshot.candidates, List.all_cons, Bool.and_eq_true]
  simp only [pathOK, Bool.and_eq_true] at paths
  exact ⟨paths.1.1.1.1, paths.2⟩

theorem cut_checked {s : Snapshot} {c : Cut} {e : Env} {g : DFS.Ranking}
    (ok : checkCut e g s = .ok ()) (found : s.cut = some c) :
    retained s c = true ∧
    ∃ r out, unwind e.probe (e.stack s.active) = some out ∧ (c.popped, r) ∈ out ∧
      (out.map Prod.snd).mapM (route e) = some c.routes := by
  cases h : unwind e.probe (e.stack s.active) with
  | none =>
    simp [checkCut, h] at ok
  | some out =>
    cases out with
    | nil =>
      simp [checkCut, h, found] at ok
    | cons a as =>
      simp only [checkCut, h, found, bind, Except.bind] at ok
      split at ok
      case isFalse =>
        contradiction
      rename_i kept
      split at ok
      case isFalse =>
        contradiction
      rename_i ordered
      simp only [Bool.and_eq_true, beq_iff_eq, List.all_cons] at kept ordered
      exact ⟨kept.1.1.1, a.2, (a :: as), rfl, List.mem_cons.mpr (.inl (by rw [← ordered.1.1])), ordered.2⟩

/-- Read the actual error-plan arena in sibling order. Its entire
    sequence of reduction lists and shift targets agrees with the DFS
    iterator for every preview window, including repeated visits. -/
theorem checked_routes {src : Encoding.Source} {e : Env} {g : DFS.Ranking} {enabled : Bool}
    {word : List Nat} {s : Snapshot} {c : Cut}
    (ok : checkBoundary src e g enabled word s = .ok ()) (found : s.cut = some c) :
    let cfg := Table.request e.count (e.stack c.after)
    ∃ traces, (∀ w older, DFS.Runs e.machine w (.visit cfg :: older) traces older) ∧
      (traces.map (Table.project e.machine cfg)).mapM (route e) = some c.routes := by
  obtain ⟨kept, r, out, search, mem, log⟩ := cut_checked (boundary_sound ok).2.2.2.1 found
  obtain ⟨_, rs, plan, _, order⟩ := cut_sound kept search mem
  rw [order] at log
  let cfg := Table.request e.count (e.stack c.after)
  change Table.query e.machine (e.depth + 1) cfg = some rs at plan
  unfold Table.query at plan
  split at plan
  · rename_i covered
    cases plan
    exact ⟨_, fun w => DFS.enumerate e.machine w cfg (e.depth + 1) covered, log⟩
  · contradiction

theorem observed_valid {r : DFS.Ranking} {s : Snapshot} {e : Env}
    (ok : s.candidates.all (framesOK e.width (restrict e.width r)) = true) :
    (s.observed e).map frames = s.candidates ∧
    ∀ x ∈ s.observed e, DFS.Ranking.Valid (restrict e.width r) (x.map unpack) := by
  let read := fun v : Frames => (decode e.width v.1).map pack
  have eq : s.observed e = s.candidates.map read := by
    exact rfl
  have each (v : Frames) (mem : v ∈ s.candidates) :
      frames (read v) = v ∧ DFS.Ranking.Valid (restrict e.width r) ((read v).map unpack) := by
    have path := List.all_eq_true.mp ok v mem
    simp only [framesOK, Bool.and_eq_true, beq_iff_eq] at path
    have valid := fits_sound path.2
    have back : (read v).map unpack = decode e.width v.1 := by
      exact (represented valid).2
    rw [back]
    refine ⟨?_, valid⟩
    simp only [frames, back, erase_decode]
    exact Prod.ext rfl path.1.2.symm
  rw [eq, List.map_map]
  constructor
  · exact List.map_congr_left (g := id) (fun v mem => (each v mem).1) |>.trans (List.map_id s.candidates)
  · intro x mem
    obtain ⟨v, seen, rfl⟩ := List.mem_map.mp mem
    exact (each v seen).2

def environment (src : Encoding.Source) (t : DFS.Table) (depth : Nat) (allow : Permit) : Env :=
  ⟨t.indexed, src.terminals, width src, depth, allow⟩

private theorem emitted {e : Env} {enabled : Bool} {k : Nat} {sym : Encoding.Symbol}
    {ss : List Stack} {i : Nat} {candidates : List Frames} :
    gate e enabled k sym ss = some [(i, candidates)] ↔
    k = i ∧ ss.map frames = candidates ∧ enabled = true ∧ sym.1 = 0 ∧ ss ≠ [] ∧
    collect (e.probe sym) ss = some [] := by
  cases h : collect (e.probe sym) ss with
  | none =>
    simp [gate, choose, h]
  | some rs =>
    simp only [gate, choose, h, bind, Option.bind, pure]
    cases enabled
    all_goals cases ss
    all_goals cases rs
    all_goals by_cases real : sym.1 = 0
    all_goals simp [real]

/-- Tie the runtime hook's observable record to #288's DFS.Exec on the
    *decoded* program. The logical bottom is removed from every occurrence.
    The input index is absolute. Error, EOF and start never open the gate. -/
theorem checked_gate {p : Encoding.Payload} {t : DFS.Table} {r : DFS.Ranking} {depth : Nat}
    {allow : Permit} {enabled : Bool} {word : List Nat} {s : Snapshot}
    (load : Table.load p = .ok (t, r))
    (ok : checkBoundary p.source (environment p.source t depth allow)
      (Table.graph p.source r) enabled word s = .ok ()) (a i : Nat) (candidates : List Frames) :
    ∃ m, Encoding.logical p = .ok m ∧ DFS.decodeProgram p m = .ok (DFS.reference m) ∧
    t = DFS.table p.source (DFS.reference m) ∧
    let e := environment p.source t depth allow
    (gate e enabled s.next (DFS.symbol p.source a) (s.observed e) = some [(i, candidates)] ↔
      word.length = i ∧ s.candidates = candidates ∧ enabled = true ∧ a < p.source.terminals ∧
      ∀ stack ∈ s.observed e, let c := Table.request a stack
                              DFS.covered t.machine (depth + 1) c = true ∧
                              ¬ ∃ ms, DFS.Exec t.machine c ms) := by
  obtain ⟨m, logical, decoded, eq⟩ := (Table.load_sound load).2.1
  refine ⟨m, logical, decoded, eq, ?_⟩
  obtain ⟨next, _, stack, _, _⟩ := boundary_sound ok
  have same := (observed_valid stack).1
  have real : (DFS.symbol p.source a).1 = 0 ↔ a < p.source.terminals := by
    unfold DFS.symbol
    -- Only the first range encodes an ordinary input token.
    split
    · rename_i ordinary
      simp [ordinary]
    · rename_i special
      split
      · simp [special]
      split
      · simp [special]
      · simp [special]
  have ne : s.observed (environment p.source t depth allow) ≠ [] := by
    simp [Snapshot.observed]
  simp only [emitted, next, same, real, and_iff_right ne, Table.empty_collect]
  simp only [Env.probe, Table.probe, Table.query_empty, environment, Table.symbol, DFS.Table.indexed_eq]

/-- For each observed stack and any lookahead, including error and EOF,
    the extra graph check guarantees existence of a sufficient depth and
    the same order as the DFS iterator. No fixed fuel is claimed sufficient. -/
theorem checked_search {p : Encoding.Payload} {t : DFS.Table} {r : DFS.Ranking} {depth : Nat}
    {allow : Permit} {enabled : Bool} {word : List Nat} {s : Snapshot}
    (load : Table.load p = .ok (t, r))
    (ok : checkBoundary p.source (environment p.source t depth allow)
      (Table.graph p.source r) enabled word s = .ok ()) :
    DFS.Ordered p ∧ ∀ stack ∈ s.observed (environment p.source t depth allow), ∀ a,
    let c := Table.request a stack
    ∃ n traces, Table.query t.machine n c = some (traces.map (Table.project t.machine c)) ∧
      (∀ d ≥ n, DFS.paths t.machine d c = traces) ∧
      ∀ w older, DFS.Runs t.machine w (.visit c :: older) traces older := by
  obtain ⟨ordered, _, graph, _⟩ := Table.load_sound load
  have paths := (boundary_sound ok).2.2.1
  refine ⟨ordered, ?_⟩
  intro x mem a
  exact Table.ordered graph (Table.request a x) ((observed_valid paths).2 x mem)

/-- In particular the actual u16 saturating subtraction used for a
    retained node is exact at the chosen row, even after a long pop. -/
theorem checked_unwind {p : Encoding.Payload} {t : DFS.Table} {ranking : DFS.Ranking}
    {depth : Nat} {allow : Permit} {enabled : Bool} {word : List Nat} {s : Snapshot} {c : Cut}
    (load : Table.load p = .ok (t, ranking))
    (ok : checkBoundary p.source (environment p.source t depth allow)
      (Table.graph p.source ranking) enabled word s = .ok ()) (found : s.cut = some c) :
    let e := environment p.source t depth allow
    offset s.active - min c.popped 65535 = 0 ∧
    e.stack c.after = (e.stack s.active).drop c.popped ∧
    c.saved.map e.stack = s.saved.map (fun cp => e.stack cp.path) ∧
    (∀ i < c.popped, ¬ ∃ ms, DFS.Exec t.machine
      (Table.request p.source.terminals ((e.stack s.active).drop i)) ms) ∧
    ∃ ms, DFS.Exec t.machine (Table.request p.source.terminals (e.stack c.after)) ms := by
  let e := environment p.source t depth allow
  have rows := (Table.load_sound load).2.2.2

  -- Recover the selected cut and the failed probes before it.
  obtain ⟨_, _, paths, cuts, _⟩ := boundary_sound ok
  obtain ⟨kept, r, out, search, mem, _⟩ := cut_checked cuts found
  obtain ⟨lt, drop, _, saved⟩ := retained_sound kept e
  obtain ⟨miss, rs, plan, hit, _⟩ := cut_sound kept search mem
  have machine : e.machine = t.machine := by
    exact DFS.Table.indexed_eq t
  change ∀ i < c.popped, ¬ ∃ ms, DFS.Exec e.machine _ ms at miss
  rw [machine] at miss
  have query : Table.query t.machine (depth + 1)
      (Table.request p.source.terminals (e.stack c.after)) = some rs := by
    rw [← machine]
    exact plan

  -- Relate the retained physical node to the logical stack after popping.
  refine ⟨?_, drop, saved, miss, ?_⟩
  · simp only [Snapshot.candidates, List.all_cons, framesOK, physical, Bool.and_eq_true,
      beq_iff_eq] at paths
    have valid := fits_sound paths.1.2
    have cap := cursor_bound valid
    have retained_node : retain c.node c.keep s.active = some (c.popped, raw c.after) := by
      simp only [retained, Bool.and_eq_true, beq_iff_eq] at kept
      exact kept.1.1
    have raw_drop := (retain_drop retained_node).2
    have post : DFS.Ranking.Valid (Table.graph p.source ranking) (decode e.width (raw c.after)) := by
      rw [raw_drop, decode_drop e.width (raw s.active) (Nat.le_of_lt lt)]
      apply valid_drop valid
      simp
      omega

    -- A successful error shift needs an ordinary row at the exposed top.
    unfold Table.request Env.stack at query
    rw [(represented post).2] at query
    cases nonempty : raw c.after with
    | nil =>
      rw [nonempty, decode] at query
      exact ((Table.error_row rows query (List.ne_nil_of_mem hit)).2 rfl).elim
    | cons q qs =>
      rw [nonempty, decode] at query
      have ordinary := (Table.error_row rows query (List.ne_nil_of_mem hit)).1
      have row : e.width q = 1 := by
        unfold locate at ordinary
        split at ordinary
        all_goals exact ordinary
      rw [paths.1.1.2]
      exact (effective_zero cap (raw_drop.symm.trans nonempty) row).1
  · apply Classical.byContradiction
    intro blocked
    have complete : DFS.covered t.machine (depth + 1)
        (Table.request p.source.terminals (e.stack c.after)) = true := by
      unfold Table.query at query
      split at query
      · assumption
      · contradiction
    exact (List.ne_nil_of_mem hit) (Option.some.inj
      (query.symm.trans (Table.query_empty.mpr ⟨complete, blocked⟩)))

private theorem all_miss {p : Probe} {stack : Stack} (noneFound : unwind p stack = some []) :
    ∀ i < stack.length, p errorToken (stack.drop i) = some [] := by
  induction stack with
  | nil =>
    simp
  | cons q xs ih =>
    cases top : p errorToken (q :: xs) with
    | none =>
      simp [unwind, top] at noneFound
    | some rs =>
      cases rs with
      | cons a as =>
        simp [unwind, top] at noneFound
      | nil =>
        simp [unwind, top, Option.bind_eq_some_iff] at noneFound
        intro i lt
        cases i with
        | zero =>
          exact top
        | succ i =>
          simpa using ih noneFound i (by simpa using lt)

/-- The no-target case has its own certificate. It excludes successful
    synthetic shifts at every physical prefix, including those in parents. -/
theorem checked_miss {src : Encoding.Source} {e : Env} {g : DFS.Ranking} {enabled : Bool}
    {word : List Nat} {s : Snapshot}
    (ok : checkBoundary src e g enabled word s = .ok ()) (miss : s.cut = none) :
    ∀ i < (raw s.active).length, ¬ ∃ ms, DFS.Exec e.machine
      (Table.request e.count ((e.stack s.active).drop i)) ms := by
  have test := (boundary_sound ok).2.2.2.1
  have empty : unwind e.probe (e.stack s.active) = some [] := by
    cases h : unwind e.probe (e.stack s.active) with
    | none =>
      simp [checkCut, h] at test
    | some out =>
      cases out with
      | nil =>
        rfl
      | cons =>
        simp [checkCut, h, miss] at test
  intro i lt
  have inside : i < (e.stack s.active).length := by
    simp [Env.stack]
    omega
  exact (Table.query_empty.mp (all_miss empty i inside)).2

end RustyLR.Recovery.Checkpoint
