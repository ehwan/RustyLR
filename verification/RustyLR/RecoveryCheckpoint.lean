import RustyLR.RecoveryDFS

/-! Refine a trace of Context::resume_checkpoint calls. The input is a
    read-only copy of the Rust fields. In particular the reduction IDs
    have not yet been reversed and the oldest checkpoint comes first. -/
namespace RustyLR.Recovery.Checkpoint
open Storage

inductive Kind where
  | ordinary | error | panic
  deriving Lean.FromJson, DecidableEq, Repr

/-- A covered input remains covered even when its width is zero. Live
    pops preserve the tag. Typed boundary snapshots also carry bounds. -/
structure Covered where
  bounds : Option (Nat × Nat)
  deriving Lean.FromJson, DecidableEq, Repr

abbrev Span := Option Covered
abbrev Target := Option (Nat × Bool)

structure Saved where
  path : Path
  index : Nat
  kind : Kind
  rules : List Nat
  shift : Target
  span : Span
  deriving Lean.FromJson, DecidableEq, Repr

structure Resumed where
  node : Nat
  index : Nat
  kind : Kind
  rule : Option Nat
  shift : Target
  span : Span
  last : Bool
  pins : Nat
  depth : Nat
  deriving Lean.FromJson, DecidableEq, Repr

structure Job where
  path : Path
  index : Nat
  kind : Kind
  move : Option DFS.Move
  shift : Target
  span : Span
  deriving Repr

def Saved.node (c : Saved) := (c.path.head?.map (·.id)).getD 0
def Saved.cursor (c : Saved) : DFS.Saved := ⟨c.rules, c.shift.isSome⟩
def Saved.job (c : Saved) (m : Option DFS.Move) : Job :=
  ⟨c.path, c.index, c.kind, m, if m == some .shift then c.shift else none, c.span⟩

abbrev View := Nat × Nat × Kind × Option Nat × Target × Span

def Resumed.view (r : Resumed) : View := (r.node, r.index, r.kind, r.rule, r.shift, r.span)

def Job.view (j : Job) : View :=
  let rule := match j.move with | some (.reduce i) => some i | _ => none
  ((j.path.head?.map (·.id)).getD 0, j.index, j.kind, rule, j.shift, j.span)

def Saved.jobs (c : Saved) : List Job :=
  if c.kind == .panic then [c.job none]
  else (DFS.rest c.cursor).map fun m => c.job (some m)

def pins (cs : List Saved) (node : Nat) := cs.countP (·.node == node)

/-- last records can_reuse_node on reductions. A delayed shift keeps
    the pin even when the reduction vector has just become empty. -/
def event (c : Saved) (m : Option DFS.Move) (last : Bool) (after : List Saved) : Resumed :=
  let (rule, shift) := match m with
    | some (.reduce i) => (some i, none)
    | some .shift => (none, c.shift)
    | none => (none, none)
  ⟨c.node, c.index, c.kind, rule, shift, c.span, last, pins after c.node, after.length⟩

/-- Consume the newest alternative. A panic checkpoint is a whole
    branch. The two action checkpoint kinds use the identical DFS cursor. -/
def pop (c : Saved) (older : List Saved) : Option (Job × Resumed × List Saved) :=
  if c.kind == .panic then some (c.job none, event c none true older, older)
  else do
    let (m, next) ← DFS.resume c.cursor
    let last := next.ids.isEmpty && !next.late
    let after := if last then older else {c with rules := next.ids} :: older
    return (c.job (some m), event c (some m) last after, after)

private theorem pop_view {c : Saved} {older : List Saved} {j : Job} {e : Resumed}
    {tail : List Saved} (ok : pop c older = some (j, e, tail)) :
    e.view = j.view ∧ e.node = c.node := by
  unfold pop at ok
  split at ok
  · cases ok
    exact ⟨rfl, rfl⟩
  · cases h : DFS.resume c.cursor with
    | none =>
      simp [h] at ok
    | some entry =>
      obtain ⟨m, next⟩ := entry
      simp only [h, bind, Option.bind, pure] at ok
      cases ok
      cases m
      all_goals exact ⟨rfl, rfl⟩

private theorem late {s : DFS.Saved} {m : DFS.Move} {next : DFS.Saved}
    (h : DFS.resume s = some (m, next))
    (more : (next.ids.isEmpty && !next.late) = false) : next.late = s.late := by
  unfold DFS.resume at h
  split at h
  · cases h
    rfl
  · split at h
    all_goals cases h
    contradiction

theorem pop_order {c : Saved} {older : List Saved} {j : Job} {e : Resumed} {tail : List Saved}
    (ok : pop c older = some (j, e, tail)) :
    c.jobs ++ older.flatMap Saved.jobs = j :: tail.flatMap Saved.jobs ∧
    e.pins = pins tail c.node ∧ e.depth = tail.length ∧
    pins (c :: older) c.node = e.pins + (if e.last then 1 else 0) ∧
    (e.last = true ↔ tail.length = older.length) := by
  by_cases kind : c.kind = .panic
  · simp [pop, kind] at ok
    obtain ⟨rfl, rfl, rfl⟩ := ok
    simp [Saved.jobs, kind, event, pins]
  cases h : DFS.resume c.cursor with
  | none =>
    simp [pop, kind, h] at ok
  | some entry =>
    obtain ⟨m, next⟩ := entry
    have order := (DFS.resume_order c.cursor).symm
    rw [h, DFS.expose] at order
    simp only [pop, beq_eq_false_iff_ne.mpr kind, Bool.false_eq_true, ↓reduceIte, h, bind,
      Option.bind, pure] at ok
    cases done : (next.ids.isEmpty && !next.late) with
    | true =>
      simp only [done, ↓reduceIte] at ok
      cases ok
      simp only [Saved.jobs, order]
      simp at done
      simp [kind, DFS.rest, done, event, pins]
    | false =>
      have eq := late h done
      simp only [done, Bool.false_eq_true, ↓reduceIte] at ok
      cases ok
      simp only [Saved.jobs, order]
      simp [Saved.jobs, kind, event, pins, Saved.cursor, Saved.job, Saved.node, DFS.rest, eq]
      rfl

/-- Compare the entire destructive resume log, including branch IDs,
    error spans, shift targets and the remaining reference counts. -/
def drain : List Saved → List Resumed → Option (List Job)
  | [], [] => some []
  | c :: cs, e :: es => do
    let (j, expected, tail) ← pop c cs
    guard (e == expected)
    return j :: (← drain tail es)
  | _, _ => none

theorem drain_order {cs : List Saved} {es : List Resumed} {jobs : List Job}
    (ok : drain cs es = some jobs) :
    jobs = cs.flatMap Saved.jobs ∧ es.map Resumed.view = jobs.map Job.view := by
  induction es generalizing cs jobs with
  | nil =>
    cases cs
    all_goals simp [drain] at ok
    simp [← ok]
  | cons e es ih =>
    cases cs with
    | nil =>
      contradiction
    | cons c cs =>
      cases action : pop c cs with
      | none =>
        simp [drain, action] at ok
      | some a =>
        obtain ⟨j, expected, tail⟩ := a
        by_cases eq : e = expected
        · cases h : drain tail es
          all_goals simp [drain, action, eq, guard, h] at ok
          obtain ⟨same, trace⟩ := ih h
          rw [List.flatMap_cons, (pop_order action).1, ← ok, eq, List.map_cons, List.map_cons,
            (pop_view action).1, trace, same]
          exact ⟨rfl, rfl⟩
        · simp [drain, action, guard, eq, failure] at ok

/-- The replay ring exposes only the live suffix, indexed in absolute
    positions. No discarded token is read again by a parked branch. -/
theorem buffer_suffix {word buffer : List Nat} {start i : Nat}
    (stored : buffer = word.drop start) (kept : start ≤ i) :
    buffer.drop (i - start) = word.drop i := by
  rw [stored, List.drop_drop, Nat.add_sub_of_le kept]

structure Env where
  machine : DFS.Machine
  count : Nat
  width : Width
  depth : Nat
  allow : Permit

def Env.probe (e : Env) := Table.probe e.machine e.count (e.depth + 1)
def Env.act (e : Env) := Table.execute e.machine e.count e.allow
def Env.stack (e : Env) (p : Path) := (decode e.width (raw p)).map pack

/-- Take exactly one saved sibling, then explore *its* entire subtree.
    Filtering a list of finished traces by rule ID could count a repeated
    occurrence twice. The saved move is executed exactly once here. -/
def subtree (t : DFS.Machine) (depth : Nat) (c : DFS.Config) (m : DFS.Move) : List Route :=
  (DFS.paths t depth (DFS.child t c m)).map (Table.project t c)

theorem subtrees {t : DFS.Machine} {c : DFS.Config} {n : Nat} (ready : DFS.accepted c = false)
    (covered : DFS.covered t (n + 1) c = true) :
    Table.query t (n + 1) c = some ((DFS.order (DFS.moves t c)).flatMap (subtree t n c)) := by
  simp [Table.query, covered, DFS.paths, ready, List.map_flatMap]
  rfl

def siblings (t : DFS.Machine) (depth : Nat) (c : DFS.Config) (saved : DFS.Saved) : Bool :=
  let choices := DFS.order (DFS.moves t c)
  let possible := choices.filter fun m => !(subtree t depth c m).isEmpty
  let left := DFS.rest saved
  DFS.covered t (depth + 1) c && !left.isEmpty &&
    left.length < possible.length && possible.drop (possible.length - left.length) == left

private theorem skip_empty (f : α → List β) (xs : List α) :
    (xs.filter fun x => !(f x).isEmpty).flatMap f = xs.flatMap f := by
  induction xs with
  | nil =>
    rfl
  | cons x xs ih =>
    cases h : f x
    all_goals simp [h, ih]

/-- The jobs actually stored at an ordinary or error conflict account
    for a suffix of the ordered *successful syntax routes*. Empty subtrees
    may be omitted. No uniqueness of traces or rule IDs is needed. -/
theorem siblings_sound {t : DFS.Machine} {n : Nat} {c : DFS.Config} {saved : DFS.Saved}
    (ok : siblings t n c saved = true)
    (ready : DFS.accepted c = false) :
    ∃ earlier, earlier ≠ [] ∧ Table.query t (n + 1) c =
      some (earlier ++ (DFS.rest saved).flatMap (subtree t n c)) := by
  let f := subtree t n c
  let choices := DFS.order (DFS.moves t c)
  let possible := choices.filter fun m => !(f m).isEmpty
  let k := possible.length - (DFS.rest saved).length
  simp only [siblings, Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq] at ok
  have lt : (DFS.rest saved).length < possible.length := by
    exact ok.1.2
  have split : possible.take k ++ DFS.rest saved = possible := by
    have eq : possible.drop k = DFS.rest saved := by
      exact ok.2
    exact eq ▸ List.take_append_drop k possible
  refine ⟨(possible.take k).flatMap f, ?_, ?_⟩
  · have ne : possible.take k ≠ [] := by
      intro h
      have len := congrArg List.length h
      simp only [List.length_take, List.length_nil, k] at len
      omega
    obtain ⟨x, hx⟩ := List.exists_mem_of_ne_nil (List.take k possible) ne
    have mem := List.mem_of_mem_take hx
    have live : f x ≠ [] := by
      simpa using (List.mem_filter.mp mem).2
    obtain ⟨r, hr⟩ := List.exists_mem_of_ne_nil (f x) live
    exact List.ne_nil_of_mem (List.mem_flatMap.mpr ⟨x, hx, hr⟩)
  · rw [subtrees ready ok.1.1.1]
    change some (choices.flatMap f) = some (_ ++ (DFS.rest saved).flatMap f)
    rw [← List.flatMap_append, split]
    exact congrArg some (skip_empty f choices).symm

def selected (e : Env) (s : Stack) (sym : Encoding.Symbol) (m : DFS.Move) :
    Option (List Route) := do
  let c := Table.request (Table.terminal e.count sym) s
  guard ((DFS.order (DFS.moves e.machine c)).contains m && DFS.covered e.machine (e.depth + 1) c)
  return subtree e.machine e.depth c m

/-- The first buffered token is special. An ordinary job resumes on that
    token. An error job resumes the synthetic plan before retrying it. A
    panic job still owns the original stack and must search for a target. -/
def startJob (e : Env) (j : Job) (a : Nat) : Option (List Outcome) := do
  let s := e.stack j.path
  let sym := (0, a)
  match j.kind, j.move with
  | .ordinary, some m =>
    let rs ← selected e s sym m
    return (rs.filterMap (e.act sym)).map (.normal, ·)
  | .error, some m =>
    let rs ← selected e s errorToken m
    collect (fun r => match e.act errorToken r with
      | none => some []
      | some after => retry e.probe e.act sym 0 after) rs
  | .panic, none => recover e.probe e.act sym s
  | _, _ => none

/-- ReplayTarget::None consumes the rest of the buffer without opening
    another recovery gate. An earlier failure contributes no current job. -/
def restore (e : Env) (start : Nat) (buffer : List Nat) (j : Job) : Option (List Stack) := do
  guard (start ≤ j.index)
  let a :: rest := buffer.drop (j.index - start) | none
  let first ← startJob e j a
  let out ← eager e.probe e.act false (rest.map (0, ·)) first
  return out.map Prod.snd

theorem no_resurrection (p : Probe) (act : Execute) (ts : List Encoding.Symbol) :
    eager p act false ts [] = some [] := by
  induction ts with
  | nil =>
    rfl
  | cons t ts ih =>
    simpa [eager, advance, choose, collect] using ih

theorem stale {e : Env} {start : Nat} {buffer : List Nat} {j : Job} {word : List Nat}
    {a : Nat} {rest : List Nat}
    (stored : buffer = List.drop start word) (kept : start ≤ j.index)
    (token : List.drop j.index word = a :: rest) (failed : startJob e j a = some []) :
    restore e start buffer j = some [] := by
  simp [restore, guard, kept, buffer_suffix stored kept, token, failed, no_resurrection]

private def defer (f : Job → Option (List Stack)) (j : Job) : Pending Stack :=
  match f j with
  | none => .cutoff
  | some xs => Pending.prepend (fun _ => .done) xs

private theorem defer_eq (f : Job → Option (List Stack)) (j : Job) : (defer f j).drain = f j := by
  cases h : f j
  all_goals simp [defer, h, Pending.drain_prepend, Pending.drain]

def frontier (e : Env) (start : Nat) (buffer : List Nat) (p : Path) (jobs : List Job) :
    Pending Stack := .next (e.stack p) fun _ => Pending.schedule (defer (restore e start buffer)) jobs

theorem frontier_eq {cs : List Saved} {es : List Resumed} {jobs : List Job}
    (ok : drain cs.reverse es = some jobs) (e : Env) (start : Nat) (buffer : List Nat)
    (p : Path) :
    (frontier e start buffer p jobs).drain =
      (collect (restore e start buffer) (cs.reverse.flatMap Saved.jobs)).map (e.stack p :: ·) := by
  simp only [frontier, Pending.drain, Pending.drain_schedule, defer_eq, (drain_order ok).1]

/-- This also covers a later failure after a successful first replayed
    action. A new ordinary or panic job must reach the target position. -/
theorem stale_suffix {p : Probe} {act : Execute} {before : List Encoding.Symbol}
    {jobs : List Outcome} (gone : eager p act false before jobs = some [])
    (later : List Encoding.Symbol) : eager p act false (before ++ later) jobs = some [] := by
  induction before generalizing jobs with
  | nil =>
    cases gone
    exact no_resurrection p act later
  | cons a before ih =>
    cases step : advance p act false a (jobs.map Prod.snd) with
    | none =>
      simp [eager, step] at gone
    | some xs =>
      simp [eager, step] at gone ⊢
      exact ih gone

/-- A single real call may happen *inside* the current token or at EOF. -/
structure Step where
  position : Nat
  before : List Saved
  event : Resumed
  after : List Saved
  deriving Lean.FromJson

/-- Every alias of a node observes the same updated pin count. Nothing
    else in a stored path changes when resume_checkpoint returns. -/
def repin (tail : List Saved) (c : Saved) : Saved :=
  {c with path := c.path.map fun n => {n with pins := pins tail n.id}}

def Step.matchesPop (s : Step) : Bool :=
  match s.before.reverse with
  | [] => false
  | c :: older =>
    match pop c older with
    | none => false
    | some (_, event, tail) => event == s.event && tail.map (repin tail) == s.after.reverse

theorem step_sound {s : Step} (ok : s.matchesPop = true) :
    ∃ c older j tail, s.before.reverse = c :: older ∧ s.after.reverse = tail.map (repin tail) ∧
      s.before.reverse.flatMap Saved.jobs = j :: tail.flatMap Saved.jobs ∧
      s.event.view = j.view ∧ s.event.node = c.node ∧
      s.event.depth = s.after.length ∧ s.event.pins = pins tail c.node ∧
      pins s.before.reverse c.node = s.event.pins + (if s.event.last then 1 else 0) ∧
      (s.event.last = true ↔ s.after.length = older.length) := by
  unfold Step.matchesPop at ok
  split at ok
  · contradiction
  rename_i c older before
  split at ok
  · contradiction
  rename_i j event tail popEq
  simp only [Bool.and_eq_true, beq_iff_eq] at ok
  obtain ⟨order, refs, depth, loss, last⟩ := pop_order popEq
  have size : s.after.length = tail.length := by
    simpa using congrArg List.length ok.2.symm
  rw [before, List.flatMap_cons, ← ok.1, size]
  exact ⟨c, older, j, tail, rfl, ok.2.symm, order, (pop_view popEq).1, (pop_view popEq).2,
    depth, refs, loss, last⟩

/-- An ordinary or synthetic error action parked by Rust starts a
    successful syntactic execution, even if the callback rejects it. -/
theorem sibling_exec {t : DFS.Machine} {n : Nat} {c : DFS.Config} {saved : DFS.Saved}
    {m : DFS.Move} (ok : siblings t n c saved = true)
    (mem : m ∈ DFS.rest saved) : ∃ ms, DFS.Exec t c (m :: ms) := by
  simp only [siblings, Bool.and_eq_true, beq_iff_eq] at ok
  rw [← ok.2] at mem
  obtain ⟨hit, more⟩ := List.mem_filter.mp (List.mem_of_mem_drop mem)
  have live : DFS.Succeeds t (DFS.child t c m) := by
    exact ⟨n, by simpa [subtree] using more⟩
  obtain ⟨ms, run⟩ := DFS.succeeds_iff.mp live
  exact ⟨ms, .step hit run⟩

def Job.control (e : Env) (j : Job) := (j.view, e.stack j.path)

/-- Changing reference counts cannot change the input, move, node,
    location or decoded stack of any remaining continuation. -/
theorem repin_order (e : Env) (tail : List Saved) :
    ((tail.map (repin tail)).flatMap Saved.jobs).map (Job.control e) =
    (tail.flatMap Saved.jobs).map (Job.control e) := by
  rw [List.flatMap_map, List.map_flatMap, List.map_flatMap]
  simp only [List.flatMap_def]
  apply congrArg List.flatten
  apply List.map_congr_left
  intro c _
  have same (m) : ((repin tail c).job m).control e = (c.job m).control e := by
    simp [Job.control, Job.view, Saved.job, Env.stack, raw, repin, List.flatMap_map, Function.comp_def]
  simp only [Saved.jobs]
  change (if c.kind == .panic then _ else (DFS.rest c.cursor).map _).map (Job.control e) = _
  split
  all_goals simp [same, Function.comp_def]

end RustyLR.Recovery.Checkpoint
