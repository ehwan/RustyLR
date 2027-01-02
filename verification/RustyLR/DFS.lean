import Std

/-! Ordered syntax paths in one generated LR machine. A path records
    explicit reduction IDs and shifts of the final table, even when branches reach equal states.
    No semantic values, recovery or merge actions enter this model. -/
namespace RustyLR.DFS

inductive Move where
  | reduce (rule : Nat)
  | shift
  deriving DecidableEq, Repr

/-- Control only. Shift destinations and stack effects come from the
    original cell at the saved stack and lookahead. -/
structure Plan where
  rules : List Nat := []
  shift : Bool := false
  first : Bool := false
  deriving Inhabited, DecidableEq, Repr

def order (p : Plan) : List Move :=
  let rs := p.rules.map Move.reduce
  if !p.shift then rs else if p.first then .shift :: rs else rs ++ [.shift]

theorem reduce_member {id : Nat} {p : Plan} (h : Move.reduce id ∈ order p) :
    id ∈ p.rules := by
  rcases p with ⟨rs,a,b⟩
  cases a <;> cases b <;> simpa [order] using h

/-- The first action is active. Remaining reductions are popped at the
    back, with the delayed shift (if any) below all of them. -/
structure Saved where
  ids : List Nat
  late : Bool
  deriving Inhabited, Repr

abbrev Cursor := Option (Move × Saved)

def enter (p : Plan) : Cursor :=
  if p.shift && p.first then some (.shift, ⟨p.rules.reverse, false⟩)
  else match p.rules with
    | r :: rs => some (.reduce r, ⟨rs.reverse, p.shift⟩)
    | [] => if p.shift then some (.shift, ⟨[], false⟩) else none

def resume (s : Saved) : Cursor :=
  match s.ids.getLast? with
  | some r => some (.reduce r, ⟨s.ids.dropLast, s.late⟩)
  | none => if s.late then some (.shift, ⟨[], false⟩) else none

def rest (s : Saved) : List Move :=
  s.ids.reverse.map Move.reduce ++ (if s.late then [.shift] else [])

def expose : Cursor → List Move
  | none => []
  | some (m,s) => m :: rest s

theorem enter_order (p : Plan) : expose (enter p) = order p := by
  rcases p with ⟨rs,b,f⟩
  cases rs <;> cases b <;> cases f <;> simp [enter, order, expose, rest]

theorem resume_order (s : Saved) : expose (resume s) = rest s := by
  rcases s with ⟨rs,b⟩
  obtain ⟨xs,rfl⟩ : ∃ xs : List Nat, rs = xs.reverse :=
    ⟨rs.reverse, (List.reverse_reverse _).symm⟩
  cases xs with
  | nil => cases b <;> simp [expose, resume, rest]
  | cons x xs => simp [expose, resume, rest]

abbrev Position := Nat × Nat  -- state and compressed-chain offset
abbrev Trace := List Move

structure Config where
  stack : List Position
  input : List Nat
  history : Trace := []  -- newest first
  deriving Inhabited, Repr

structure Shift where
  target : Position
  /-- A folded append keeps the list frame and pops its separators. -/
  append : Option Nat := none
  deriving DecidableEq, Repr

structure Cell where
  plan : Plan := {}
  edge : Option Shift := none
  deriving Inhabited, DecidableEq, Repr

structure Machine where
  lookup : Position → Nat → Cell
  rule : Nat → Option (Nat × Nat)
  goto : Nat → Nat → Option Nat

def moves (t : Machine) (c : Config) : Plan :=
  match c.stack, c.input with
  | q :: _, a :: _ => (t.lookup q a).plan
  | _, _ => {}

/-- Input starts with one virtual start and ends with one EOF. The
    empty stack represents a blocked transition, never acceptance. -/
def accepted (c : Config) : Bool := !c.stack.isEmpty && c.input.isEmpty

def transition (t : Machine) (c : Config) (m : Move) : Option Config := do
  let q :: _ := c.stack | none
  let a :: tail := c.input | none
  let history := m :: c.history
  match m with
  | .reduce id =>
    let (lhs,n) ← t.rule id
    let base := c.stack.drop n
    let (s,0) :: _ := base | none
    let dst ← t.goto s lhs
    return ⟨(dst,0) :: base, c.input, history⟩
  | .shift =>
    let edge ← (t.lookup q a).edge
    match edge.append with
    | none => return ⟨edge.target :: c.stack, tail, history⟩
    | some n =>
      let base := c.stack.drop n
      guard (base.head? == some edge.target)
      return ⟨base, tail, history⟩

/-- Totalize the evaluator for malformed transitions. covered below
    excludes this case on every reachable edge, including pruned ones. -/
def child (t : Machine) (c : Config) (m : Move) : Config :=
  (transition t c m).getD ⟨[],c.input,[]⟩

/-- A successful transition records one move and only a shift consumes input. -/
theorem recorded {t : Machine} {m c} (ok : (transition t c m).isSome = true) :
    let next := child t c m
    next.history = m :: c.history ∧
    next.input = (if m = .shift then c.input.tail else c.input) ∧
    transition t {c with history := []} m = some {next with history := [m]} := by
  rcases c with ⟨_|⟨q,qs⟩,_|⟨a,as⟩,h⟩ <;> try solve | simp [transition] at ok
  cases m with
  | reduce id =>
    cases rule : t.rule id with
    | none => simp [transition,rule] at ok
    | some arg =>
      obtain ⟨lhs,n⟩ := arg
      simp only [child,transition,rule,bind,Option.bind] at ok ⊢
      split at ok
      · rename_i s _ drop
        cases go : t.goto s lhs <;> simp [drop,go] at ok ⊢
      · contradiction
  | shift =>
    cases edge : (t.lookup q a).edge with
    | none => simp [transition,edge] at ok
    | some e =>
      cases append : e.append with
      | none => simp [child,transition,edge,append]
      | some n =>
        by_cases hit : (List.drop n (q::qs)).head? = some e.target <;>
          simp [child,transition,edge,append,guard,hit,-List.head?_drop] at ok ⊢
        contradiction

/-- The reference traverses every sibling in order. Depth is a proof
    parameter. A cutoff alone is never evidence of rejection. -/
def paths (t : Machine) : Nat → Config → List Trace
  | 0, _ => []
  | n+1, c =>
    if accepted c then [c.history.reverse]
    else (order (moves t c)).flatMap fun m => paths t n (child t c m)

/-- A finite upper bound on the entire well-formed tree, including failed
    and pruned branches. Progress derives it from a checked ranking. -/
def covered (t : Machine) : Nat → Config → Bool
  | 0, _ => false
  | n+1, c => accepted c || (order (moves t c)).all fun m =>
    (transition t c m).isSome && covered t n (child t c m)

/-- Once all branches are covered, a larger reference depth cannot
    discover another result or change the order of earlier paths. -/
theorem paths_stable {t : Machine} {c : Config} {n k : Nat}
    (ok : covered t n c = true) (le : n ≤ k) : paths t k c = paths t n c := by
  induction n generalizing c k with
  | zero => simp [covered] at ok
  | succ n ih =>
    cases k with
    | zero => omega
    | succ k =>
      cases a : accepted c with
      | true => simp [paths, a]
      | false =>
        rw [covered, a, Bool.false_or, List.all_eq_true] at ok
        simp only [paths, a, Bool.false_eq_true, ↓reduceIte, List.flatMap_def]
        apply congrArg List.flatten
        exact List.map_congr_left fun m h => ih (Bool.and_eq_true_iff.mp (ok m h)).2 (by omega)

/-- A preview budget can end anywhere, e.g. at a chunk boundary.
    Follow a forced path only. Any further fork is inconclusive. -/
def viable (t : Machine) : Nat → Config → Bool
  | 0, _ => true
  | n+1, c =>
    if accepted c then true else
    match order (moves t c) with
    | [] => false
    | [m] => viable t n (child t c m)
    | _ => true

theorem prune_sound (t : Machine) (budget : Nat) (c : Config)
    (dead : viable t budget c = false) (depth : Nat) : paths t depth c = [] := by
  induction budget generalizing c depth with
  | zero => simp [viable] at dead
  | succ n ih =>
    cases depth with
    | zero => rfl
    | succ d =>
      cases a : accepted c with
      | true => simp [viable, a] at dead
      | false =>
        simp only [paths, a, Bool.false_eq_true, ↓reduceIte]
        simp only [viable, a, Bool.false_eq_true, ↓reduceIte] at dead
        cases ms : order (moves t c) with
        | nil => rfl
        | cons m more =>
          cases more with
          | nil =>
            simp [ms] at dead
            simp [ih _ dead d]
          | cons => simp [ms] at dead

/-- A saved cursor owns the pre-choice stack and input, so even a
    reduction that pops several symbols cannot change its siblings. -/
inductive Job where
  | visit (c : Config)
  | choose (c : Config) (cursor : Cursor)
  deriving Repr

abbrev Window := Config → Nat

def tick (t : Machine) (window : Window) : Job → List Trace × List Job
  | .visit c =>
    if accepted c then ([c.history.reverse], [])
    else ([], [.choose c (enter (moves t c))])
  | .choose _ none => ([], [])
  | .choose c (some (m,s)) =>
    let next := child t c m
    let siblings := [Job.choose c (resume s)]
    if viable t (window next) next then ([], .visit next :: siblings)
    else ([], siblings)

/-- Small steps of the LIFO machine. Each step emits at most one path. -/
inductive Runs (t : Machine) (w : Window) : List Job → List Trace → List Job → Prop
  | stop (js) : Runs t w js [] js
  | step (j js) {xs after} :
    Runs t w ((tick t w j).2 ++ js) xs after →
    Runs t w (j :: js) ((tick t w j).1 ++ xs) after

variable {t : Machine} {w : Window}

theorem Runs.thenRun {a b c xs ys} (left : Runs t w a xs b) (right : Runs t w b ys c) :
    Runs t w a (xs ++ ys) c := by
  induction left with
  | stop => exact right
  | step j js _ ih =>
    rw [List.append_assoc]
    exact .step j js (ih right)

theorem choose_all (t : Machine) (w : Window) (c : Config) (n : Nat)
    (ms : List Move) (cursor : Cursor) (repr : expose cursor = ms)
    (visit : ∀ m ∈ ms, ∀ older, Runs t w (.visit (child t c m) :: older)
      (paths t n (child t c m)) older) (older : List Job) :
    Runs t w (.choose c cursor :: older)
      (ms.flatMap fun m => paths t n (child t c m)) older := by
  induction ms generalizing cursor with
  | nil =>
    cases cursor with
    | none => exact .step _ _ (.stop _)
    | some x => cases x; simp [expose] at repr
  | cons m ms ih =>
    obtain ⟨⟨a,s⟩,rfl⟩ := Option.ne_none_iff_exists'.mp
      (show cursor ≠ none from by intro h; simp [h, expose] at repr)
    simp only [expose, List.cons.injEq] at repr
    obtain ⟨rfl,rfl⟩ := repr
    have tail := ih (resume s) (resume_order s) (fun m h => visit m (by simp [h]))
    rw [List.flatMap_cons]
    cases keep : viable t (w (child t c a)) (child t c a) with
    | false =>
      rw [prune_sound _ _ _ keep n, List.nil_append]
      simpa [tick, keep] using
        (show Runs t w (.choose c (some (a,s)) :: older) _ older from
          Runs.step (.choose c (some (a,s))) older (by simpa [tick, keep] using tail))
    | true =>
      have both := (visit a (by simp) (.choose c (resume s) :: older)).thenRun tail
      simpa [tick, keep] using
        (show Runs t w (.choose c (some (a,s)) :: older) _ older from
          Runs.step (.choose c (some (a,s))) older (by simpa [tick, keep] using both))

/-- A whole finite LR search, with arbitrary older checkpoints underneath,
    enumerates exactly its ordered paths and restores the older work intact. -/
theorem enumerate (t : Machine) (w : Window) (c : Config) (n : Nat)
    (finite : covered t n c = true) (older : List Job) :
    Runs t w (.visit c :: older) (paths t n c) older := by
  induction n generalizing c older with
  | zero => simp [covered] at finite
  | succ n ih =>
    cases a : accepted c with
    | true =>
      simpa [paths, tick, a] using
        (Runs.step (t := t) (w := w) (.visit c) older (.stop _))
    | false =>
      rw [covered, a, Bool.false_or, List.all_eq_true] at finite
      have run := choose_all t w c n _ _ (enter_order (moves t c))
        (fun m h => ih _ (Bool.and_eq_true_iff.mp (finite m h)).2) older
      simpa [paths, tick, a] using
        (Runs.step (t := t) (w := w) (.visit c) older
          (xs := (order (moves t c)).flatMap fun m => paths t n (child t c m))
          (after := older) (by simpa [tick, a] using run))

/-- Stop at the requested count, leaving the rest unvisited. Fuel is
    only for executable tests. None means inconclusive, not failure. -/
def pull (t : Machine) (w : Window) : Nat → Nat → List Job → Option (List Trace)
  | _, 0, _ | _, _, [] => some []
  | 0, _+1, _::_ => none
  | fuel+1, k+1, j::js =>
    let (now, pending) := tick t w j
    (pull t w fuel (k+1 - now.length) (pending ++ js)).map (now ++ ·)

/-- Increasing the step budget cannot change an already returned prefix. -/
theorem pull_more {fuel k : Nat} {jobs : List Job} {xs : List Trace}
    (h : pull t w fuel k jobs = some xs) (extra : Nat) :
    pull t w (fuel + extra) k jobs = some xs := by
  induction fuel generalizing k jobs xs with
  | zero =>
    cases k <;> cases jobs <;> simp_all [pull]
  | succ fuel ih =>
    cases k with
    | zero => simpa only [pull] using h
    | succ k =>
      cases jobs with
      | nil => simpa only [pull] using h
      | cons j js =>
        rw [Nat.succ_add, pull]
        rw [pull] at h
        obtain ⟨ys,found,rfl⟩ := Option.map_eq_some_iff.mp h
        exact Option.map_eq_some_iff.mpr ⟨ys,ih found,rfl⟩

private theorem tick_size (t : Machine) (w : Window) (j : Job) :
    (tick t w j).1.length ≤ 1 := by
  cases j with
  | visit c => cases h : accepted c <;> simp [tick, h]
  | choose c p =>
    cases p with
    | none => simp [tick]
    | some a => cases a; simp [tick]; split <;> simp

theorem Runs.prefix {js xs after} (run : Runs t w js xs after) (done : after = []) :
    ∃ bound, ∀ fuel ≥ bound, ∀ k, pull t w fuel k js = some (xs.take k) := by
  induction run with
  | stop =>
    subst_vars
    exact ⟨0, fun _ _ k => by cases k <;> simp [pull]⟩
  | step j js _ ih =>
    obtain ⟨b,h⟩ := ih done
    refine ⟨b+1, ?_⟩
    intro fuel ge k
    cases fuel with
    | zero => omega
    | succ fuel =>
      cases k with
      | zero => rfl
      | succ k =>
        have size : (tick t w j).1.length ≤ k+1 :=
          Nat.le_trans (tick_size _ _ _) (by omega)
        simp only [pull, h fuel (by omega), Option.map_some, List.take_append,
          List.take_of_length_le size]

/-- The inner none means no success at construction. Even take(0)
    distinguishes that case from a successful empty prefix. -/
def requested (k : Nat) (results : List Trace) : Option (List Trace) :=
  if results.isEmpty then none else some (results.take k)

def observe (t : Machine) (w : Window) (c : Config) (fuel k : Nat) :=
  (pull t w fuel (max 1 k) [.visit c]).map (requested k)

theorem ordered_prefix (t : Machine) (w : Window) (c : Config) (n : Nat)
    (finite : covered t n c = true) :
    ∃ bound, ∀ fuel ≥ bound, ∀ k,
      observe t w c fuel k = some (requested k (paths t n c)) := by
  obtain ⟨b,h⟩ := (enumerate t w c n finite []).prefix rfl
  refine ⟨b, fun fuel ge k => ?_⟩
  have pos : max 1 k ≠ 0 := by omega
  simp only [observe, h fuel ge, Option.map_some, requested, List.take_take,
    Nat.min_eq_left (Nat.le_max_right 1 k)]
  cases paths t n c with
  | nil => simp
  | cons a as =>
    have ne : ((a :: as).take (max 1 k)).isEmpty = false := by
      cases hx : max 1 k <;> simp_all
    simp [ne]

/-- Even if a pull finishes before the bound for the entire search,
    every conclusive answer agrees with the exhaustive reference. -/
theorem early_prefix (t : Machine) (w : Window) (c : Config) (n : Nat)
    (finite : covered t n c = true) {fuel k result}
    (answer : observe t w c fuel k = some result) :
    result = requested k (paths t n c) := by
  obtain ⟨bound,full⟩ := ordered_prefix t w c n finite
  obtain ⟨xs,found,rfl⟩ := Option.map_eq_some_iff.mp answer
  have eqn := full (fuel+bound) (by omega) k
  rw [observe, pull_more found bound, Option.map_some] at eqn
  exact Option.some.inj eqn

theorem window_order (t : Machine) (a b : Window) (c : Config) (n : Nat)
    (finite : covered t n c = true) :
    ∃ bound, ∀ fuel ≥ bound, ∀ k, observe t a c fuel k = observe t b c fuel k := by
  obtain ⟨i,hi⟩ := ordered_prefix t a c n finite
  obtain ⟨j,hj⟩ := ordered_prefix t b c n finite
  exact ⟨max i j, fun f h k => (hi f (by omega) k).trans (hj f (by omega) k).symm⟩

def Agrees (results : List Trace) (query : Nat → Nat → Option (Option (List Trace))) : Prop :=
  (∀ fuel k r, query fuel k = some r → r = requested k results) ∧
  (∃ bound, ∀ fuel ≥ bound, ∀ k, query fuel k = some (requested k results))

end RustyLR.DFS
