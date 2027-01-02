import RustyLR.Path

/-! Ordered, occurrence-preserving search. The checker owns all pending
    jobs. A producer cannot make a result first by deleting a sibling. -/
namespace RustyLR.Enumeration
open DFS Path

structure Answer where
  slots : List Nat
  trace : Trace
  deriving DecidableEq, Repr

structure Task where
  config : Config
  rev : List Nat := []

def Task.answer (j : Task) : Answer := ⟨j.rev.reverse, j.config.history.reverse⟩

def Task.next (j : Task) (t : Machine) (m : Move) (rev : List Nat) : Task :=
  ⟨child t j.config m, rev⟩

/-- Number *occurrences* of moves. Repeated reductions retain distinct slots. -/
def number (t : Machine) (j : Task) : Nat → List Move → List Task
  | _, [] => []
  | k, m :: ms => j.next t m (k :: j.rev) :: number t j (k + 1) ms

def children (t : Machine) (j : Task) : List Task :=
  match order (moves t j.config) with
  | [m] => [j.next t m j.rev]
  | ms => number t j 0 ms

/-- Mathematical reference with a proof-only bound on tree height. -/
def reference (t : Machine) : Nat → Task → List Answer
  | 0, _ => []
  | n + 1, j =>
    if accepted j.config then [j.answer]
    else (children t j).flatMap (reference t n)

private theorem number_map (t : Machine) (j : Task) (k : Nat) (ms : List Move) :
    (number t j k ms).map Task.config = ms.map (child t j.config) := by
  induction ms generalizing k with
  | nil =>
    rfl
  | cons m ms ih =>
    simp [number, Task.next, ih]

theorem children_map (t : Machine) (j : Task) :
    (children t j).map Task.config = (order (moves t j.config)).map (child t j.config) := by
  unfold children
  split
  · rename_i eq
    rw [eq]
    rfl
  · exact number_map t j 0 (order (moves t j.config))

/-- Erasing slots preserves the decoded DFS order, including multiplicity. -/
theorem erase (t : Machine) (n : Nat) (j : Task) :
    (reference t n j).map Answer.trace = paths t n j.config := by
  induction n generalizing j with
  | zero =>
    rfl
  | succ n ih =>
    rw [reference, paths]
    split
    · rfl
    · have eq := congrArg (List.flatMap (paths t n)) (children_map t j)
      simpa [List.map_flatMap, List.flatMap_map, Function.comp_def, ih] using eq

private theorem subtrees {t : Machine} {n : Nat} {j : Task}
    (bound : covered t (n + 1) j.config = true) (active : accepted j.config = false) :
    ∀ k ∈ children t j, covered t n k.config = true := by
  rw [covered, active, Bool.false_or, List.all_eq_true] at bound
  intro k h
  have mem := List.mem_map_of_mem (f := Task.config) h
  rw [children_map] at mem
  obtain ⟨m, hm, eq⟩ := List.mem_map.mp mem
  rw [← eq]
  exact (Bool.and_eq_true_iff.mp (bound m hm)).2

/-- Each pending job denotes a complete subtree. The bounds are ghosts:
    the executable loop keeps only the unexplored jobs and one global budget. -/
inductive Agenda (t : Machine) : List Task → List Answer → Prop
  | nil : Agenda t [] []
  | cons {j : Task} {n : Nat} {js : List Task} {xs : List Answer} :
      covered t n j.config = true → Agenda t js xs →
      Agenda t (j :: js) (reference t n j ++ xs)

theorem Agenda.prepend {t : Machine} {js : List Task} {xs : List Answer}
    (tail : Agenda t js xs) (ys : List Task) (n : Nat)
    (bound : ∀ k ∈ ys, covered t n k.config = true) :
    Agenda t (ys ++ js) (ys.flatMap (reference t n) ++ xs) := by
  induction ys with
  | nil =>
    exact tail
  | cons y ys ih =>
    rw [List.cons_append, List.flatMap_cons, List.append_assoc]
    exact .cons (bound y (by simp)) (ih fun k h => bound k (by simp [h]))

def want {α : Type} (limit : Option Nat) (xs : List α) : List α :=
  match limit with
  | none => xs
  | some k => xs.take k

/-- An evaluator can reject a syntactic success by returning none. Syntax
    enumeration always keeps it. The bound charges visits to configurations,
    including dead ends, across the entire search. -/
def scan {α : Type} (t : Machine) (evaluate : Answer → Option α) :
    Nat → Option Nat → List Task → List α → Except String (List α)
  | _, _, [], acc => .ok acc.reverse
  | _, some 0, _, acc => .ok acc.reverse
  | 0, _, _, _ => .error "search step limit reached"
  | fuel + 1, limit, j :: js, acc =>
    if accepted j.config then
      match evaluate j.answer with
      | none => scan t evaluate fuel limit js acc
      | some x => scan t evaluate fuel (limit.map Nat.pred) js (x :: acc)
    else scan t evaluate fuel limit (children t j ++ js) acc

private theorem want_cons {α : Type} (limit : Option Nat) (more : limit ≠ some 0)
    (x : α) (xs : List α) :
    want limit (x :: xs) = x :: want (limit.map Nat.pred) xs := by
  match limit with
  | none =>
    rfl
  | some 0 =>
    contradiction
  | some (_ + 1) =>
    rfl

theorem scan_sound {α : Type} {t : Machine} {evaluate : Answer → Option α} {fuel : Nat}
    {limit : Option Nat} {jobs : List Task} {xs : List Answer} {acc : List α} {ys : List α}
    (agenda : Agenda t jobs xs) (ok : scan t evaluate fuel limit jobs acc = .ok ys) :
    ys = acc.reverse ++ want limit (xs.filterMap evaluate) := by
  induction fuel generalizing limit jobs xs acc with
  | zero =>
    cases agenda with
    | nil =>
      cases limit
      all_goals simp [scan, want] at ok ⊢
      all_goals exact ok.symm
    | cons =>
      match limit with
      | some 0 =>
        simpa [scan, want] using (Except.ok.inj ok).symm
      | some (_ + 1) | none =>
        simp [scan] at ok
  | succ fuel ih =>
    cases agenda with
    | nil =>
      cases limit
      all_goals simp [scan, want] at ok ⊢
      all_goals exact ok.symm
    | @cons j n js rest bound tail =>
      by_cases zero : limit = some 0
      · subst limit
        simp [scan, want] at ok ⊢
        exact ok.symm
      · rw [scan] at ok
        all_goals try exact zero
        cases n with
        | zero =>
          simp [covered] at bound
        | succ n =>
          rw [reference]
          cases active : accepted j.config with
          | false =>
            simp only [active, Bool.false_eq_true, ↓reduceIte] at ok ⊢
            exact ih (tail.prepend (children t j) n (subtrees bound active)) ok
          | true =>
            simp only [active, ↓reduceIte, List.cons_append, List.nil_append, List.filterMap_cons] at ok ⊢
            cases outcome : evaluate j.answer with
            | none =>
              simp only [outcome] at ok ⊢
              exact ih tail ok
            | some x =>
              simp only [outcome] at ok ⊢
              rw [want_cons limit zero]
              simpa using ih tail ok

theorem mem_number {t : Machine} {j : Task} {k : Nat} {ms : List Move} {q : Task} :
    q ∈ number t j k ms ↔
    ∃ i m, ms[i]? = some m ∧ q = j.next t m ((k + i) :: j.rev) := by
  induction ms generalizing k with
  | nil =>
    simp [number]
  | cons m ms ih =>
    rw [number, List.mem_cons, ih]
    constructor
    · rintro (eq | ⟨i, x, atI, eq⟩)
      · exact ⟨0, m, rfl, eq⟩
      · exact ⟨i + 1, x, atI, by rwa [show k + (i + 1) = k + 1 + i by omega]⟩
    · rintro ⟨i, x, atI, eq⟩
      cases i with
      | zero =>
        simp at atI
        subst x
        exact .inl eq
      | succ i =>
        exact .inr ⟨i, x, atI, by rwa [show k + 1 + i = k + i.succ by omega]⟩

private theorem edge_of_mem {t : Machine} {j q : Task} (mem : q ∈ children t j) :
    ∃ (m : Move) (ds : List Nat), q = j.next t m (ds.reverse ++ j.rev) ∧
      ∀ rest, pick (order (moves t j.config)) (ds ++ rest) = some (m, rest) := by
  unfold children at mem
  cases h : order (moves t j.config) with
  | nil =>
    simp [h, number] at mem
  | cons m ms =>
    cases ms with
    | nil =>
      simp [h] at mem
      exact ⟨m, [], mem, fun _ => rfl⟩
    | cons x ms =>
      rw [h] at mem
      obtain ⟨i, y, atI, eq⟩ := mem_number.mp mem
      exact ⟨y, [i], by simpa using eq, fun rest => by simp [pick, atI]⟩

private theorem mem_of_pick {t : Machine} {j : Task} {js : List Nat} {m : Move} {rest : List Nat}
    (ok : pick (order (moves t j.config)) js = some (m, rest)) :
    ∃ ds : List Nat, js = ds ++ rest ∧ j.next t m (ds.reverse ++ j.rev) ∈ children t j := by
  unfold children
  generalize order (moves t j.config) = ms at ok ⊢
  unfold pick at ok
  split at ok
  · contradiction
  · simp at ok
    exact ⟨[], ok.2, by simp [ok.1]⟩
  · contradiction
  · rename_i a b ms i tail
    obtain ⟨y, atI, eq⟩ := Option.map_eq_some_iff.mp ok
    cases eq
    exact ⟨[i], rfl, mem_number.mpr ⟨i, m, atI, by simp⟩⟩

theorem member {t : Machine} {n : Nat} {j : Task} {a : Answer}
    (bound : covered t n j.config = true) :
    a ∈ reference t n j ↔ ∃ js tr, Occurrence t j.config js tr ∧
      a.slots = j.rev.reverse ++ js ∧ a.trace = j.config.history.reverse ++ tr := by
  induction n generalizing j with
  | zero =>
    simp [covered] at bound
  | succ n ih =>
    rw [reference]
    cases active : accepted j.config with
    | true =>
      simp only [↓reduceIte, List.mem_singleton]
      constructor
      · rintro rfl
        exact ⟨[], [], .done active, by simp [Task.answer]⟩
      · rintro ⟨js, tr, run, slots, trace⟩
        cases run with
        | done =>
          cases a
          simp_all [Task.answer]
        | step bad =>
          simp [active] at bad
    | false =>
      simp only [Bool.false_eq_true, ↓reduceIte, List.mem_flatMap]
      have smaller := subtrees bound active
      rw [covered, active, Bool.false_or, List.all_eq_true] at bound
      constructor
      · rintro ⟨q, hq, found⟩
        obtain ⟨js, tr, run, slots, trace⟩ := (ih (smaller q hq)).mp found
        obtain ⟨m, ds, rfl, action⟩ := edge_of_mem hq
        have edge := (Bool.and_eq_true_iff.mp (bound m (pick_mem (action js)))).1
        obtain ⟨d, hd⟩ := Option.isSome_iff_exists.mp edge
        refine ⟨ds ++ js, m :: tr, .step active (action js) hd ?_, ?_, ?_⟩
        · simpa [Task.next, child, hd] using run
        · simpa [Task.next] using slots
        · simpa [Task.next, child, hd, Path.history hd] using trace
      · rintro ⟨js, tr, run, slots, trace⟩
        cases run with
        | done bad =>
          simp [active] at bad
        | step _ choice edge sub =>
          rename_i m rest d tr before
          obtain ⟨ds, rfl, hq⟩ := mem_of_pick (t := t) (j := j) choice
          refine ⟨_, hq, (ih (smaller (j.next t m (ds.reverse ++ j.rev)) hq)).mpr ⟨rest, tr, ?_, ?_, ?_⟩⟩
          · simpa [Task.next, child, edge] using sub
          · simpa [Task.next] using slots
          · simpa [Task.next, child, edge, Path.history edge] using trace

private theorem distinct_number {t : Machine} {j : Task} {n k : Nat} {ms : List Move}
    (bound : ∀ q ∈ number t j k ms, covered t n q.config = true)
    (unique : ∀ q ∈ number t j k ms, ((reference t n q).map Answer.slots).Nodup) :
    (((number t j k ms).flatMap (reference t n)).map Answer.slots).Nodup := by
  induction ms generalizing k with
  | nil =>
    simp [number]
  | cons m ms ih =>
    rw [number, List.flatMap_cons, List.map_append, List.Nodup, List.pairwise_append]
    rw [number] at bound unique

    -- Each subtree has distinct addresses by its own depth bound.
    let head := j.next t m (k :: j.rev)
    let rest := number t j (k + 1) ms
    refine ⟨unique head (.head rest), ?_, ?_⟩
    · apply ih
      · exact fun q h => bound q (.tail head h)
      · exact fun q h => unique q (.tail head h)

    -- The first subtree uses slot k. All later slots start at k + 1.
    intro l hl r hr
    obtain ⟨a, ha, rfl⟩ := List.mem_map.mp hl
    obtain ⟨b, hb, rfl⟩ := List.mem_map.mp hr
    obtain ⟨q, hq, hb⟩ := List.mem_flatMap.mp hb
    obtain ⟨_, _, _, left, _⟩ := (member (bound head (.head rest))).mp ha
    obtain ⟨_, _, _, right, _⟩ := (member (bound q (.tail head hq))).mp hb
    obtain ⟨i, _, _, rfl⟩ := mem_number.mp hq
    simp [left, right, head, Task.next]
    omega

/-- Even two slots containing the same reduction yield different addresses. -/
theorem addresses {t : Machine} {j : Task} {n : Nat} (bound : covered t n j.config = true) :
    ((reference t n j).map Answer.slots).Nodup := by
  induction n generalizing j with
  | zero =>
    simp [reference]
  | succ n ih =>
    rw [reference]
    cases active : accepted j.config with
    | true =>
      simp
    | false =>
      have below := subtrees bound active
      simp only [Bool.false_eq_true, ↓reduceIte]
      unfold children at below ⊢
      split at below
      · simpa using ih (below _ List.mem_cons_self)
      · exact distinct_number below fun q h => ih (below q h)

def start (s : Session) (i : Input) : Task := ⟨i.root s.emission, []⟩

def Answer.witness (i : Input) (a : Answer) : Witness := ⟨1, i.start, a.slots⟩

def enumerate {α : Type} (s : Session) (i : Input) (fuel : Nat)
    (limit : Option Nat) (evaluate : Answer → Option α) : Except String (List α) :=
  scan s.table.machine evaluate fuel limit [start s i] []

theorem enumerate_sound {α : Type} {records : Generator.Records} {i : Input} {s : Session}
    {fuel : Nat} {limit : Option Nat} {evaluate : Answer → Option α} {ys : List α}
    (loaded : load records i = .ok s) (ok : enumerate s i fuel limit evaluate = .ok ys) :
    ∃ n, covered s.table.machine n (i.root s.emission) = true ∧
      ys = want limit ((reference s.table.machine n (start s i)).filterMap evaluate) := by
  obtain ⟨n, bound⟩ := (load_sound loaded).complete
  -- Enumeration starts with one pending root and no other work.
  have jobs : Agenda s.table.machine [start s i]
      (reference s.table.machine n (start s i) ++ []) := by
    exact .cons (j := start s i) bound .nil
  exists n
  exact ⟨bound, by simpa using scan_sound jobs ok⟩

/-- The consumer selects the claim. A zero-length prefix, like DFS.requested,
    requires a nonempty result stream. Only an exhaustive list can be empty
    because the word has no accepting path. -/
inductive Request where
  | first (count : Nat)
  | all
  | single
  deriving Repr

def Request.limit : Request → Option Nat
  | .first k => some (max 1 k)
  | _ => none

def Request.matches {α : Type} [DecidableEq α] (req : Request) (got expected : List α) : Prop :=
  match req with
  | .first k => got ≠ [] ∧ expected.length = k ∧ expected = got.take k
  | .single => expected.length = 1 ∧ expected = got
  | .all => expected = got

instance {α : Type} [DecidableEq α] (req : Request) (got expected : List α) :
    Decidable (req.matches got expected) := by
  unfold Request.matches
  cases req
  all_goals infer_instance

theorem Request.matches_want {α : Type} [DecidableEq α] (req : Request) (xs ys : List α) :
    req.matches (want req.limit xs) ys ↔ req.matches xs ys := by
  cases req with
  | first k =>
    cases xs with
    | nil =>
      simp [Request.matches, Request.limit, want]
    | cons x xs =>
      have pos : max 1 k ≠ 0 := by
        omega
      simp [Request.matches, Request.limit, want, List.take_take, Nat.min_eq_left (show k ≤ max 1 k by omega), pos]
  | _ =>
    rfl

/-- A single excess answer refutes an exhaustive claim. A successful
    comparison must have stopped before the cap, hence reached exhaustion. -/
def Request.probe (req : Request) (expected : Nat) : Option Nat :=
  match req with
  | .first _ => req.limit
  | .single => some 2
  | .all => some (expected + 1)

private theorem complete_take {α : Type} {xs ys : List α} {k : Nat}
    (short : ys.length < k) (same : xs.take k = ys) : xs = ys := by
  have len := congrArg List.length same
  rw [List.length_take] at len
  rwa [List.take_of_length_le (show xs.length ≤ k by omega)] at same

theorem Request.confirmed {α β : Type} [DecidableEq α] (req : Request) {xs : List β}
    {got expected : List α}
    (f : α → β) (eq : want (req.probe expected.length) xs = got.map f)
    (ok : req.matches got expected) : want req.limit xs = got.map f := by
  cases req with
  | first =>
    exact eq
  | single =>
    obtain ⟨one, rfl⟩ := ok
    exact complete_take (k := 2) (by simp [one]) eq
  | all =>
    change expected = got at ok
    subst expected
    exact complete_take (k := got.length + 1) (by simp) eq

/-- A completed probe decides the same proposition in either direction.
    An exhausted search budget does not provide a completed probe. -/
theorem Request.probe_iff {α : Type} [DecidableEq α] (req : Request) (xs ys : List α) :
    req.matches (want (req.probe ys.length) xs) ys ↔ req.matches xs ys := by
  constructor
  · intro matched
    have eq := req.confirmed (xs := xs) id (by rw [List.map_id]) matched
    rw [List.map_id] at eq
    apply (req.matches_want xs ys).mp
    rwa [eq]
  · intro matched
    cases req with
    | first k =>
      exact (Request.matches_want (first k) xs ys).mpr matched
    | single =>
      obtain ⟨one, rfl⟩ := matched
      exact ⟨one, (List.take_of_length_le (show ys.length ≤ 2 by omega)).symm⟩
    | all =>
      change ys = xs at matched
      subst ys
      exact (List.take_of_length_le (show xs.length ≤ xs.length + 1 by omega)).symm

def check {α : Type} [DecidableEq α] (s : Session) (i : Input) (fuel : Nat)
    (req : Request) (evaluate : Answer → Option α) (expected : List α) : Except String Unit :=
  match enumerate s i fuel (req.probe expected.length) evaluate with
  | .error e => .error e
  | .ok got => if req.matches got expected then .ok ()
               else .error "different answers, count or order"

theorem check_sound {α : Type} [DecidableEq α] {records : Generator.Records} {i : Input}
    {s : Session} {fuel : Nat} {req : Request} {evaluate : Answer → Option α} {ys : List α}
    (loaded : load records i = .ok s) (ok : check s i fuel req evaluate ys = .ok ()) :
    ∃ n, covered s.table.machine n (i.root s.emission) = true ∧
      req.matches ((reference s.table.machine n (start s i)).filterMap evaluate) ys := by
  unfold check at ok
  split at ok
  · contradiction
  rename_i got search
  split at ok
  case isFalse =>
    contradiction
  rename_i matched
  obtain ⟨n, bound, rfl⟩ := enumerate_sound loaded search
  exact ⟨n, bound, (req.probe_iff _ ys).mp matched⟩

def syntaxAnswer (i : Input) (a : Answer) : Option Witness := some (a.witness i)

theorem syntax_sound {records : Generator.Records} {i : Input} {s : Session} {fuel : Nat}
    {req : Request} {ys : List Witness} (loaded : load records i = .ok s)
    (ok : check s i fuel req (syntaxAnswer i) ys = .ok ()) :
    ∃ n, covered s.table.machine n (i.root s.emission) = true ∧
      req.matches ((reference s.table.machine n (start s i)).map (Answer.witness i)) ys := by
  obtain ⟨n, bound, h⟩ := check_sound loaded ok
  have eq (xs : List Answer) : xs.filterMap (syntaxAnswer i) = xs.map (Answer.witness i) := by
    induction xs with
    | nil =>
      rfl
    | cons _ _ ih =>
      simp [syntaxAnswer, ih]
  rw [eq] at h
  exact ⟨n, bound, h⟩

/-- Two distinct addresses suffice. No earlier or later path needs to be run. -/
def two (s : Session) (i : Input) (fuel : Nat) : List Witness → Except String Unit
  | [a, b] => do
    if a.slots = b.slots then throw "expected two different addresses"
    let _ ← Path.check s i a fuel
    let _ ← Path.check s i b fuel
  | _ => .error "expected two witnesses"

theorem two_sound {records : Generator.Records} {i : Input} {s : Session} {fuel : Nat}
    {ws : List Witness} (loaded : load records i = .ok s)
    (ok : two s i fuel ws = .ok ()) :
    ∃ a b x y, ws = [a, b] ∧ a.slots ≠ b.slots ∧
      Occurrence s.table.machine (i.root s.emission) a.slots x ∧
      Occurrence s.table.machine (i.root s.emission) b.slots y := by
  unfold two at ok
  split at ok
  all_goals try contradiction
  rename_i a b
  by_cases eq : a.slots = b.slots
  · simp [eq, bind, Except.bind, throw] at ok
  cases left : Path.check s i a fuel
  all_goals cases right : Path.check s i b fuel
  all_goals simp [eq, bind, Except.bind, pure, Except.pure, left, right] at ok
  exact ⟨a, b, _, _, rfl, eq, (Path.check_sound loaded left).2.2.2.1,
    (Path.check_sound loaded right).2.2.2.1⟩

end RustyLR.Enumeration
