import RustyLR.Lookahead
import RustyLR.DFS

/-! Compare DFS before and after widening reduction masks. Work on the
    original states, before the exact quotient and chain compression.
    Only a live branch needs identical alternatives. The existing plan
    proof rules out a shift after any newly enabled reduction. -/

namespace RustyLR.Lookahead
open DFS

variable {m : Model} {symbol : Nat → Encoding.Symbol} {ext : Bool}

private def shiftEdge (e : Encoding.Shift) : DFS.Shift :=
  ⟨(e.dst, 0), e.append⟩

/-- The two machines are indexed by the same terminal numbering. Their
    preferences, folds and successor labels come from the shared rows. -/
def machine (m : Model) (symbol : Nat → Encoding.Symbol) (ext : Bool) : Machine where
  lookup pos a :=
    let q := pos.1
    let t := symbol a
    let row := m.rows[q]?.getD default
    let rules := if ext then m.ids q t else m.old q t
    ⟨⟨rules, m.shift q t, row.preferences.contains t⟩,
      (row.shifts.find? (·.term == t)).map shiftEdge⟩
  rule id := m.rules[id]?
  goto := m.go

-- A predecessor edge is required at each actual pop, including a pop
-- exposing a frame pushed before the current lookahead.
def linked (m : Model) : List Position → Prop
  | q :: b :: xs => b.1 ∈ m.pred q.1 ∧ linked m (b :: xs)
  | _ => True

private theorem dropped {stack : List Position} (ok : linked m stack) (n : Nat) :
    linked m (stack.drop n) := by
  induction n generalizing stack with
  | zero =>
    exact ok
  | succ n ih =>
    cases stack with
    | nil =>
      simp [linked]
    | cons q xs =>
      apply ih (stack := xs)
      cases xs with
      | nil =>
        trivial
      | cons =>
        rw [linked] at ok
        exact ok.2

theorem exposed {k : Nat} {q : Position} {xs : List Position} {b : Position}
    {ys : List Position} (ok : linked m (q :: xs))
    (pop : (q :: xs).drop k = b :: ys) :
    Pop m k q.1 (xs.map Prod.fst) b.1 (ys.map Prod.fst) := by
  induction k generalizing q xs with
  | zero =>
    cases pop
    exact .zero ..
  | succ k ih =>
    cases xs with
    | nil =>
      simp at pop
    | cons p more =>
      rw [linked] at ok
      exact .step ok.1 (ih ok.2 pop)

theorem preserved (t : Nat → Encoding.Symbol) (b : Bool)
    {c : Config} (ok : linked m c.stack) (act : Move) :
    linked m (child (machine m t b) c act).stack := by
  rcases c with ⟨_ | ⟨q, xs⟩, _ | ⟨a, as⟩, h⟩
  · simp [child, transition, linked]
  · simp [child, transition, linked]
  · simp [child, transition, linked]
  change linked m (q :: xs) at ok
  cases act with
  | reduce id =>
    cases rule : m.rules[id]? with
    | none =>
      simp [child, transition, machine, rule, linked]
    | some r =>
      cases pop : (q :: xs).drop r.2 with
      | nil =>
        simp [child, transition, machine, rule, pop, linked]
      | cons base tail =>
        rcases base with ⟨s, _ | off⟩
        · cases go : m.go s r.1 with
          | none =>
            simp [child, transition, machine, rule, pop, go, linked]
          | some z =>
            have rest := dropped ok r.2
            rw [pop] at rest
            simp [child, transition, machine, rule, pop, go]
            exact And.intro (Model.pred_goto go) rest
        · simp [child, transition, machine, rule, pop, linked]
  | shift =>
    cases edge : (m.rows[q.1]?.getD default).shifts.find? (·.term == t a) with
    | none =>
      simp [child, transition, machine, edge, linked]
    | some e =>
      cases pop : (shiftEdge e).append with
      | none =>
        simp [child, transition, machine, edge, pop]
        exact And.intro (Model.pred_shift (Array.mem_of_find?_eq_some edge)) ok
      | some n =>
        simp [child, transition, machine, edge, pop, guard]
        split
        · exact dropped ok n
        · trivial

private theorem blocked_stack (t : Machine) (n : Nat) (input : List Nat) :
    paths t n ⟨[], input, []⟩ = [] := by
  cases n
  all_goals simp [paths, accepted, moves, order]

private theorem shift_member {p : DFS.Plan} (h : Move.shift ∈ order p) : p.shift = true := by
  rcases p with ⟨rs, a, b⟩
  cases a
  all_goals cases b
  all_goals simp_all [order]

/-- Any successful DFS branch must shift the present token. The reductions
    leading to the first such shift constitute a plan on the actual stack. -/
private theorem first_plan {q : Position} {xs : List Position} {a : Nat} {rest : List Nat}
    {h : Trace} {n : Nat}
    (ok : linked m (q :: xs))
    (live : paths (machine m symbol ext) n ⟨q :: xs, a :: rest, h⟩ ≠ []) :
    ∃ atShift trace, Plan m ext (symbol a) atShift q.1 (xs.map Prod.fst) trace := by
  induction n generalizing q xs h with
  | zero =>
    exact (live rfl).elim
  | succ n ih =>
    simp only [paths, accepted, List.isEmpty_cons, Bool.not_false, Bool.true_and,
      Bool.false_eq_true, ↓reduceIte, Ne, List.flatMap_eq_nil_iff] at live
    obtain ⟨act, bad⟩ := Classical.not_forall.mp live
    obtain ⟨enabled, next⟩ := Classical.not_imp.mp bad
    cases act with
    | shift =>
      exact ⟨_, [], .shift (shift_member enabled) rfl⟩
    | reduce id =>
      have linkedNext := preserved symbol ext (c := ⟨q :: xs, a :: rest, h⟩) ok (.reduce id)
      have member := reduce_member enabled
      cases rule : m.rules[id]? with
      | none =>
        simp [child, transition, machine, rule, blocked_stack] at next
      | some ruleInfo =>
        cases pop : (q :: xs).drop ruleInfo.2 with
        | nil =>
          simp [child, transition, machine, rule, pop, blocked_stack] at next
        | cons base tail =>
          rcases base with ⟨s, _ | off⟩
          · cases go : m.go s ruleInfo.1 with
            | none =>
              simp [child, transition, machine, rule, pop, go, blocked_stack] at next
            | some z =>
              simp [child, transition, machine, rule, pop, go] at next linkedNext
              obtain ⟨landing, trace, plan⟩ := ih linkedNext next
              have eqRule : m.meta id = ruleInfo := by
                simp [Model.meta, rule]
              refine ⟨landing, id :: trace, .reduce member ?_ ?_ plan⟩
              · rw [eqRule]
                exact exposed ok pop
              · rw [eqRule]
                exact go
          · simp [child, transition, machine, rule, pop, blocked_stack] at next

private def Compatible (m : Model) : Prop :=
  ∀ t atShift q stack trace ext, Plan m ext t atShift q stack trace → m.old q t = m.ids q t

private theorem live_moves (agree : Compatible m) {c : Config} {n : Nat}
    (ok : linked m c.stack) (live : paths (machine m symbol ext) n c ≠ []) :
    moves (machine m symbol false) c = moves (machine m symbol true) c := by
  rcases c with ⟨_ | ⟨q, xs⟩, _ | ⟨a, as⟩, h⟩
  all_goals try rfl
  obtain ⟨atShift, trace, plan⟩ := first_plan ok live
  simp [moves, machine, agree (symbol a) atShift q.fst (List.map Prod.fst xs) trace ext plan]

theorem common_child (m : Model) (s : Nat → Encoding.Symbol) (c : Config) (act : Move) :
    child (machine m s false) c act = child (machine m s true) c act := by
  rcases c with ⟨_ | ⟨q, xs⟩, _ | ⟨a, as⟩, h⟩
  all_goals cases act
  all_goals rfl

private theorem ordered_paths (agree : Compatible m) (s : Nat → Encoding.Symbol)
    (n : Nat) (c : Config) (ok : linked m c.stack) :
    paths (machine m s false) n c = paths (machine m s true) n c := by
  induction n generalizing c with
  | zero =>
    rfl
  | succ n ih =>
    by_cases same : moves (machine m s false) c = moves (machine m s true) c
    · cases done : accepted c with
      | true =>
        simp [paths, done]
      | false =>
        simp only [paths, done, Bool.false_eq_true, ↓reduceIte, same, List.flatMap_def]
        apply congrArg List.flatten
        apply List.map_congr_left
        intro act _
        rw [common_child]
        exact ih (child (machine m s true) c act) (preserved s true ok act)
    · have dead (b : Bool) : paths (machine m s b) (n + 1) c = [] := by
        apply Classical.byContradiction
        exact fun live => same (live_moves agree ok live)
      exact (dead false).trans (dead true).symm

/-- The unquotiented model uses the original numbering on both sides.
    Equality is of lists at every depth, including empty lists and repeated
    traces. No depth limit is used when verifying a certificate. -/
def Model.Ordered (m : Model) : Prop :=
  ∀ (s : Nat → Encoding.Symbol) input depth,
    let c : Config := ⟨[(0, 0)], input, []⟩
    paths (machine m s false) depth c = paths (machine m s true) depth c

theorem same_order {rules : Array (Nat × Nat)} {w : Tables.Witness} (ok : check rules w = .ok ()) :
    ∃ m, prepare rules w = .ok m ∧ m.Ordered := by
  obtain ⟨m, h, live, plans, _⟩ := check_sound ok
  refine ⟨m, h, ?_⟩
  have compatible : Compatible m := by
    intro t atShift q stack trace ext plan
    cases ext with
    | false =>
      exact live t atShift q stack trace plan
    | true =>
      exact live t atShift q stack trace ((plans t atShift q stack trace).mpr plan)
  exact fun s input depth => ordered_paths compatible s depth ⟨[(0, 0)], input, []⟩ trivial

structure Guards where
  planned : Bool
  seeds : Array (Nat × Nat)
  cells : Array (Nat × Nat)
  deriving Lean.FromJson, Lean.ToJson

/-- Retain the pair until the encoding is available. The same witnesses
    must justify the widened choices, both row maps and guard coordinates. -/
structure Sharing where
  proposal : Tables.Witness
  compression : Tables.Witness
  guards : Guards

def Sharing.verify (s : Sharing) (rules : Array (Nat × Nat))
    (output : Array Encoding.State) : Except String Unit := do
  unless s.compression.pass == "Compress" && s.proposal.output == s.compression.input &&
      s.compression.output == output do throw "disconnected table witnesses"
  check rules s.proposal
  Tables.check s.compression
  checkGuards s.proposal s.compression s.guards.planned s.guards.seeds s.guards.cells

def Sharing.Valid (s : Sharing) (source : Encoding.Source) : Prop :=
  ∃ m, prepare source.rules s.proposal = .ok m ∧
    m.before = s.proposal.input ∧ m.rules = source.rules ∧ m.Ordered ∧
    check source.rules s.proposal = .ok () ∧
    s.proposal.output = s.compression.input ∧ s.compression.output = source.states ∧
    Tables.Correspond {s.proposal with pass := "Minimize", input := m.rows}
      s.compression source.states ∧
    Planning s.proposal s.compression s.guards.planned s.guards.seeds s.guards.cells ∧
    checkGuards s.proposal s.compression s.guards.planned s.guards.seeds s.guards.cells = .ok ()

theorem Sharing.sound {s : Sharing} {source : Encoding.Source}
    (ok : s.verify source.rules source.states = .ok ()) : s.Valid source := by
  unfold verify at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i linked
  simp only [Bool.and_eq_true, beq_iff_eq] at linked
  cases first : check source.rules s.proposal with
  | error e =>
    simp [first, bind, Except.bind] at ok
  | ok u =>
    cases last : Tables.check s.compression with
    | error e =>
      simp [first, last, bind, Except.bind] at ok
    | ok v =>
      obtain ⟨m, prepared, ordered⟩ := same_order first
      obtain ⟨src, rules, exactMap⟩ := quotient prepared
      simp only [first, last, bind, Except.bind] at ok
      refine ⟨m, prepared, src, rules, ordered, first, linked.1.2, linked.2, ?_, guards_sound ok, ok⟩
      rw [← linked.2]
      exact Tables.compose exactMap last rfl linked.1.1 linked.1.2

end RustyLR.Lookahead
