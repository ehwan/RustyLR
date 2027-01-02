import RustyLR.QueryTransport
import RustyLR.TablePath

/-! Widening a reduction mask is different from an ordinary quotient.
    The live choices agree for every successful plan. A goto on a dead
    branch may instead have a witness on another lookahead, provided the
    entire reduction prefix uses that same witness. -/
namespace RustyLR.Queries.Sharing
open DFS
open Lookahead (Model linked exposed preserved common_child)

variable {m : Model} {src : Encoding.Source} {s u : Stack} {a n : Nat} {b : Bool}
  {key : Nat → Encoding.Symbol}

private abbrev machine (m : Model) (k : Nat → Encoding.Symbol) (b : Bool) :=
  Lookahead.machine m k b

private theorem offered {q k : Nat} :
    m.offers q k = true ↔ (m.go q k).isSome = true := by
  unfold Lookahead.Model.offers Lookahead.Model.go
  cases row : m.rows[q]? with
  | none =>
    simp [show (default : Encoding.State).gotos = #[] from rfl]
  | some r =>
    cases hit : r.gotos.find? (·.nt == k) with
    | some e =>
      have mem := Array.mem_of_find?_eq_some hit
      have ne := Array.ne_empty_of_mem mem
      have found := Array.find?_some hit
      obtain ⟨i, h, rfl⟩ := Array.mem_iff_getElem.mp mem
      simp [hit, ne]
      exact ⟨i, h, eq_of_beq found⟩
    | none =>
      have miss := Array.find?_eq_none.mp hit
      simp [hit, miss]

-- Every frame used by this proof is still in the uncompressed machine.
private def plain (s : Stack) := ∀ q ∈ s, q.2 = 0

private theorem ordinary (h : Origin (machine m key b) n s) : linked m s ∧ plain s := by
  induction h with
  | root =>
    exact ⟨trivial, by simp [plain]⟩
  | @pop q p tail _ ih =>
    rw [linked] at ih
    exact ⟨ih.1.2, (List.forall_mem_cons.mp ih.2).2⟩
  | @step s a act _ _ _ ih =>
    refine ⟨preserved key b (c := ⟨s, [a], []⟩) ih.1 act, ?_⟩
    have dropped (n : Nat) : plain (s.drop n) := by
      intro _ h
      exact ih.2 _ (List.mem_of_mem_drop h)
    cases s with
    | nil =>
      simp [next, child, transition, plain]
    | cons q qs =>
      cases act with
      | reduce i =>
        cases rule : m.rules[i]? with
        | none =>
          simp [next, child, transition, machine, Lookahead.machine, rule, plain]
        | some r =>
          have base := dropped r.2
          cases pop : (q :: qs).drop r.2 with
          | nil =>
            simp [next, child, transition, machine, Lookahead.machine, rule, pop, plain]
          | cons head tail =>
            rw [pop] at base
            obtain ⟨p, j⟩ := head
            obtain rfl : j = 0 := base (p, j) List.mem_cons_self
            cases go : m.go p r.1
            all_goals simp [next, child, transition, machine, Lookahead.machine, rule, pop, go, plain] at base ⊢
            exact base
      | shift =>
        cases edge : (m.rows[q.1]?.getD default).shifts.find? (·.term == key a) with
        | none =>
          simp [next, child, transition, machine, Lookahead.machine, edge, plain]
        | some e =>
          have dest : (machine m key b |>.lookup q a).edge = some ⟨(e.dst, 0), e.append⟩ := by
            simp [machine, Lookahead.machine, edge]
            rfl
          cases pop : e.append with
          | none =>
            simp only [next, child, transition, dest, pop, bind, Option.bind, pure, Option.getD_some]
            exact List.forall_mem_cons.mpr ⟨rfl, ih.2⟩
          | some n =>
            simp [next, child, transition, dest, pop, guard]
            split
            · exact dropped n
            · exact (show plain [] by simp [plain])

private theorem reduced {q : Position} {xs : Stack} {i : Nat}
    (h : linked m (q :: xs))
    (live : next (machine m key b) (q :: xs) a (.reduce i) ≠ []) :
    ∃ base tail z, Lookahead.Pop m (m.meta i).2 q.1 (xs.map Prod.fst) base.1 (tail.map Prod.fst) ∧
      m.go base.1 (m.meta i).1 = some z ∧
      next (machine m key b) (q :: xs) a (.reduce i) = (z, 0) :: base :: tail := by
  cases rule : m.rules[i]? with
  | none =>
    simp [next, child, transition, machine, Lookahead.machine, rule] at live
  | some r =>
    cases pop : (q :: xs).drop r.2 with
    | nil =>
      simp [next, child, transition, machine, Lookahead.machine, rule, pop] at live
    | cons base tail =>
      rcases base with ⟨p, _ | off⟩
      · cases go : m.go p r.1 with
        | none =>
          simp [next, child, transition, machine, Lookahead.machine, rule, pop, go] at live
        | some z =>
          have eq : m.meta i = r := by
            simp [Lookahead.Model.meta, rule]
          rw [eq]
          refine ⟨_, tail, z, exposed h pop, go, ?_⟩
          simp [next, child, transition, machine, Lookahead.machine, rule, pop, go]
      · simp [next, child, transition, machine, Lookahead.machine, rule, pop] at live

-- Recover either kind of unbounded witness from a DFS observation.
private def Claim (m : Model) (b : Bool) (t : Encoding.Symbol)
    (q : Nat) (xs : List Nat) (k : Nat) : Outcome → Prop
  | .shifted _ => ∃ dest trace, Lookahead.Plan m b t dest q xs trace
  | .visit _ => ∃ trace, Lookahead.Report m b t k q xs trace

private theorem witness {v : Outcome} {k : Nat} (h : linked m s)
    (run : Path (machine m key b) a s v)
    (offer : ∀ w, v = .visit w → offers (machine m key b) w k = true) :
    ∃ q xs, s = q :: xs ∧ Claim m b (key a) q.1 (xs.map Prod.fst) k v := by
  induction run with
  | here s =>
    have here := offer s rfl
    cases s with
    | nil =>
      contradiction
    | cons q xs =>
      exact ⟨q, xs, rfl, [], .here (offered.mpr here)⟩
  | @shift s hit =>
    cases s with
    | nil =>
      simp [choices, moves, order] at hit
    | cons q xs =>
      exact ⟨q, xs, rfl, _, [], .shift (shift_in_order.mp hit) rfl⟩
  | @reduce s i v hit _ ih =>
    cases s with
    | nil =>
      simp [choices, moves, order] at hit
    | cons q xs =>
      obtain ⟨p, ys, eq, claim⟩ := ih (preserved key b (c := ⟨q :: xs, [a], []⟩) h (.reduce i)) offer
      have live : next (machine m key b) (q :: xs) a (.reduce i) ≠ [] := by
        rw [eq]
        simp
      obtain ⟨base, tail, z, pop, go, out⟩ := reduced h live
      rw [out] at eq
      cases eq
      have mem : i ∈ (if b then m.ids q.1 (key a) else m.old q.1 (key a)) := by
        exact reduce_in_order.mp hit
      refine ⟨q, xs, rfl, ?_⟩
      cases v with
      | shifted =>
        obtain ⟨_, _, path⟩ := claim
        exact ⟨_, _, .reduce mem pop go path⟩
      | visit =>
        obtain ⟨_, path⟩ := claim
        exact ⟨_, .step mem pop go path⟩

private def Agree (m : Model) :=
  ∀ t dst q xs tr ext, Lookahead.Plan m ext t dst q xs tr → m.old q t = m.ids q t

private theorem equal_choices {c : Bool} (agree : Agree m) (h : linked m s)
    (live : Takes (machine m key b) s a u) :
    choices (machine m key b) s a = choices (machine m key c) s a := by
  obtain ⟨q, xs, rfl, dst, tr, plan⟩ := witness (k := 0) h live (by simp)
  simp [choices, moves, machine, Lookahead.machine, agree (key a) dst q.fst (List.map Prod.fst xs) tr b plan]

private theorem equal_next (m : Model) (key : Nat → Encoding.Symbol) (s : Stack)
    (a : Nat) (act : Move) (b c : Bool) :
    next (machine m key b) s a act = next (machine m key c) s a act := by
  -- A change in the action list leaves the chosen transition intact.
  have same := congrArg Config.stack (common_child m key ⟨s, [a], []⟩ act)
  cases b with
  | false =>
    cases c
    · rfl
    · exact same
  | true =>
    cases c
    · exact same.symm
    · rfl

private theorem transfer {c : Bool} (agree : Agree m) (h : linked m s)
    (live : Takes (machine m key b) s a u) : Takes (machine m key c) s a u := by
  unfold Takes at live ⊢
  generalize eq : Outcome.shifted u = v at live
  induction live with
  | here =>
    contradiction
  | shift hit =>
    have same := equal_choices (c := c) agree h (Path.shift hit)
    rw [equal_next m key _ a Move.shift b c]
    exact .shift (same ▸ hit)
  | @reduce s i v hit path ih =>
    subst v
    have same := equal_choices (c := c) agree h (.reduce hit path)
    have later := ih (preserved key b (c := ⟨s, [a], []⟩) h (.reduce i)) rfl
    rw [equal_next m key s a (Move.reduce i) b c] at later
    exact .reduce (same ▸ hit) later

private theorem selected {c : Bool} (agree : Agree m) (h : linked m s) {ms : List Move}
    (run : Selected (machine m key b) s a ms u) : Selected (machine m key c) s a ms u := by
  have same := equal_choices (c := c) agree h run.takes
  obtain ⟨act, mem, hit, via⟩ := run
  refine ⟨act, mem, same ▸ hit, ?_⟩
  cases act with
  | shift =>
    simp only [Via, ← equal_next m key s a _ b c]
    exact via
  | reduce i =>
    simp only [Via, ← equal_next m key s a _ b c]
    exact transfer agree (preserved key b (c := ⟨s, [a], []⟩) h (.reduce i)) via

private abbrev index (d : Symbols) := queryIndex d.terms
private abbrev columns (d : Symbols) := queryColumns d.terms

def check (d : Symbols) (key : Nat → Encoding.Symbol) (m : Model) :=
  columns d key m false && columns d key m true

variable {d : Symbols} {q i k : Nat} {xs : List Nat} {t : Encoding.Symbol}

private theorem domain (checked : columns d key m b = true)
    (r : i ∈ (if b then m.ids q t else m.old q t)) :
    (index d t < d.terms + 2 ∧ key (index d t) = t) ∧ i < m.rules.size := by
  have entry : (q, t, i) ∈ Lookahead.entries (if b then m.rows else m.before) := by
    cases b
    · exact Lookahead.entry (rows := m.before) r
    · exact Lookahead.entry (rows := m.rows) r
  have valid := List.all_eq_true.mp checked (q, t, i) entry
  simpa only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] using valid

private def lift (i : Nat) : Position := (i, 0)

private theorem popped {b : Nat} {ys : List Nat} (p : Lookahead.Pop m n q xs b ys) :
    ((q :: xs).map lift).drop n = (b :: ys).map lift := by
  induction p with
  | zero =>
    rfl
  | step _ _ ih =>
    exact ih

private theorem replay_report (checked : columns d key m b = true)
    {tr : List Nat} (run : Lookahead.Report m b t k q xs tr) (col : key a = t) :
    ∃ v, Path (machine m key b) a ((q :: xs).map lift) (.visit v) ∧
      offers (machine m key b) v k = true := by
  induction run with
  | here here =>
    exact ⟨_, .here _, offered.mp here⟩
  | @step q xs base ys i z _ mem pop go _ ih =>
    obtain ⟨u, path, out⟩ := ih
    have good := (domain checked mem).2
    have rule : m.rules[i]? = some (m.meta i) := by
      simp [Lookahead.Model.meta, good]
    have hit : .reduce i ∈ choices (machine m key b) ((q :: xs).map lift) a := by
      apply reduce_in_order.mpr
      change i ∈ (if b then m.ids q (key a) else m.old q (key a))
      rwa [col]
    have step : next (machine m key b) ((q :: xs).map lift) a (.reduce i) =
        (z :: base :: ys).map lift := by
      have baseEq := popped pop
      simp only [List.map_cons, lift] at baseEq
      simp [next, child, transition, machine, Lookahead.machine, rule, baseEq, go, lift]
    exact ⟨u, .reduce hit (step.symm ▸ path), out⟩

private theorem report_iff (checked : columns d key m b = true)
    (h : linked m s) (flat : plain s) :
    Report (machine m key b) d s k ↔ ∃ q xs, s = q :: xs ∧
      ∃ trace t, Lookahead.Report m b t k q.1 (xs.map Prod.fst) trace := by
  constructor
  · rintro ⟨a, _, v, path, out⟩
    have offer : ∀ w, Outcome.visit v = .visit w → offers (machine m key b) w k = true := by
      intro w eq
      cases eq
      exact out
    obtain ⟨q, xs, eq, tr, log⟩ := witness h path offer
    exact ⟨q, xs, eq, tr, key a, log⟩
  · rintro ⟨q, xs, rfl, tr, t, run⟩
    cases tr with
    | nil =>
      cases run with
      | here yes =>
        exact ⟨0, by omega, (q :: xs), .here (q :: xs), offered.mp yes⟩
    | cons i tr =>
      have col : index d t < d.terms + 2 ∧ key (index d t) = t := by
        cases run with
        | step mem =>
          exact (domain checked mem).1
      obtain ⟨v, path, out⟩ := replay_report checked run col.2
      have eq : (q.1 :: xs.map Prod.fst).map lift = q :: xs := by
        change ((q :: xs).map Prod.fst).map lift = _
        rw [List.map_map]
        apply Eq.trans _ (List.map_id (q :: xs))
        apply List.map_congr_left
        intro r mem
        exact Prod.ext rfl (flat r mem).symm
      rw [eq] at path
      exact ⟨(index d t), col.1, v, path, out⟩

/-- A shared row may add dead reductions. All saved first choices still
    have exactly the same successful outcomes. Report equivalence uses
    the existential lookahead from same_reports, not a per-token claim. -/
theorem sound {rules : Array (Nat × Nat)} {w : Tables.Witness}
    (merged : Lookahead.check rules w = .ok ())
    (model : Lookahead.prepare rules w = .ok m) (extra : check d key m = true)
    (limit : Nat) : Preserves (machine m key false) (machine m key true) limit d id := by
  obtain ⟨_, built, live, plans, _, reports, keep⟩ := Lookahead.check_sound merged
  rw [model] at built
  cases built
  have agree : Agree m := by
    intro t dst q xs tr ext path
    cases ext with
    | false =>
      exact live t dst q xs tr path
    | true =>
      exact live t dst q xs tr ((plans ..).mpr path)
  refine ⟨rfl, ?_, ?_, ?_⟩
  · intro s a act _ _ hit
    simp only [List.map_id]
    refine ⟨?_, equal_next ..⟩
    cases s with
    | nil =>
      simp [choices, moves, order] at hit
    | cons q xs =>
      cases act with
      | shift =>
        have yes : m.shift q.1 (key a) = true := by
          exact shift_in_order.mp hit
        exact shift_in_order.mpr yes
      | reduce i =>
        have mem : i ∈ m.old q.1 (key a) := by
          exact reduce_in_order.mp hit
        exact reduce_in_order.mpr (show i ∈ m.ids q.1 (key a) from Lookahead.oldCell keep mem ▸ mem)
  · intro s a h _ ms v
    simp only [List.map_id, exists_eq_right]
    exact ⟨selected agree (ordinary h).1, selected agree (ordinary h).1⟩
  · intro s h k _
    obtain ⟨linked, flat⟩ := ordinary h
    obtain ⟨before, after⟩ := Bool.and_eq_true_iff.mp extra
    simp only [List.map_id, report_iff after linked flat, report_iff before linked flat, reports]

end RustyLR.Queries.Sharing
