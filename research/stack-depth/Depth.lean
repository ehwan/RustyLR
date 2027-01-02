import RustyLR.Lookahead
import Lean.Elab.Command
import Lean.Util.CollectAxioms

/-! Peak logical stack depth of one syntax path, including failing prefixes.
    Keep the lookahead fixed until a shift. Only a suffix built since that
    shift can exceed the starting height. No termination assumption. -/
namespace RustyLR.Depth
open Encoding Lookahead

/-- A candidate predecessor graph for edges built entirely on the current
    lookahead, with a bounded rank on its vertices. Synthesis is untrusted. -/
structure Witness where
  limit : Nat := 0
  parents : Std.HashMap Symbol (Array (List Nat)) := {}
  ranks : Std.HashMap (Symbol × Nat) Nat := {}

-- These parents describe only new frames. Lookahead.ordinary separately
-- indexes every shift and goto for the full stack model.
def Witness.pred (w : Witness) (t : Symbol) (q : Nat) :=
  (w.parents.getD t #[])[q]?.getD []

def Witness.layer (w : Witness) (t : Symbol) : Nat → List Nat → List Nat
  | 0, qs => qs
  | n + 1, qs => w.layer t n (qs.flatMap (w.pred t)).eraseDups

def Witness.rank (w : Witness) (t : Symbol) (q : Nat) :=
  min (w.ranks.getD (t, q) 0) w.limit

/-- Include every empty reduction and close under reductions of entirely
    new frames. Missing gotos give no successor in this relation. -/
def checks (m : Model) (w : Witness) : Bool :=
  (entries m.rows).all fun (q, t, id) =>
    let rule := m.meta id
    (w.layer t rule.2 [q]).all fun b =>
      match m.go b rule.1 with
      | none => true
      | some d => (w.pred t d).contains b && w.rank t d < w.rank t b

variable {m : Model} {w : Witness} {t : Symbol} {cap : Nat}

/-- Stacks are top first. The part above the old budget is a path of
    strictly decreasing ranks, read from the base towards the top. -/
inductive Fits (w : Witness) (t : Symbol) (cap : Nat) : List Nat → Prop
  | old {s : List Nat} : s.length ≤ cap → Fits w t cap s
  | push {b : Nat} {xs : List Nat} {d : Nat} : Fits w t cap (b :: xs) → b ∈ w.pred t d →
      w.rank t d < w.rank t b → Fits w t cap (d :: b :: xs)

theorem Fits.bound {s : List Nat} (fit : Fits w t cap s) : s.length ≤ cap + w.limit := by
  have aux : s.length + w.rank t (s.headD 0) ≤ cap + w.limit := by
    induction fit with
    | old h =>
      exact Nat.add_le_add h (Nat.min_le_right ..)
    | push _ _ lt ih =>
      simp only [List.length_cons, List.headD_cons] at ih ⊢
      omega
  omega

/-- If a reduction pops through the new suffix it frees at least one
    old slot. Otherwise the exposed base is among the checked predecessors. -/
theorem Fits.pop {n q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat}
    (fit : Fits w t cap (q :: xs))
    (drop : (q :: xs).drop n = b :: ys) {qs : List Nat} (seen : q ∈ qs) :
    (b :: ys).length < cap ∨
      (Fits w t cap (b :: ys) ∧ b ∈ w.layer t n qs) := by
  induction n generalizing q xs qs with
  | zero =>
    simp only [List.drop_zero, List.cons.injEq] at drop
    obtain ⟨rfl, rfl⟩ := drop
    exact .inr ⟨fit, seen⟩
  | succ n ih =>
    cases fit with
    | old le =>
      have len := congrArg List.length drop
      simp only [List.length_drop, List.length_cons] at len le ⊢
      left
      omega
    | push prev edge _ =>
      exact ih prev (by simpa using drop)
        (List.mem_eraseDups.mpr (List.mem_flatMap.mpr ⟨q, seen, edge⟩))

theorem Fits.reduce (ok : checks m w = true) {q : Nat} {xs : List Nat} {id b : Nat}
    {ys : List Nat} {d : Nat}
    (fit : Fits w t cap (q :: xs)) (cell : (q, t, id) ∈ entries m.rows)
    (drop : (q :: xs).drop (m.meta id).2 = b :: ys)
    (go : m.go b (m.meta id).1 = some d) : Fits w t cap (d :: b :: ys) := by
  rcases fit.pop drop (qs := [q]) (by simp) with room | ⟨prev, mem⟩
  · exact .old room
  have step := List.all_eq_true.mp (List.all_eq_true.mp ok (q, t, id) cell) b mem
  simp only [go, Bool.and_eq_true, List.contains_iff_mem, decide_eq_true_eq] at step
  exact .push prev step.1 step.2

/-- Stop anywhere, including before a failed shift or inside an EOF plan.
    Count shifts, including EOF if already shifted. The starting stack may
    be arbitrary, in particular [virtual start destination, 0]. -/
inductive Prefix (m : Model) (start : List Nat) : List Symbol → Nat → List Nat → Prop
  | init (input : List Symbol) : Prefix m start input 0 start
  | reduce {t : Symbol} {rest : List Symbol} {k q : Nat} {xs : List Nat} {id b : Nat}
      {ys : List Nat} {d : Nat} : Prefix m start (t :: rest) k (q :: xs) →
      (q, t, id) ∈ entries m.rows → (q :: xs).drop (m.meta id).2 = b :: ys →
      m.go b (m.meta id).1 = some d → Prefix m start (t :: rest) k (d :: b :: ys)
  | shift {t : Symbol} {rest : List Symbol} {k q : Nat} {xs : List Nat} {e : Shift}
      {next : List Nat} : Prefix m start (t :: rest) k (q :: xs) →
      e ∈ (m.rows[q]?.getD default).shifts → e.term = t → afterShift e (q :: xs) next →
      Prefix m start rest (k + 1) next

-- Both append tags retain the list frame.
theorem shift_bound {e : Shift} {s next : List Nat} (sh : afterShift e s next) :
    next.length ≤ s.length + 1 := by
  unfold afterShift at sh
  split at sh
  · rw [sh.1, List.length_drop]
    omega
  · simp [sh]

theorem prefix_bound (ok : checks m w = true) {start : List Nat} {rest : List Symbol}
    {k : Nat} {s : List Nat}
    (p : Prefix m start rest k s) :
    s.length ≤ start.length + k * (w.limit + 1) + (if rest.isEmpty then 0 else w.limit) := by
  have fit : match rest with
    | [] => s.length ≤ start.length + k * (w.limit + 1)
    | a :: _ => Fits w a (start.length + k * (w.limit + 1)) s := by
    induction p with
    | init input =>
      cases input
      all_goals simp
      exact .old (Nat.le_refl start.length)
    | reduce _ cell drop go ih =>
      exact Fits.reduce ok ih cell drop go
    | @shift _ rest k _ _ _ next _ _ _ sh ih =>
      have le : next.length ≤ start.length + (k + 1) * (w.limit + 1) := by
        have height_bound := Fits.bound ih
        have step := shift_bound sh
        rw [Nat.succ_mul]
        omega
      cases rest
      · exact le
      · exact .old le
  cases rest
  · simpa using fit
  · exact Fits.bound fit

/-- No empty reductions means that the empty graph suffices, including
    when unit reductions cannot make progress. -/
theorem no_empty (h : ∀ q a id, (q, a, id) ∈ entries m.rows → 0 < (m.meta id).2) :
    checks m {} = true := by
  have empty (a : Symbol) (n : Nat) : ({} : Witness).layer a n [] = [] := by
    induction n with
    | zero =>
      rfl
    | succ n ih =>
      simpa only [Witness.layer, List.flatMap_nil, List.eraseDups_nil] using ih
  apply List.all_eq_true.mpr
  rintro ⟨q, a, id⟩ mem
  obtain ⟨n, eq⟩ := Nat.exists_eq_succ_of_ne_zero (Nat.ne_of_gt (h q a id mem))
  have base : ({} : Witness).layer a (m.meta id).2 [q] = [] := by
    rw [eq, Witness.layer]
    have none : ({} : Witness).pred a q = [] := by
      simp [Witness.pred]
    simpa only [List.flatMap_cons, none, List.flatMap_nil, List.append_nil,
      List.eraseDups_nil] using empty a n
  simp only [base, List.all_nil]

-- The existing syntax model uses predecessor proofs for pops. Prefix
-- deliberately allows every actual drop, including paths that never shift.
private theorem dropped {n q : Nat} {xs : List Nat} {b : Nat} {ys : List Nat}
    (p : Pop m n q xs b ys) :
    (q :: xs).drop n = b :: ys := by
  induction p with
  | zero =>
    rfl
  | step _ _ ih =>
    exact ih

private theorem listed {q id : Nat} (h : id ∈ m.ids q t) : (q, t, id) ∈ entries m.rows := by
  have lt : q < m.rows.size := by
    apply Classical.byContradiction
    intro bad
    unfold Model.ids at h
    rw [Array.getElem?_eq_none (by omega)] at h
    exact List.not_mem_nil h
  obtain ⟨red, mem, enabled⟩ := List.mem_flatMap.mp h
  split at enabled
  · rename_i eq
    exact List.mem_flatMap.mpr ⟨q, List.mem_range.mpr lt, List.mem_flatMap.mpr
      ⟨red, mem, List.mem_map.mpr ⟨id, enabled, by simp [eq_of_beq eq]⟩⟩⟩
  · contradiction

theorem plan_prefix {start : List Nat} {rest : List Symbol} {k q : Nat}
    {xs atShift trace : List Nat}
    (p : Prefix m start (t :: rest) k (q :: xs)) (plan : Plan m true t atShift q xs trace) :
    Prefix m start (t :: rest) k atShift := by
  induction plan with
  | shift _ eq =>
    exact eq ▸ p
  | reduce cell pop go _ ih =>
    exact ih (.reduce p (listed cell) (dropped pop) go)

/-- Every complete walk in the existing extended-row syntax model is
    covered. The same bound also applies at every intermediate prefix. -/
theorem run_prefix {start : List Nat} {input : List (Symbol × List Nat)} {s final : List Nat}
    {k : Nat} (run : Run m true input s final)
    (p : Prefix m start (input.map Prod.fst) k s) :
    Prefix m start [] (k + input.length) final := by
  induction input generalizing s k with
  | nil =>
    exact (show s = final from run) ▸ p
  | cons x input ih =>
    obtain ⟨a, trace⟩ := x
    cases s with
    | nil =>
      contradiction
    | cons =>
      obtain ⟨_, _, _, _, plan, mem, term, sh, tail⟩ := run
      simpa [Nat.add_assoc, Nat.add_comm, Nat.add_left_comm] using
        ih tail (.shift (plan_prefix p plan) mem term sh)

/-- A repeatable empty reduction followed by a plain shift defeats
    any bound of one frame per token plus a fixed constant. -/
theorem two_frames {start via id : Nat} {e : Shift}
    (empty : (m.meta id).2 = 0)
    (again : ∀ q, q = start ∨ q = e.dst →
      id ∈ m.ids q e.term ∧ m.go q (m.meta id).1 = some via)
    (shift : e ∈ (m.rows[via]?.getD default).shifts) (plain : e.fold = #[0, 0, 0])
    (n : Nat) (rest : List Symbol) :
    ∃ q xs, Prefix m [start, 0] rest n (q :: xs) ∧
      (q = start ∨ q = e.dst) ∧ (q :: xs).length = 2 + 2 * n := by
  induction n generalizing rest with
  | zero =>
    exact ⟨start, [0], .init rest, .inl rfl, rfl⟩
  | succ n ih =>
    obtain ⟨q, xs, path, here, len⟩ := ih (e.term :: rest)
    obtain ⟨cell, go⟩ := again q here
    have step := Prefix.reduce path (listed cell) (by rw [empty, List.drop_zero]) go
    refine ⟨e.dst, via :: q :: xs, .shift step shift rfl ?_, .inr rfl, ?_⟩
    · unfold afterShift Shift.append
      rw [plain]
      rfl
    · simp only [List.length_cons] at len ⊢
      omega

/-! Candidate generation. Saturate independently for every lookahead.
    At most one edge per goto and terminal can be inserted. In a DAG the
    longest path has fewer edges than there are rows. The verifier rejects
    cycles and incomplete solutions independently of either iteration cap. -/
def synthesize (m : Model) : Witness := Id.run do
  let cells := entries m.rows
  let mut w : Witness := {}
  let mut edges := #[]
  let gotos := m.rows.foldl (fun n r => n + r.gotos.size) 0
  for _ in [:gotos + 1] do
    let old := edges.size
    for (q, a, id) in cells do
      let (lhs, n) := m.meta id
      for b in w.layer a n [q] do
        let some d := m.go b lhs | continue
        if (w.pred a d).contains b then continue
        let ps := w.parents.getD a (Array.replicate m.rows.size [])
        w := { w with parents := w.parents.insert a (ps.modify d (b :: ·)) }
        edges := edges.push (a, b, d)
    if edges.size == old then break
  for _ in [:m.rows.size] do
    let mut changed := false
    for (a, b, d) in edges do
      let height := w.rank a d + 1
      if w.rank a b < height then
        w := { w with limit := max w.limit height, ranks := w.ranks.insert (a, b) height }
        changed := true
    unless changed do break
  return w

/-- Decode the *expanded* shifts. The payload push bit does not control
    state depth. Each step inside a packed chain is a distinct position. -/
def model (s : Source) : Except String Model := do
  let (_, table) ← Tables.expand s.states true
  let mut rows := #[]
  for row in table do
    let mut shifts := #[]
    let mut gotos := #[]
    for (edge, d) in row.edges do
      match edge with
      | .shift a push fold => shifts := shifts.push (⟨a, d, push, fold⟩ : Shift)
      | .goto nt push fold => gotos := gotos.push (⟨nt, d, push, fold⟩ : Goto)
    rows := rows.push (⟨shifts, gotos, row.decisions.1, row.decisions.2, none⟩ : State)
  return ordinary s.rules rows

def certify (p : Payload) : Except String Nat := do
  Encoding.verify p
  let m ← model p.source
  let w := synthesize m
  unless checks m w do throw "no verified depth bound"
  return w.limit

/-- A successful result bounds all finite prefixes of the expanded table.
    The table itself, not the provenance of the JSON, is the theorem input. -/
theorem certify_sound {p : Payload} {limit : Nat} (ok : certify p = .ok limit) :
    ∃ m, model p.source = .ok m ∧
      ∀ start rest k s, Prefix m start rest k s →
        s.length ≤ start.length + k * (limit + 1) + (if rest.isEmpty then 0 else limit) := by
  unfold certify at ok
  cases enc : Encoding.verify p with
  | error e =>
    simp [enc, bind, Except.bind] at ok
  | ok u =>
    cases found : model p.source with
    | error e =>
      simp [enc, found, bind, Except.bind] at ok
    | ok m =>
      cases good : checks m (synthesize m)
      all_goals simp [enc, found, good, bind, Except.bind, pure, Except.pure, throw] at ok
      subst limit
      exact ⟨m, rfl, fun _ _ _ _ path => prefix_bound good path⟩

/-- Start after the virtual shift. Of n ordinary tokens and one EOF,
    k have shifted and the rest include any pending lookahead. -/
theorem input_bound {p : Payload} {limit : Nat} (ok : certify p = .ok limit) :
    ∃ m, model p.source = .ok m ∧
      ∀ q n rest k s, Prefix m [q, 0] rest k s → k + rest.length ≤ n + 1 →
        s.length ≤ 2 + (n + 1) * (limit + 1) := by
  obtain ⟨m, found, bound⟩ := certify_sound ok
  refine ⟨m, found, ?_⟩
  intro q n rest k s path len
  have stack_bound := bound [q, 0] rest k s path
  cases rest with
  | nil =>
    simpa using Nat.le_trans (by simpa using stack_bound : s.length ≤ 2 + k * (limit + 1))
      (Nat.add_le_add_left (Nat.mul_le_mul_right (limit + 1) (by simpa using len : k ≤ n + 1)) 2)
  | cons =>
    simp only [List.length_cons, List.length_nil, List.isEmpty_cons, Bool.false_eq_true,
      ↓reduceIte] at stack_bound len
    have le := Nat.mul_le_mul_right (limit + 1) (show k + 1 ≤ n + 1 by omega)
    rw [Nat.succ_mul] at le
    omega

-- Synthetic tables exercise the verifier even though RustyLR rejects a
-- reachable nullable cycle before emission.
private def emptyRow (a d : Nat) : State :=
  ⟨#[], #[⟨0, d, false, #[0, 0, 0]⟩], #[⟨(0, a), #[0], false⟩], #[], none⟩

private def loop : Model := ordinary #[(0, 0)] #[emptyRow 0 0]

theorem unbounded (n : Nat) :
    Prefix loop [0] [(0, 0)] 0 (0 :: List.replicate n 0) := by
  induction n with
  | zero =>
    exact .init [(0, 0)]
  | succ n ih =>
    rw [List.replicate_succ]
    exact .reduce (id := 0) ih (by decide) rfl rfl

theorem rejects_loop (candidate : Witness) : checks loop candidate = false := by
  cases h : checks loop candidate with
  | false =>
    rfl
  | true =>
    have bad := prefix_bound h (unbounded (candidate.limit + 1))
    simp at bad
    omega

-- A cycle in the union of two lookaheads need not be pumpable.
private def alternating : Model :=
  ordinary #[(0, 0)] #[emptyRow 0 1, emptyRow 1 0]

-- The first empty reduction pushes 1. A unit reduction replaces it by 2,
-- then another empty reduction pushes 3. Checking only empty rules misses
-- the path 0 -> 2 -> 3. Neither a missing replacement nor a smaller cap works.
private def replacement : Model :=
  let root := { emptyRow 0 1 with gotos := #[⟨0, 1, false, #[]⟩, ⟨1, 2, false, #[]⟩] }
  let unit := { (default : State) with reductions := #[⟨(0, 0), #[1], false⟩] }
  ordinary #[(0, 0), (1, 1)] #[root, unit, emptyRow 0 3, default]

open Lean in
run_cmd do
  let w := synthesize alternating
  unless checks alternating w && w.limit == 1 && !checks loop (synthesize loop) do
    throwError "incorrect lookahead handling"
  let s := synthesize replacement
  let missing := s.parents.insert (0, 0) #[[], [0], [], [2]]
  unless s.limit == 2 && checks replacement s &&
      !checks replacement {s with limit := 1} &&
      !checks replacement {s with parents := missing} &&
      !checks replacement {s with ranks := {}} do
    throwError "incorrect closure or rank validation"
  for name in #[``certify_sound, ``input_bound, ``no_empty, ``run_prefix, ``two_frames, ``rejects_loop] do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

open Lean in
def readPayload (text : String) : Except String Payload := do
  let records : Array (String × Json) ← fromJson? (← Json.parse text)
  -- Only the final encoding is used here. Its schema is shared by the
  -- original study and the version with input classifier evidence.
  unless records[0]? == some ("version", toJson 3) || records[0]? == some ("version", toJson 4) do
    throw "expected a v3 or v4 certificate"
  let some ("encoding", data) := records.back? | throw "missing encoding"
  let p : Payload ← fromJson? data
  unless toJson p == data do throw "unexpected encoding fields"
  return p

end RustyLR.Depth

open RustyLR.Depth

def main (paths : List String) : IO Unit := do
  if paths.isEmpty then throw (IO.userError "usage: Depth.lean CERTIFICATE ...")
  for path in paths do
    let p ← IO.ofExcept (readPayload (← IO.FS.readFile path))
    let limit ← IO.ofExcept (certify p)
    let m ← IO.ofExcept (model p.source)
    IO.println s!"{path} {p.packing} {p.source.states.size} {m.rows.size} {limit}"
