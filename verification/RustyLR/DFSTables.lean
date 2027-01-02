import RustyLR.Chunks
import RustyLR.Ranking
import RustyLR.Encoding

/-! Connect the ordered search to the generated table evidence. The existing
    layout verifier establishes physical slot order, membership, holes, goto
    targets and chain metadata. Read the occupied terminal slots in that
    order and independently recover their control effects. -/
namespace RustyLR.DFS
open Encoding

abbrev Program := Array (Array (Nat × Cell))

def shiftCell (dst fold : Nat) : Cell :=
  let kind := fold / 16777216
  let pop := if kind == 2 || kind == 3 then some (fold / 65536 % 256) else none
  ⟨{shift := true}, some ⟨(dst, 0), pop⟩⟩

def referenceCell : Action → Cell
  | .shift e => ⟨{shift := true}, some ⟨(e.dst, 0), e.append⟩⟩
  | .reduce rs => ⟨{rules := rs.toList}, none⟩
  -- Encoding.logical rejects a fold on any competing shift.
  | .conflict e rs first => ⟨⟨rs.toList, true, first⟩, some ⟨(e.dst, 0), none⟩⟩
  | .goto _ => {}

def reference (m : Logical) : Program :=
  m.terms.map fun row => row.map fun (k, a) => (k, referenceCell a)

/-- The final boolean distinguishes the two orders even with exactly
    one reduction. Keep the entire list on reduce/reduce conflicts. -/
def flatPlan (folds : Array Words) (words : Words) : Option Cell := do
  match words.toList with
  | [_, 1, d, _] => return shiftCell d 0
  | [_, 2, i] =>
    let [d, _, fold] := (← folds[i]?).toList | none
    return shiftCell d fold
  | _ :: 3 :: r :: rs => return ⟨{rules := r :: rs}, none⟩
  | _ :: tag :: d :: _ :: r :: rs =>
    guard (tag == 4 || tag == 5)
    return ⟨⟨r :: rs, true, tag == 4⟩, some ⟨(d, 0), none⟩⟩
  | _ => none

/-- Shared direct cells are available only on deterministic tables. -/
def directPlan (folds : Words) (word : Nat) : Option Cell := do
  if word == 0 then none
  else if word >= 2147483648 then return ⟨{rules := [word % 4096]}, none⟩
  else
    let tag := word / 65536
    guard (tag > 0)
    let fold ← if tag == 1 then some 0 else folds[tag - 1]?
    return shiftCell (word % 32768) fold

/-- Every reduction ID survives in order, including repetitions. This
    holds for lists of any length supported by the selected flat row. -/
theorem flat_reductions {folds : Array Words} {cap slot : Nat} {rs words : Words}
    (nonempty : rs.isEmpty = false)
    (ok : flatCell folds cap slot (.reduce rs) words = true) :
    flatPlan folds words = some (referenceCell (.reduce rs)) := by
  simp only [flatCell, Bool.and_eq_true, beq_iff_eq] at ok
  rw [ok.2]
  rcases rs with ⟨_ | ⟨r, more⟩⟩
  · contradiction
  · unfold flatPlan
    rw [Array.toList_append]
    rfl

theorem flat_conflict {folds : Array Words} {cap slot : Nat} {rs words : Words}
    {edge : Edge} {first : Bool} (nonempty : rs.isEmpty = false)
    (ok : flatCell folds cap slot (.conflict edge rs first) words = true) :
    flatPlan folds words = some (referenceCell (.conflict edge rs first)) := by
  simp only [flatCell, Bool.and_eq_true, beq_iff_eq] at ok
  rw [ok.2]
  rcases rs with ⟨_ | ⟨r, more⟩⟩
  · contradiction
  · unfold flatPlan
    rw [Array.toList_append]
    cases first
    all_goals rfl

theorem flat_shift {folds : Array Words} {cap slot : Nat} {words : Words} {e : Edge}
    (ok : flatCell folds cap slot (.shift e) words = true) :
    flatPlan folds words = some (shiftCell e.dst e.fold) := by
  simp only [flatCell] at ok
  split at ok
  · rename_i plain
    rw [beq_iff_eq.mp ok, beq_iff_eq.mp plain]
    rfl
  · split at ok
    · simp only [Bool.and_eq_true, beq_iff_eq] at ok
      rw [ok.1.1]
      simp [flatPlan, ok.2]
    · contradiction

theorem direct_shift {folds : Words} {tag dst fold : Nat} (push : Bool)
    (pos : 0 < tag) (ht : tag < 32768) (hd : dst < 32768)
    (fetch : (if tag == 1 then some 0 else folds[tag - 1]?) = some fold) :
    directPlan folds (shiftWord tag dst push) = some (shiftCell dst fold) := by
  obtain ⟨limit, code, target, _⟩ := shift_fields push ht hd
  have notZero : shiftWord tag dst push ≠ 0 := by
    omega
  have shift : ¬shiftWord tag dst push ≥ 2147483648 := by
    omega
  simp [directPlan, notZero, shift, code, target, guard, pos]
  by_cases one : tag = 1
  all_goals simp [one] at fetch ⊢
  all_goals simp [fetch]

theorem direct_reduction (folds : Words) {lhs len rule : Nat}
    (hn : lhs < 1024) (hl : len < 512) (hr : rule < 4096) :
    directPlan folds (reduceWord lhs len rule) = some (referenceCell (.reduce #[rule])) := by
  obtain ⟨tag, _, _, id⟩ := reduction_fields hn hl hr
  have ge : reduceWord lhs len rule ≥ 2147483648 := by
    omega
  have ne : reduceWord lhs len rule ≠ 0 := by
    omega
  simp [directPlan, referenceCell, ge, ne, id]

def decodeProgram (p : Payload) (m : Logical) : Check Program := do
  let mut rows := #[]
  let mut atCell := 0
  for row in m.terms do
    let mut cells := #[]
    for (k, _) in row do
      let action := match p.flat, p.direct with
        | some f, _ => f.terms.cells[atCell]?.bind (flatPlan f.folds)
        | none, some d => d.actions[atCell]?.bind fun (_, word) => directPlan d.folds word
        | none, none => none
      let some cell := action | throw s!"invalid DFS action at state {rows.size}/{k}"
      cells := cells.push (k, cell)
      atCell := atCell + 1
    rows := rows.push cells
  return rows

/-- A running chain consumes one ordinary class at a time. Its intermediate
    states have no reductions, gotos or additional alternatives. -/
def table (s : Source) (rows : Program) : Table where
  entries := (s.states.mapIdx fun i state =>
    match state.chain with
    | some chain => chain.steps.mapIdx fun offset step =>
      let dst := if offset + 1 < chain.steps.size then (i, offset + 1) else (chain.dst, 0)
      ⟨(i, offset), step.1.2, ⟨{shift := true}, some ⟨dst, none⟩⟩⟩
    | none => (rows[i]?.getD #[]).map fun (a, cell) => ⟨(i, 0), a, cell⟩).flatten
  rule id := s.rules[id]?
  goto i lhs := do
    let row ← s.states[i]?
    let g ← row.gotos.find? (·.nt == lhs)
    return g.dst

def machine (s : Source) (rows : Program) := (table s rows).machine

/-- The input is classed once. The caller cannot insert an error token,
    a virtual start or a premature EOF into the ordinary token sequence. -/
def initial (s : Source) (branch : Nat) (tokens : List Nat) : Option Config :=
  if branch < s.starts && tokens.all (· < s.terminals) then
    some ⟨[(0, 0)], (s.terminals + 2 + branch) :: (tokens ++ [s.terminals + 1]), []⟩
  else none

def finalRow (r : State) : Bool :=
  r.shifts.isEmpty && r.reductions.isEmpty && r.gotos.isEmpty && r.chain.isNone

def eofTargets (rows : Array State) : Bool :=
  rows.all fun r => r.shifts.all fun e =>
    if e.term = (2, 0) then
      e.fold == #[0, 0, 0] && (rows[e.dst]?).map finalRow == some true
    else true

def validRoot (s : Source) : Bool :=
  match s.states[0]? with
  | none => false
  | some root =>
    root.chain.isNone && root.reductions.isEmpty && root.gotos.isEmpty &&
      root.shifts.size == s.starts && root.shifts.all (fun e => e.term.1 == 3 && e.fold == #[0, 0, 0]) &&
      (root.shifts.map (·.term.2)).qsort (· < ·) == Array.range s.starts

/-- Bind the scheduler to the same logical cells used for layout
    verification. Equality includes append widths and shift targets. -/
def check (p : Payload) (m : Logical) : Check Program :=
  if !validRoot p.source then .error "invalid virtual start row"
  else if !eofTargets p.source.states then .error "invalid EOF shift or nonfinal destination"
  else match decodeProgram p m with
    | .error e => .error e
    | .ok rows => if rows == reference m then .ok rows
      else .error "DFS choices differ from logical actions"

private def failure (t : Table) (r : Ranking) : String := Id.run do
  for e in t.entries do
    unless r.active e.src do continue
    for move in order e.cell.plan do
      if !r.permits t e.src e.term e.cell move then
        return s!"cannot certify stack safety or progress at state {e.src.1}/{e.src.2}, terminal {e.term}, {repr move}"
  return "cannot certify DFS progress"

def rankingFor (s : Source) (t : Table) :=
  Ranking.synthesize t (s.states.foldl (fun n row => n + row.gotos.size) 0)

/-- Inspect the checked witness while it is available. A report cannot
    change which tables pass the independent check. -/
def checkProgressWith {α : Type} (s : Source) (rows : Program)
    (report : Table → Ranking → α) : Check α :=
  let t := table s rows
  let r := rankingFor s t
  if r.checks t then .ok (report t r) else .error (failure t r)

def checkProgress (s : Source) (rows : Program) : Check Unit :=
  checkProgressWith s rows (fun _ _ => ())

def verifyRowsWith {α : Type} (p : Payload) (m : Logical)
    (report : Table → Ranking → α) : Check α := do
  verifyLayout p m
  let decoded ← check p m
  checkProgressWith p.source decoded report

def verifyWith {α : Type} (p : Payload) (report : Table → Ranking → α) : Check α := do
  verifyRowsWith p (← logical p) report

def verify (p : Payload) : Check Unit := verifyWith p (fun _ _ => ())

theorem verifyWith_erase {α : Type} (p : Payload) (report : Table → Ranking → α) :
    (verifyWith p report).map (fun _ => ()) = verify p := by
  unfold verify verifyWith verifyRowsWith
  cases hm : logical p with
  | error =>
    rfl
  | ok m =>
    simp only [bind, Except.bind]
    cases verifyLayout p m with
    | error =>
      rfl
    | ok =>
      simp only
      cases check p m with
      | error =>
        rfl
      | ok =>
        simp only [checkProgressWith]
        split
        all_goals rfl

theorem check_sound {p : Payload} {m : Logical} {rows : Program} (ok : check p m = .ok rows) :
    rows = reference m ∧
    validRoot p.source = true ∧ eofTargets p.source.states = true ∧
    decodeProgram p m = .ok (reference m) := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  · contradiction
  split at ok
  · contradiction
  split at ok
  · simp_all
  · contradiction

theorem verifyWith_sound {p : Payload} {α : Type} {report : Table → Ranking → α} {x : α}
    (ok : verifyWith p report = .ok x) :
    ∃ m, logical p = .ok m ∧ verifyLayout p m = .ok () ∧ check p m = .ok (reference m) ∧
      checkProgress p.source (reference m) = .ok () ∧
      ∃ r : Ranking, r.checks (table p.source (reference m)) = true ∧
        x = report (table p.source (reference m)) r := by
  unfold verifyWith verifyRowsWith at ok
  cases hm : logical p with
  | error e =>
    simp [hm, bind, Except.bind] at ok
  | ok m =>
    cases hl : verifyLayout p m with
    | error e =>
      simp [hm, hl, bind, Except.bind] at ok
    | ok u =>
      cases hc : check p m with
      | error e =>
        simp [hm, hl, hc, bind, Except.bind] at ok
      | ok rows =>
        obtain rfl := (check_sound hc).1.symm
        refine ⟨m, rfl, hl, hc, ?_⟩
        simp only [hm, hl, hc, bind, Except.bind, checkProgressWith] at ok
        split at ok
        · rename_i checked
          exact ⟨by simp [checkProgress, checkProgressWith, checked], _, checked, (Except.ok.inj ok).symm⟩
        · contradiction

theorem verify_sound {p : Payload} (ok : verify p = .ok ()) :
    ∃ m, logical p = .ok m ∧ verifyLayout p m = .ok () ∧ check p m = .ok (reference m) ∧
      checkProgress p.source (reference m) = .ok () := by
  obtain ⟨m, hm, hl, hc, h, _⟩ := verifyWith_sound ok
  exact ⟨m, hm, hl, hc, h⟩

/-- An EOF shift may finish a search immediately. Require a plain
    transition into a sink, even if that row is never reached in tests. -/
theorem eof_target {p : Payload} (ok : verify p = .ok ())
    (i : Nat) (hi : i < p.source.states.size)
    (j : Nat) (hj : j < p.source.states[i].shifts.size)
    (eof : p.source.states[i].shifts[j].term = (2, 0)) :
    let e := p.source.states[i].shifts[j]
    e.fold = #[0, 0, 0] ∧ ∃ r, p.source.states[e.dst]? = some r ∧ finalRow r = true := by
  obtain ⟨_, _, _, h, _⟩ := verify_sound ok
  have targets := (check_sound h).2.2.1
  have valid := Array.all_eq_true.mp (Array.all_eq_true.mp targets i hi) j hj
  simp only [eof, ite_true, Bool.and_eq_true, beq_iff_eq] at valid
  exact ⟨valid.1, Option.map_eq_some_iff.mp valid.2⟩

/-- The caller supplies only the start and input. The depth bound follows
    from the generated table, including all skipped alternatives. -/
theorem progress {s : Source} {rows : Program} (ok : checkProgress s rows = .ok ())
    {branch : Nat} {tokens : List Nat} {c : Config} (start : initial s branch tokens = some c) :
    ∀ input, ∃ n, covered (machine s rows) n {c with input} = true := by
  intro input
  unfold checkProgress checkProgressWith at ok
  simp only at ok
  split at ok
  · rename_i h
    apply Ranking.complete h
    unfold initial at start
    split at start
    · obtain rfl := Option.some.inj start
      exact .root
    · contradiction
  · contradiction

/-- The iterator over decoded terminal choices agrees with the logical LR
    traversal for every finite input, partition, result limit and preview window.
    Both machines share the checked rule metadata, goto rows and chain steps. -/
def Ordered (p : Payload) : Prop :=
    ∃ m rows, logical p = .ok m ∧ verifyLayout p m = .ok () ∧ decodeProgram p m = .ok rows ∧
    ∀ branch tokens c, initial p.source branch tokens = some c →
    ∃ n, covered (machine p.source (reference m)) n c = true ∧
    (∀ d ≥ n, paths (machine p.source (reference m)) d c = paths (machine p.source (reference m)) n c) ∧
    ∀ w, let results := paths (machine p.source (reference m)) n c
         let parser := machine p.source rows
         Agrees results (observe parser w c) ∧
         (∀ chunks : List (List Nat), chunks.flatten = c.input →
           Agrees results (Chunks.observe parser w c chunks)) ∧
         Chunks.Online parser w c

theorem verified_prefix {p : Payload} (ok : verify p = .ok ()) : Ordered p := by
  -- The decoded program is the reference program, so the same depth
  -- bound applies to both ways of feeding the parser.
  obtain ⟨m, hm, layout, h, safe⟩ := verify_sound ok
  refine ⟨m, reference m, hm, layout, (check_sound h).2.2.2, ?_⟩
  intro _ _ c start
  obtain ⟨n, finite⟩ := progress safe start c.input
  refine ⟨n, finite, fun _ => paths_stable finite, ?_⟩

  -- Every preview window preserves the result order, even when the
  -- caller stops early or provides the input one chunk at a time.
  intro w
  let parser := machine p.source (reference m)
  refine ⟨⟨?_, ?_⟩, ?_, ?_⟩
  · intro fuel k result
    exact early_prefix parser w c n finite
  · exact ordered_prefix parser w c n finite
  · exact Chunks.ordered parser w c n finite
  · exact Chunks.online parser w c (progress safe start)

end RustyLR.DFS
