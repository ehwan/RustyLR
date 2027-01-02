import RustyLR.ParseTree

/-! Expand one successful compact execution into ordinary decoded moves.
    Each positive field hands the same lookahead back to the caller. -/
namespace RustyLR.CountedPaths
open Lean Path DFS Encoding

structure Visit where
  field : Nat
  /-- Half-open token interval, excluding the virtual start. -/
  left : Nat
  right : Nat
  look : Nat
  /-- Physical row after each matching token, including the entry shift. -/
  rows : List Nat
  /-- Original input occurrence numbers, or null when discarded. -/
  kept : Option (List Nat)
  deriving FromJson, ToJson, DecidableEq, Repr

structure Segment where
  row : Nat
  key : Nat
  word : Nat
  visit : Option Visit
  moves : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

def Segment.trace (a : Segment) := a.moves.map ParseTree.decodeMove

def region (s : Session) (p : Counted.Plan) (f : Counted.Field) :=
  Counted.region s.emission.grammar s.emission.payload.source p f

def Handoff (s : Session) (p : Counted.Plan) (c : Config) : Option Visit → Prop
  | none => True
  | some v => ∃ f, p.fields.toList[v.field]? = some f ∧
    let r := region s p f
    let n := v.right - v.left
    let input := c.input.tail.take n
    let stop := some (Counted.Trace.stop n v.look (some (Counted.result f n)))
    Counted.original r input 1 (Counted.start r) = stop ∧
      ∀ cap, Counted.drive r cap input (Counted.project f 1) (Counted.stored f cap 1) = stop

theorem plan_sound {records : Generator.Records} {i : Input} {s : Session} {p : Counted.Plan}
    (loaded : load records i = .ok s)
    (plan : s.emission.counted = some p) :
    Counted.Valid s.emission.grammar s.emission.payload (some p) := by
  have valid := load_sound loaded
  obtain ⟨a, parsed, _, _, _, _, _, _, _, _, _, _, _, _, _, _, counted, _⟩ :=
    Generator.validate_sound valid.checked
  rw [valid.parsed] at parsed
  cases parsed
  rw [← plan]
  exact counted

def top (p : Counted.Plan) (c : Config) : Except String Nat := do
  let (q, 0) :: _ := c.stack | throw "expected exterior state"
  Counted.live p q

def cell (e : Payload) (p : Counted.Plan) (row k : Nat) : Except String Nat := do
  let some w := p.actions[row * e.width + k]? | throw "missing compact cell"
  if w == 0 then throw "no compact action"
  return w

def ordinary (s : Session) (p : Counted.Plan) (c d : Config) (m : Move) (w : Nat) :
    Except String Unit := do
  let dst ← top p d
  match m with
  | .shift =>
    unless w == shiftWord 1 dst false || w == shiftWord 1 dst true do
      throw "wrong exterior shift"
  | .reduce rule =>
    let some (nt, len) := s.table.machine.rule rule | throw "unknown reduction"
    unless w == reduceWord nt len rule do throw "wrong exterior reduction"
    let (q, 0) :: _ := c.stack.drop len | throw "missing exterior base"
    let base ← Counted.live p q
    let some g := p.gotos[base * s.emission.payload.ntWidth + nt]? | throw "missing compact goto"
    unless g == target dst false || g == target dst true do throw "wrong exterior goto"

def visit (f : Counted.Field) (i pos n look exit : Nat) : Visit :=
  let rows := (List.range n).map fun j => Counted.phase f exit (j + 1)
  let left := pos - 1
  let kept := if f.keep then some ((List.range n).map (left + ·)) else none
  ⟨i, left, left + n, look, rows, kept⟩

/-- Only the boundary depends on the caller. The phase transitions and the
    private LR computation were checked once for all visits at generation. -/
def field (s : Session) (p : Counted.Plan) (i pos : Nat) (f : Counted.Field)
    (c d : Config) : Except String Visit := do
  let e := s.emission.payload
  let r := region s p f
  let some (.stop n look (some _)) := Counted.counter r c.input.tail 1
    | throw "incomplete or rejected field"
  unless 0 < pos && f.min ≤ n && n ≤ f.max && c.input.take n == List.replicate n f.key &&
      c.input.drop n == d.input && d.input.head? == some look &&
      d.stack == (f.exit, 0) :: c.stack && look < e.width &&
      (c.input.tail.take n).all (· < e.source.terminals + 2 + e.source.starts) do
    throw "different handoff position or stack"
  let exit ← Counted.live p f.exit
  let _ ← cell e p exit look
  return visit f i pos n look exit

/-- Every reported row, input position, retained occurrence and pending
    action is determined by a checked field and its actual LR endpoints. -/
def VisitAt (s : Session) (p : Counted.Plan) (i pos : Nat) (f : Counted.Field)
    (c d : Config) (v : Visit) : Prop :=
  let e := s.emission.payload
  ∃ n look src dst w, Counted.Rows p e.width f src dst ∧
    v = visit f i pos n look dst ∧ 0 < pos ∧ f.min ≤ n ∧ n ≤ f.max ∧
    c.input.take n = List.replicate n f.key ∧ c.input.drop n = d.input ∧
    d.input.head? = some look ∧ d.stack = (f.exit, 0) :: c.stack ∧
    (p.actions[src * e.width + f.key]? = some (shiftWord 1 f.early f.keep) ∧
      Counted.dispatch f src dst src 0 f.key 0 = some (Counted.position f dst 1)) ∧
    (∀ j, 0 < j → j < n →
      p.actions[Counted.phase f dst j * e.width + f.key]? = some (shiftWord 1 f.openRow f.keep) ∧
      Counted.dispatch f src dst (Counted.phase f dst j) j f.key 0 =
        some (Counted.position f dst (j + 1))) ∧
    p.actions[Counted.phase f dst n * e.width + look]? = some w ∧
    p.actions[dst * e.width + look]? = some w ∧ w ≠ 0

theorem cell_sound {e : Payload} {p : Counted.Plan} {row k w : Nat} (ok : cell e p row k = .ok w) :
    p.actions[row * e.width + k]? = some w ∧ w ≠ 0 := by
  simp only [cell, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  all_goals try contradiction
  split at ok
  · contradiction
  cases ok
  exact ⟨by assumption, by simpa using ‹(_ == (0 : Nat)) ≠ true›⟩

theorem handoff_sound {s : Session} {p : Counted.Plan} {i pos : Nat} {f : Counted.Field}
    {c d : Config} {v : Visit}
    (valid : Counted.Valid s.emission.grammar s.emission.payload (some p))
    (found : p.fields.toList[i]? = some f)
    (ok : field s p i pos f c d = .ok v) :
    VisitAt s p i pos f c d v ∧ Handoff s p c (some v) := by
  have mem := List.mem_of_getElem? found
  obtain ⟨src, dst, rows⟩ := valid.2.2.2.1 f mem
  simp only [field, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  all_goals try contradiction
  rename_i n look val counted
  split at ok
  case isFalse =>
    contradiction
  rename_i bounds
  simp only [Counted.live, rows.exit, pure, Except.pure] at ok
  split at ok
  · contradiction
  rename_i w present
  cases ok
  simp only [Bool.and_eq_true, decide_eq_true_eq, beq_iff_eq, List.all_eq_true] at bounds
  obtain ⟨⟨⟨⟨⟨⟨⟨⟨positive, lo⟩, hi⟩, take⟩, drop⟩, head⟩, stack⟩, lt⟩, letters⟩ := bounds
  obtain ⟨le, rfl, stop, short⟩ := Counted.stopped counted
  rw [show n - 1 + 1 = n by omega] at short
  obtain ⟨word, ne⟩ := cell_sound present
  refine ⟨⟨n, look, src, dst, w, rows, rfl, positive, lo, hi, take, drop, head, stack,
    rows.enter (extra := 0) (by omega), fun j _ h => rows.resume (n := j) (extra := 0) (by omega),
    (rows.handoff lo hi lt stop).trans word, word, ne⟩, ?_⟩
  -- The counter starts at one. The checked walk has exactly enough
  -- remaining steps to reach the field maximum.
  have walk := valid.2.2.1 f mem
  simp only [Counted.replay, Bool.and_eq_true, decide_eq_true_eq] at walk
  have legal : ∀ k ∈ c.input.tail.take n, k ∈ Counted.alphabet s.emission.payload.source :=
    fun k h => List.mem_range.mpr (letters k h)
  have remaining : 1 + (f.max - 1) = f.max := by
    have positive_max : 0 < f.max := walk.1
    omega
  have original := Counted.walk_sound walk.2 remaining (c.input.tail.take n) legal
  have same := original.trans short

  refine ⟨f, found, ?_⟩
  simp only [visit, Nat.add_sub_cancel_left]
  exact ⟨same, fun cap => (valid.2.2.2.2 f mem (List.take n c.input.tail) legal cap).symm.trans same⟩

/-- Stop with the first reduction back to the field nonterminal. -/
def through (t : Machine) (nt : Nat) : Trace → Trace
  | [] => []
  | .shift :: rest => .shift :: through t nt rest
  | .reduce id :: rest =>
    if (t.rule id).map Prod.fst == some nt then [.reduce id]
    else .reduce id :: through t nt rest

theorem through_prefix (t : Machine) (nt : Nat) (tr : Trace) :
    through t nt tr ++ tr.drop (through t nt tr).length = tr := by
  induction tr with
  | nil =>
    rfl
  | cons m ms ih =>
    cases m with
    | shift =>
      simp [through, ih]
    | reduce id =>
      rw [through]
      split
      all_goals simp [ih]

theorem roundtrip (tr : Trace) :
    (tr.map ParseTree.encode).map ParseTree.decodeMove = tr := by
  induction tr with
  | nil =>
    rfl
  | cons m ms ih =>
    cases m
    all_goals simp [ParseTree.encode, ParseTree.decodeMove, ih]

def applyPart (t : Machine) (floor : Nat) (c : Config) (ms : Trace) :
    Except String Config := do
  let mut current := c
  for m in ms do
    unless order (moves t current) == [m] do throw "expected a forced move"
    if let .reduce id := m then
      let some (_, n) := t.rule id | throw "invalid rule"
      unless floor + n ≤ current.stack.length do throw "crossed the field boundary"
    let some d := transition t current m | throw "invalid counted transition"
    current := d
  return current

structure Part where
  segment : Segment
  state : Config
  pos : Nat
  rest : Trace

/-- A field consumes only its matching tokens. Exterior reductions
    and shifts are checked individually against compact action words. -/
def next (s : Session) (p : Counted.Plan) (c : Config) (pos : Nat) (tr : Trace) :
    Except String Part := do
  let m :: ms := tr | throw "expected a move"
  let k :: _ := c.input | throw "expected a lookahead"
  let (q, 0) :: _ := c.stack | throw "expected an exterior stack"
  let row ← top p c
  let w ← cell s.emission.payload p row k
  let t := s.table.machine
  if let some (f, i) := p.fields.toList.zipIdx.find? (fun (f, _) => f.entry == q && f.key == k) then
    unless m == .shift do throw "expected a field shift"
    let part := through t f.nt tr
    let some (.reduce id) := part.getLast? | throw "incomplete private region"
    unless (t.rule id).map Prod.fst == some f.nt do throw "missing field reduction"
    let d ← applyPart t c.stack.length c part
    let v ← field s p i pos f c d
    return ⟨⟨row, k, w, some v, part.map ParseTree.encode⟩, d, v.right + 1, tr.drop part.length⟩
  let d ← applyPart t 0 c [m]
  ordinary s p c d m w
  let offset := if m == .shift then 1 else 0
  return ⟨⟨row, k, w, none, [ParseTree.encode m]⟩, d, pos + offset, ms⟩

structure PartFacts (s : Session) (p : Counted.Plan) (c : Config) (pos : Nat)
    (tr : Trace) (x : Part) : Prop where
  row : top p c = .ok x.segment.row
  look : c.input.head? = some x.segment.key
  action : p.actions[x.segment.row * s.emission.payload.width + x.segment.key]? =
    some x.segment.word ∧ x.segment.word ≠ 0
  split : x.segment.trace ++ x.rest = tr
  stop : Handoff s p c x.segment.visit
  detail : match x.segment.visit with
    | none => ∃ m, x.segment.moves = [ParseTree.encode m] ∧
        ordinary s p c x.state m x.segment.word = .ok () ∧
        x.pos = pos + (if m == .shift then 1 else 0)
    | some v => ∃ f, p.fields.toList[v.field]? = some f ∧
        (c.stack.head?).map Prod.fst = some f.entry ∧ x.segment.key = f.key ∧
        x.segment.moves = (through s.table.machine f.nt tr).map ParseTree.encode ∧
        x.pos = v.right + 1 ∧ VisitAt s p v.field pos f c x.state v

theorem next_sound {s : Session} {p : Counted.Plan} {c : Config} {pos : Nat} {tr : Trace} {x : Part}
    (valid : Counted.Valid s.emission.grammar s.emission.payload (some p))
    (ok : next s p c pos tr = .ok x) : PartFacts s p c pos tr x := by
  simp only [next, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  all_goals try contradiction
  rename_i m ms
  split at ok
  all_goals try contradiction
  rename_i k ks inputEq
  split at ok
  all_goals try contradiction
  rename_i q qs stackEq
  split at ok
  · contradiction
  rename_i row rowEq
  split at ok
  · contradiction
  rename_i w wordEq
  have look : c.input.head? = some k := by
    simp [inputEq]
  split at ok
  · rename_i f i chosen
    have found : p.fields.toList[i]? = some f :=
      List.mem_zipIdx_iff_getElem?.mp (List.mem_of_find?_eq_some chosen)
    have pair := List.find?_some chosen
    simp only [Bool.and_eq_true, beq_iff_eq] at pair
    split at ok
    case isFalse =>
      contradiction
    split at ok
    all_goals try contradiction
    split at ok
    case isFalse =>
      contradiction
    split at ok
    · contradiction
    split at ok
    · contradiction
    rename_i v boundary
    cases ok
    obtain ⟨atVisit, hand⟩ := handoff_sound valid found boundary
    refine ⟨rowEq, look, cell_sound wordEq, ?_, hand, ?_⟩
    · simp only [Segment.trace, roundtrip, through_prefix]
    · have index : v.field = i := by
        obtain ⟨_, _, _, _, _, _, shape, _⟩ := atVisit
        simp [shape, visit]
      exact ⟨f, index.symm ▸ found, by simp [stackEq, pair.1], pair.2.symm, rfl, rfl,
        by rwa [index]⟩
  · split at ok
    · contradiction
    split at ok
    · contradiction
    rename_i result exterior
    cases result
    cases ok
    refine ⟨rowEq, look, cell_sound wordEq, ?_, trivial, ?_⟩
    · cases m
      all_goals rfl
    · exact ⟨m, rfl, exterior, rfl⟩

def finalRow (p : Counted.Plan) (c : Config) : Bool :=
  accepted c && (top p c).toOption.any (p.accepting.contains ·)

def run (s : Session) (p : Counted.Plan) :
    Nat → Config → Nat → Trace → List Segment → Except String (List Segment)
  | 0, _, _, _, _ => .error "counted replay limit"
  | _ + 1, c, _, [], acc =>
    if finalRow p c then .ok acc.reverse else .error "incomplete counted parse"
  | fuel + 1, c, pos, m :: ms, acc => do
    let x ← next s p c pos (m :: ms)
    run s p fuel x.state x.pos x.rest (x.segment :: acc)

inductive Execution (s : Session) (p : Counted.Plan) :
    Config → Nat → Trace → List Segment → Prop
  | done {c : Config} {pos : Nat} : finalRow p c = true → Execution s p c pos [] []
  | step {c : Config} {pos : Nat} {m : Move} {ms : List Move} {x : Part} {xs : List Segment} :
      next s p c pos (m :: ms) = .ok x →
    PartFacts s p c pos (m :: ms) x → Execution s p x.state x.pos x.rest xs →
    Execution s p c pos (m :: ms) (x.segment :: xs)

theorem Execution.expansion {s : Session} {p : Counted.Plan} {c : Config} {pos : Nat}
    {tr : Trace} {xs : List Segment}
    (e : Execution s p c pos tr xs) : xs.flatMap Segment.trace = tr := by
  induction e with
  | done =>
    rfl
  | step _ facts _ ih =>
    rw [List.flatMap_cons, ih, facts.split]

theorem run_sound {s : Session} {p : Counted.Plan} {fuel : Nat} {c : Config} {pos : Nat}
    {tr : Trace} {acc out : List Segment}
    (valid : Counted.Valid s.emission.grammar s.emission.payload (some p))
    (ok : run s p fuel c pos tr acc = .ok out) :
    ∃ xs, Execution s p c pos tr xs ∧ out = acc.reverse ++ xs := by
  induction fuel generalizing c pos tr acc with
  | zero =>
    contradiction
  | succ fuel ih =>
    cases tr with
    | nil =>
      rw [run] at ok
      split at ok
      case isFalse =>
        contradiction
      cases ok
      exact ⟨[], .done (by assumption), by simp⟩
    | cons m ms =>
      simp only [run, bind, Except.bind] at ok
      split at ok
      · contradiction
      rename_i x part
      obtain ⟨xs, exec, eq⟩ := ih ok
      exact ⟨x.segment :: xs, .step part (next_sound valid part) exec, by simpa using eq⟩

structure Report where
  version : Nat
  start : Nat
  segments : List Segment
  deriving FromJson, ToJson, DecidableEq

def output (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Report := do
  let some p := s.emission.counted | throw "expected a counted translation"
  let tr ← Path.check s i w fuel
  let xs ← run s p (tr.length + 1) (i.root s.emission) 0 tr []
  return ⟨1, i.start, xs⟩

structure Certified (s : Session) (i : Input) (w : Witness) (v : Report) : Prop where
  version : v.version = 1
  start : v.start = i.start
  path : Occurrence s.table.machine (i.root s.emission) w.slots (v.segments.flatMap Segment.trace)
  word : Recognition.WordAt s.emission.original i.start (i.ids s.emission)
  compact : ∃ p, s.emission.counted = some p ∧
    Execution s p (i.root s.emission) 0 (v.segments.flatMap Segment.trace) v.segments

theorem output_sound {records : Generator.Records} {s : Session} {i : Input} {w : Witness}
    {fuel : Nat} {v : Report} (loaded : load records i = .ok s)
    (ok : output s i w fuel = .ok v) : Certified s i w v := by
  unfold output at ok
  simp only [bind, Except.bind, pure, Except.pure] at ok
  split at ok
  all_goals try contradiction
  rename_i p selected
  split at ok
  · contradiction
  rename_i tr checked
  split at ok
  · contradiction
  rename_i xs executed
  cases ok
  obtain ⟨_, _, _, path, word⟩ := Path.check_sound loaded checked
  obtain ⟨ys, runOk, same⟩ := run_sound (plan_sound loaded selected) executed
  simp only [List.reverse_nil, List.nil_append] at same
  subst ys
  have expansion := runOk.expansion
  exact ⟨rfl, rfl, expansion.symm ▸ path, word, p, selected, expansion.symm ▸ runOk⟩

def check (s : Session) (i : Input) (w : Witness) (fuel : Nat) (v : Report) :
    Except String Unit :=
  match output s i w fuel with
  | .error why => .error why
  | .ok found => if found = v then .ok () else .error "different compact execution or expansion"

theorem check_sound {s : Session} {i : Input} {w : Witness} {fuel : Nat} {v : Report}
    (ok : check s i w fuel v = .ok ()) :
    output s i w fuel = .ok v := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  subst v
  assumption

end RustyLR.CountedPaths
