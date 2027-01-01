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

def legal (s : Session) (p : Counted.Plan) (f : Counted.Field) (ks : List Nat) (v : Visit) : Bool :=
  let r := region s p f
  let n := v.right - v.left
  let input := ks.take n
  input.all (· ∈ Counted.alphabet r.source) &&
    Counted.original r input 1 (Counted.start r) ==
      some (.stop n v.look (some (Counted.result f n)))

def legalVisit (s : Session) (p : Counted.Plan) (c : Config) : Option Visit → Bool
  | none => true
  | some v =>
    match p.fields.toList[v.field]? with
    | none => false
    | some f => legal s p f c.input.tail v

def Handoff (s : Session) (p : Counted.Plan) (c : Config) : Option Visit → Prop
  | none => True
  | some v => ∃ f, p.fields.toList[v.field]? = some f ∧
    let r := region s p f
    let n := v.right - v.left
    let input := c.input.tail.take n
    let stop := some (Counted.Trace.stop n v.look (some (Counted.result f n)))
    Counted.original r input 1 (Counted.start r) = stop ∧
      ∀ cap, Counted.drive r cap input (Counted.project f 1) (Counted.stored f cap 1) = stop

theorem plan_sound {records i s p} (loaded : load records i = .ok s)
    (plan : s.emission.counted = some p) :
    Counted.Valid s.emission.grammar s.emission.payload (some p) := by
  have valid := load_sound loaded
  obtain ⟨a,parsed,_,_,_,_,_,_,_,_,_,_,_,_,_,_,counted,_⟩ :=
    Generator.validate_sound valid.checked
  rw [valid.parsed] at parsed
  cases parsed
  rw [← plan]
  exact counted

theorem handoff_sound {s p c v}
    (valid : Counted.Valid s.emission.grammar s.emission.payload (some p))
    (ok : legalVisit s p c v = true) : Handoff s p c v := by
  cases v with
  | none => trivial
  | some v =>
    simp only [legalVisit] at ok
    split at ok <;> try contradiction
    rename_i f found
    simp only [legal,Bool.and_eq_true,List.all_eq_true,decide_eq_true_eq,beq_iff_eq] at ok
    refine ⟨f,found,ok.2,fun cap => ?_⟩
    exact (valid.2.2.2 f (List.mem_of_getElem? found) _ ok.1 cap).symm.trans ok.2

def top (p : Counted.Plan) (c : Config) : Except String Nat := do
  let (q,0)::_ := c.stack | throw "expected exterior state"
  Counted.live p q

def cell (e : Payload) (p : Counted.Plan) (row k : Nat) : Except String Nat := do
  let some w := p.actions[row*e.width+k]? | throw "missing compact cell"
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
    let some (nt,len) := s.table.machine.rule rule | throw "unknown reduction"
    unless w == reduceWord nt len rule do throw "wrong exterior reduction"
    let (q,0)::_ := c.stack.drop len | throw "missing exterior base"
    let base ← Counted.live p q
    let some g := p.gotos[base*s.emission.payload.ntWidth+nt]? | throw "missing compact goto"
    unless g == target dst false || g == target dst true do throw "wrong exterior goto"

def phase (f : Counted.Field) (exit n : Nat) : Nat :=
  match Counted.project f n with
  | .early _ => f.early
  | .ready _ => f.openRow
  | .full => exit

def field (s : Session) (p : Counted.Plan) (i pos : Nat) (f : Counted.Field)
    (c d : Config) (w : Nat) : Except String Visit := do
  let e := s.emission.payload
  let r := region s p f
  let some (.stop n look (some _)) := Counted.counter r c.input.tail 1
    | throw "incomplete or rejected field"
  unless 0 < pos && f.min ≤ n && n ≤ f.max && c.input.take n == List.replicate n f.key &&
      c.input.drop n == d.input && d.input.head? == some look &&
      d.stack == (f.exit,0) :: c.stack do throw "different handoff position or stack"
  unless w == shiftWord 1 f.early f.keep do throw "wrong compact entry"
  let exit ← Counted.live p f.exit
  let rows := (List.range n).map fun j => phase f exit (j+1)
  for q in rows.dropLast do
    unless (← cell e p q f.key) == shiftWord 1 f.openRow f.keep do
      throw "invalid compact loop"
  let some last := rows.getLast? | throw "empty counter visit"
  unless (← cell e p last look) == (← cell e p exit look) do throw "different pending lookahead"
  let left := pos-1
  let kept := if f.keep then some ((List.range n).map (left+·)) else none
  return ⟨i,left,left+n,look,rows,kept⟩

/-- Stop with the first reduction back to the field nonterminal. -/
def through (t : Machine) (nt : Nat) : Trace → Trace
  | [] => []
  | .shift :: rest => .shift :: through t nt rest
  | .reduce id :: rest =>
    if (t.rule id).map Prod.fst == some nt then [.reduce id]
    else .reduce id :: through t nt rest

def applyPart (t : Machine) (floor : Nat) (c : Config) (ms : Trace) :
    Except String Config := do
  let mut current := c
  for m in ms do
    unless order (moves t current) == [m] do throw "expected a forced move"
    if let .reduce id := m then
      let some (_,n) := t.rule id | throw "invalid rule"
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
  let k::_ := c.input | throw "expected a lookahead"
  let (q,0)::_ := c.stack | throw "expected an exterior stack"
  let row ← top p c
  let w ← cell s.emission.payload p row k
  let t := s.table.machine
  if let some (f,i) := p.fields.toList.zipIdx.find? (fun (f,_) => f.entry == q && f.key == k) then
    unless m == .shift do throw "expected a field shift"
    let part := through t f.nt tr
    let some (.reduce id) := part.getLast? | throw "incomplete private region"
    unless (t.rule id).map Prod.fst == some f.nt do throw "missing field reduction"
    let d ← applyPart t c.stack.length c part
    let v ← field s p i pos f c d w
    return ⟨⟨row,k,w,some v,part.map ParseTree.encode⟩,d,v.right+1,tr.drop part.length⟩
  let d ← applyPart t 0 c [m]
  ordinary s p c d m w
  let offset := if m == .shift then 1 else 0
  return ⟨⟨row,k,w,none,[ParseTree.encode m]⟩,d,pos+offset,ms⟩

def finalRow (p : Counted.Plan) (c : Config) : Bool :=
  accepted c && (top p c).toOption.any (p.accepting.contains ·)

def run (s : Session) (p : Counted.Plan) :
    Nat → Config → Nat → Trace → List Segment → Except String (List Segment)
  | 0, _, _, _, _ => .error "counted replay limit"
  | _+1, c, _, [], acc =>
    if finalRow p c then .ok acc.reverse else .error "incomplete counted parse"
  | fuel+1, c, pos, m::ms, acc => do
    let x ← next s p c pos (m::ms)
    unless legalVisit s p c x.segment.visit do throw "field disagrees with ordinary LR"
    run s p fuel x.state x.pos x.rest (x.segment::acc)

inductive Execution (s : Session) (p : Counted.Plan) :
    Config → Nat → Trace → List Segment → Prop
  | done {c pos} : finalRow p c = true → Execution s p c pos [] []
  | step {c pos m ms x xs} : next s p c pos (m::ms) = .ok x →
    Handoff s p c x.segment.visit → Execution s p x.state x.pos x.rest xs →
    Execution s p c pos (m::ms) (x.segment::xs)

theorem run_sound {s p fuel c pos tr acc out}
    (valid : Counted.Valid s.emission.grammar s.emission.payload (some p))
    (ok : run s p fuel c pos tr acc = .ok out) :
    ∃ xs, Execution s p c pos tr xs ∧ out = acc.reverse ++ xs := by
  induction fuel generalizing c pos tr acc with
  | zero => contradiction
  | succ fuel ih =>
    cases tr with
    | nil =>
      rw [run] at ok
      split at ok <;> try contradiction
      cases ok
      exact ⟨[],.done (by assumption),by simp⟩
    | cons m ms =>
      simp only [run,bind,Except.bind] at ok
      split at ok <;> try contradiction
      rename_i x part
      split at ok <;> try contradiction
      rename_i checked
      obtain ⟨xs,exec,eq⟩ := ih ok
      exact ⟨x.segment::xs,.step part (handoff_sound valid (by simpa using checked)) exec,
        by simpa using eq⟩

structure Report where
  version : Nat
  start : Nat
  segments : List Segment
  deriving FromJson, ToJson, DecidableEq

def output (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Report := do
  let some p := s.emission.counted | throw "expected a counted translation"
  let tr ← Path.check s i w fuel
  let xs ← run s p (tr.length+1) (i.root s.emission) 0 tr []
  if xs.flatMap Segment.trace = tr then return ⟨1,i.start,xs⟩
  throw "different expansion"

structure Certified (s : Session) (i : Input) (w : Witness) (v : Report) : Prop where
  path : Occurrence s.table.machine (i.root s.emission) w.slots (v.segments.flatMap Segment.trace)
  word : Recognition.WordAt s.emission.original i.start (i.ids s.emission)
  compact : ∃ p, s.emission.counted = some p ∧
    Execution s p (i.root s.emission) 0 (v.segments.flatMap Segment.trace) v.segments

theorem output_sound {records s i w fuel v} (loaded : load records i = .ok s)
    (ok : output s i w fuel = .ok v) : Certified s i w v := by
  unfold output at ok
  simp only [bind,Except.bind,pure,Except.pure] at ok
  split at ok <;> try contradiction
  rename_i p selected
  split at ok <;> try contradiction
  rename_i tr checked
  split at ok <;> try contradiction
  rename_i xs executed
  split at ok <;> try contradiction
  rename_i expansion
  cases ok
  obtain ⟨_,_,_,path,word⟩ := Path.check_sound loaded checked
  obtain ⟨ys,runOk,same⟩ := run_sound (plan_sound loaded selected) executed
  simp only [List.reverse_nil,List.nil_append] at same
  subst ys
  exact ⟨expansion.symm ▸ path,word,p,selected,expansion.symm ▸ runOk⟩

def check (s : Session) (i : Input) (w : Witness) (fuel : Nat) (v : Report) :
    Except String Unit :=
  match output s i w fuel with
  | .error why => .error why
  | .ok found => if found = v then .ok () else .error "different compact execution or expansion"

theorem check_sound {s i w fuel v} (ok : check s i w fuel v = .ok ()) :
    output s i w fuel = .ok v := by
  unfold check at ok
  split at ok <;> try contradiction
  split at ok <;> try contradiction
  subst v
  assumption

end RustyLR.CountedPaths
