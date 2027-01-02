import RustyLR.Early

/-! A local model of the tagged stack. Lists of instructions and cells are
    top first. Bindings returned to the action are in source order. -/
namespace RustyLR.SemanticStack
open Lean

abbrev Key := String × Bool  -- Storage type key and boxing
abbrev Cell (V : Type) := Option (Key × V)

structure Slot where
  stored : Option Key
  name : Option String

structure Op where
  bind : Option (String × Key)
  keep : Bool
  deriving FromJson, ToJson

def accepts (s : Slot) (op : Op) : Bool :=
  match s.name, op.bind with
  | none, none => true
  | some name, some (actual, key) => name == actual && s.stored == some key
  | _, _ => false

/-- Only the last extraction can reserve a slot for the result. -/
def check (reserve : Bool) : List Slot → List Op → Bool
  | [], [] => !reserve
  | s :: ss, op :: ops =>
    accepts s op && (if op.keep then reserve && ss.isEmpty && ops.isEmpty
                     else check reserve ss ops)
  | _, _ => false

variable {V : Type}
abbrev Env (V : Type) := List (String × V)

def load (op : Op) (cell : Cell V) (env : Env V) : Option (Env V) := do
  match op.bind with
  | none => return env
  | some (name, expected) =>
    let (key, v) ← cell
    guard (key == expected)
    return (name, v) :: env

/-- KEEP replaces a moved value with Empty. Truncation drops a cell,
    including an Empty cell. Neither operation is an implicit no-op. -/
def run : List Op → List (Cell V) → Env V → Option (Env V × List (Cell V))
  | [], stack, env => some (env, stack)
  | _ :: _, [], _ => none
  | op :: ops, c :: cs, env => do
    let env' ← load op c env
    run ops (if op.keep then none :: cs else cs) env'

def store (x : Slot × V) : Cell V := x.1.stored.map (·, x.2)
def named (x : Slot × V) : Option (String × V) := x.1.name.map (·, x.2)

theorem load_sound {s : Slot} {op : Op} (ok : accepts s op = true) (v : V) (env : Env V) :
    load op (store (s, v)) env = some ((named (s, v)).toList ++ env) := by
  rcases s with ⟨key, name⟩
  rcases op with ⟨bind, keep⟩
  cases name
  all_goals cases bind
  all_goals simp [accepts, load, store, named] at *
  obtain ⟨rfl, rfl⟩ := ok
  simp [guard]

/-- Parametric in each occurrence's payload. In particular, V may be
    an origin ID, a span, or both. The caller's stack tail is arbitrary. -/
theorem check_sound {reserve : Bool} {xs : List (Slot × V)} {ops : List Op}
    (ok : check reserve (xs.map Prod.fst) ops = true) (tail : List (Cell V)) (env : Env V) :
    run ops (xs.map store ++ tail) env =
      some (xs.reverse.filterMap named ++ env, if reserve then none :: tail else tail) := by
  induction xs generalizing ops env with
  | nil =>
    cases ops
    all_goals simp_all [check, run]
  | cons x xs ih =>
    rcases x with ⟨s, v⟩
    cases ops with
    | nil =>
      simp [check] at ok
    | cons op ops =>
      simp only [List.map_cons, check, Bool.and_eq_true] at ok
      have loaded := load_sound ok.1 v env
      cases keep : op.keep
      · have rest := ih (ops := ops) (by simpa [keep] using ok.2)
        cases b : named (s, v)
        all_goals simp [run, loaded, keep, rest, List.filterMap_append, b]
      · simp [keep] at ok
        obtain ⟨_, ⟨rfl, rfl⟩, rfl⟩ := ok
        cases b : named (s, v)
        all_goals simp [run, loaded, keep, b]

abbrev Step := String × Option Key

/-- Check the storage type at every identity. Even an identity with the
    original type cannot reconstruct a value after a discard. -/
def route (input : Option Key) : List Step → Option (Option Key)
  | [] => some input
  | (action, output) :: steps => do
    let forward ← Shortcuts.unitPush action
    if forward then
      if input.isSome && input == output then route output steps else none
    else if output.isNone then route output steps else none

variable {L : Type}

def walk (loc : Semantics.Locations L) :
    List Step → Cell V → Option L → Option (Cell V × Option L)
  | [], cell, span => some (cell, span)
  | (action, _) :: steps, cell, span => do
    let next ← Shortcuts.unit action cell
    walk loc steps next (Semantics.extent loc [span])

theorem route_sound (loc : Semantics.Locations L) {input output : Option Key} {steps : List Step}
    (ok : route input steps = some output) (v : V) (span : Option L) :
    walk loc steps (input.map (·, v)) span = some (output.map (·, v), span) := by
  induction steps generalizing input with
  | nil =>
    simp [route] at ok
    rw [ok, walk]
  | cons step steps ih =>
    rcases step with ⟨action, ty⟩
    cases h : Shortcuts.unitPush action with
    | none =>
      simp [route, h] at ok
    | some forward =>
      have unit := Shortcuts.unit_sound loc h (input.map (·, v)) span
      rw [walk, (Prod.mk.inj unit).1, (Prod.mk.inj unit).2]
      cases forward
      all_goals simp [route, h] at ok
      · simpa [ok.1] using ih ok.2
      · simpa [ok.1.2] using ih ok.2

structure Arg where
  input : Key
  steps : List Step
  push : Bool
  value : Option String
  position : Option String

def Arg.data (a : Arg) : Slot := ⟨if a.push then some a.input else none, a.value⟩
def Arg.pos (k : Key) (a : Arg) : Slot := ⟨some k, a.position⟩
def Arg.supplied (a : Arg) : Bool := route (some a.input) a.steps == some a.data.stored

structure Plan where
  data : List Op
  locations : List Op
  moved : Bool
  result : Key
  conditional : Bool
  deriving FromJson, ToJson

structure Entry where
  rule : Nat
  origins : List Nat
  plan : Plan
  deriving FromJson, ToJson

def Entry.inOrder (e : Entry) (arity : Nat) : Bool :=
  e.origins == (List.range arity).reverse

def validate (k : Key) (args : List Arg) (p : Plan) : Except String Unit :=
  if !args.all Arg.supplied then .error "unit payload"
  else if !check true (args.map Arg.data) p.data then .error "value extraction"
  else if p.moved != (args.length == 1) then .error "unit location"
  else if !check false (args.map (Arg.pos k)) p.locations then .error "location extraction"
  else .ok ()

abbrev Child (L V : Type) := Arg × Semantics.Child L V

def values (x : Child L V) := (x.1.data, x.2.value)
def positions (k : Key) (x : Child L V) := (x.1.pos k, x.2.location)

/-- Materialize the child frames by interpreting every original unit
    reduction. The generated program sees one frame per RHS occurrence. -/
def frame (loc : Semantics.Locations L) (k : Key) (x : Child L V) :
    Option (Cell V × Cell L) := do
  let (cell, some span) ← walk loc x.1.steps (some (x.1.input, x.2.value)) (some x.2.location)
    | none
  return (cell, some (k, span))

theorem frames_sound (loc : Semantics.Locations L) (k : Key) {xs : List (Child L V)}
    (ok : (xs.map Prod.fst).all Arg.supplied = true) :
    xs.mapM (frame loc k) =
      some (xs.map fun x => (store (values x), store (positions k x))) := by
  induction xs with
  | nil =>
    rfl
  | cons x xs ih =>
    simp only [List.map_cons, List.all_cons, Bool.and_eq_true] at ok
    have route_ok := route_sound loc (beq_iff_eq.mp ok.1) x.2.value (some x.2.location)
    simp only [Option.map_some] at route_ok
    have one : frame loc k x = some (store (values x), store (positions k x)) := by
      simp [frame, route_ok, store, values, positions, Arg.pos]
    simp [List.mapM_cons, one, ih ok.2]

/-- The driver pops a single child before calling the action. Only a
    location0 read can access this child. A stack pop would hit the caller. -/
def readPositions (p : Plan) (width : Nat) (stack : List (Cell L)) :
    Option (Env L × List (Cell L)) := do
  let (unit, rest) := if width == 1 then (stack.head?, stack.tail) else (none, stack)
  if p.moved then
    let span ← unit
    let [op] := p.locations | none
    return (← load op span [], rest)
  else run p.locations rest []

theorem positions_sound {p : Plan} {slots : List Slot}
    (source : p.moved = (slots.length == 1))
    (checked : check false slots p.locations = true) (stack : List (Cell L)) :
    readPositions p slots.length stack = run p.locations stack [] := by
  match slots with
  | [_] =>
    cases ops : p.locations with
    | nil =>
      simp [ops, check] at checked
    | cons op rest =>
      cases kept : op.keep
      all_goals cases rest
      all_goals simp [ops, check, kept] at checked
      cases stack
      all_goals simp [readPositions, source, ops, kept, run]
  | [] | _ :: _ :: _ =>
    simp [readPositions, source]

def extract (loc : Semantics.Locations L) (k : Key) (xs : List (Child L V)) (p : Plan)
    (ds : List (Cell V)) (ls : List (Cell L)) :
    Option ((Env V × List (Cell V)) × (Env L × List (Cell L))) := do
  let cells ← xs.mapM (frame loc k)
  let data ← run p.data (cells.map Prod.fst ++ ds) []
  let spans ← readPositions p xs.length (cells.map Prod.snd ++ ls)
  return (data, spans)

theorem validate_sound (loc : Semantics.Locations L) {k : Key} {xs : List (Child L V)} {p : Plan}
    (ok : validate k (xs.map Prod.fst) p = .ok ())
    (ds : List (Cell V)) (ls : List (Cell L)) :
    extract loc k xs p ds ls =
    some ((xs.reverse.filterMap (named ∘ values), none :: ds),
          (xs.reverse.filterMap (named ∘ positions k), ls)) := by
  unfold validate at ok
  -- Each failed check returns a distinct validation error.
  split at ok
  · contradiction
  split at ok
  · contradiction
  split at ok
  · contradiction
  split at ok
  · contradiction
  rename_i supply data source spans
  have dispatch := positions_sound (L := L) (p := p) (slots := (xs.map Prod.fst).map (Arg.pos k))
    (by simpa using source) (by simpa using spans)
  simp only [List.length_map] at dispatch
  have f := frames_sound loc k (xs := xs) (by simpa using supply)
  have d := check_sound (xs := xs.map values) (ops := p.data) (reserve := true)
    (by simpa [Function.comp_def, values] using data) ds []
  have l := check_sound (xs := xs.map (positions k)) (ops := p.locations) (reserve := false)
    (by simpa [Function.comp_def, positions] using spans) ls []
  simp [Function.comp_def, List.filterMap_map] at d l
  simp [extract, dispatch, f, Function.comp_def, d, l]

def stores (p : Plan) (ty : Key) (push : Bool) : Bool :=
  p.result == ty && (push || p.conditional)

/-- At this boundary the action has already run. Suppressing the store
    must not suppress rejection. validate_sound supplies the Empty slot. -/
def commit (p : Plan) (push : Bool) (stack : List (Cell V)) (out : Except E V) :
    Except E (List (Cell V)) := do
  let v ← out
  if p.conditional && !push then return stack
  return some (p.result, v) :: stack.tail

theorem stores_sound {p : Plan} {ty : Key} {push : Bool} (ok : stores p ty push = true)
    (ds : List (Cell V)) (out : Except E V) :
    commit p push (none :: ds) out =
      (Semantics.observe push out).map (fun v => v.map (ty, ·) :: ds) := by
  simp [stores] at ok
  rw [← ok.1]
  rcases p with ⟨_, _, _, _, conditional⟩
  -- An omitted push requires a conditional store.
  cases push with
  | false =>
    have conditional_store : conditional = true := by
      simpa using ok.2
    subst conditional
    cases out
    all_goals rfl
  | true =>
    cases conditional
    all_goals cases out
    all_goals rfl

/-- Any fixed action receives the source bindings and a common parent
    span. The result or rejection is observed at the actual goto. -/
theorem reduction_sound (loc : Semantics.Locations L) {k ty : Key} {push : Bool}
    {xs : List (Child L V)} {p : Plan} (inputs : validate k (xs.map Prod.fst) p = .ok ())
    (output : stores p ty push = true) (act : Env V → Env L → L → Except E V)
    (parent : L) (ds : List (Cell V)) (ls : List (Cell L)) :
    (do
      let ((vs, stack), (spans, rest)) ← extract loc k xs p ds ls
      return (commit p push stack (act vs spans parent), rest)) =
    some ((Semantics.observe push (act (xs.reverse.filterMap (named ∘ values))
      (xs.reverse.filterMap (named ∘ positions k)) parent)).map
        (fun v => v.map (ty, ·) :: ds), ls) := by
  simp [validate_sound loc inputs, stores_sound output]

/-! Replay the emitter's tagged stack plans. The expected production list
    comes from the final grammar, action summaries and LR rows. Neither
    eligibility nor the order of the reads comes from the supplied plans. -/

structure Report where
  location : String
  accumulators : Array (Nat × String)
  entries : List Entry
  deriving FromJson, ToJson

open GrammarEvidence

/-- A private list can use a different physical type. Rust supplies that
    type. Check the repetition family and the propagation through generated
    wrappers before using it as a key. This does not interpret the fold. -/
private def layout (g : Values.Snapshot) (optimized : Bool) (acc : Array (Nat × String)) :
    Except String (Array (Option Key)) := do
  let nts := g.ir.nts
  let mut keys := (Array.range nts.size).map fun i => Early.storage g (4, i)
  if acc.isEmpty then return keys
  unless optimized && nts.all (·.merge.isNone) do throw "unexpected accumulator layout"
  let mut changed := Array.replicate nts.size false
  let mut next := 0
  for (i, ty) in acc do
    let some n := nts[i]? | throw "unknown accumulator"
    unless next ≤ i && !ty.isEmpty && n.ty.isSome && !n.boxed &&
        n.pattern.any (#["PlusLeft", "Plus", "Star", "Group", "Optional"].contains ·) do
      throw "invalid accumulator"
    changed := changed.set! i true
    keys := keys.set! i (some (ty, false))
    next := i + 1
  for (i, ty) in acc do
    let n := nts[i]!
    if n.pattern == some "PlusLeft" then
      unless n.rules.any (·.action.startsWith "VecInit(") &&
          n.rules.any (·.action.startsWith "VecPush ") do throw "missing accumulator core"
    else
      let optional := n.pattern == some "Optional"
      let mut linked := false
      for p in n.rules do
        for x in p.rhs, j in [:p.rhs.size] do
          let forward := if optional then s!"OptionSome({j})" else s!"Identity({j})"
          if p.action == forward && x.sym % 4 == 0 && changed[x.sym / 4]? == some true then
            let some (fromTy, _) := keys[x.sym / 4]! | throw "missing accumulator type"
            let expected := if optional then s!"Option < {fromTy} >" else fromTy
            unless ty == expected do throw "inconsistent accumulator type"
            linked := true
      unless linked do throw "orphan accumulator wrapper"
  return keys

structure Requirement where
  rule : Nat
  data : List Slot
  locations : List Slot
  result : Key
  conditional : Bool

-- Simultaneous named and positional reads introduce an extra alias
-- assignment in Rust. Such actions are outside the direct-read subset.
private def binding (p : Production) (pos : String) (named : Option String) :
    Option (Option String) :=
  match (pos :: named.toList).filter p.reads.contains with
  | [] => some none
  | [name] => some (some name)
  | _ => none

private def reads (p : Production) (x : Item) (i : Nat) :
    Option (Option String × Option String) := do
  let named := x.binding.map fun n => "__rustylr_location_" ++ (n.dropPrefix "r#").toString
  return (← binding p s!"__rustylr_data_{i}" x.binding,
          ← binding p s!"__rustylr_location_{i}" named)

def requirements (g : Values.Snapshot) (optimized : Bool) (marked : Array Bool)
    (rows : Array Encoding.State) (location : String) (acc : Array (Nat × String)) :
    Except String (List Requirement) := do
  let rules := Normalization.productions g.ir
  let used ← Early.usage rules.size rows
  unless used == marked do throw "changed production usage"
  let keys ← layout g optimized acc
  if !optimized then return []
  let mut guarded := Array.replicate g.ir.nts.size false
  for s in rows do
    for a in s.gotos do
      if a.nt ≥ guarded.size then throw "unknown stack goto"
      if !a.push then guarded := guarded.set! a.nt true
  let mut required := #[]
  for (lhs, p) in rules, live in used, rule in [:rules.size] do
    if !live || !p.action.startsWith "custom:" || p.rhs.any (!·.steps.isEmpty) then continue
    let some result := keys[lhs]! | continue
    let conditional := guarded[lhs]!
    if conditional && !p.required then continue
    let some bindings := p.rhs.mapIdxM fun i x => reads p x i | continue
    let mut data := []
    let mut spans := []
    for x in p.rhs, (name, span) in bindings, i in [:p.rhs.size] do
      unless name.isSome == p.inputs.contains i do throw "inconsistent action reads"
      let sym := Normalization.tagged x.sym
      if sym.1 == 4 && sym.2 ≥ keys.size then throw "unknown stack input"
      let key := if sym.1 == 4 then keys[sym.2]?.join else Early.storage g sym
      if sym.1 == 0 && name.isSome && key.isNone then throw "missing terminal payload"
      -- An identifier can refer to surrounding Rust when the underlying
      -- symbol has no value. Its child span is still independently live.
      data := (⟨key, if key.isSome then name else none⟩ : Slot) :: data
      spans := (⟨some (location, false), span⟩ : Slot) :: spans
    let some first := data.getLast? | continue
    if first.name.isNone then continue
    required := required.push (⟨rule, data, spans, result, conditional⟩ : Requirement)
  return required.toList

def matchesPlan (r : Requirement) (e : Entry) : Bool :=
  e.inOrder r.data.length && e.plan.moved == (r.data.length == 1) &&
  e.plan.result == r.result && e.plan.conditional == r.conditional &&
  check true r.data e.plan.data && check false r.locations e.plan.locations

/-- Once the incoming frames supply the required slots, a matched plan
    discharges both premises of reduction_sound for any allowed goto. -/
theorem matchesPlan_valid {r : Requirement} {e : Entry} {args : List Arg} {k : Key} {push : Bool}
    (ok : matchesPlan r e = true) (supply : args.all Arg.supplied = true)
    (data : args.map Arg.data = r.data) (spans : args.map (Arg.pos k) = r.locations)
    (allowed : (push || r.conditional) = true) :
    validate k args e.plan = .ok () ∧ stores e.plan r.result push = true := by
  simp only [matchesPlan, ← data, ← spans, List.length_map, Bool.and_eq_true, beq_iff_eq] at ok
  obtain ⟨⟨⟨⟨⟨_, moved⟩, result⟩, conditional⟩, values⟩, locations⟩ := ok
  simp [validate, supply, values, moved, locations, stores, result, conditional, allowed]

def compare : List Requirement → List Entry → Except String Unit
  | [], [] => .ok ()
  | [], e :: _ => .error s!"unexpected stack plan {e.rule}"
  | r :: _, [] => .error s!"missing stack plan {r.rule}"
  | r :: rs, e :: es =>
    if r.rule != e.rule then .error s!"expected stack plan {r.rule}, got {e.rule}"
    else if matchesPlan r e then compare rs es
    else .error s!"invalid stack plan {r.rule}"

/-- Every required production gets exactly one plan, in order. Both
    missing and additional entries fail even if all other reads agree. -/
theorem compare_sound {rs : List Requirement} {es : List Entry} (ok : compare rs es = .ok ()) :
    rs.map Requirement.rule = es.map Entry.rule ∧
    (rs.zip es).all (fun (r, e) => matchesPlan r e) = true := by
  induction rs generalizing es with
  | nil =>
    cases es
    all_goals simp_all [compare]
  | cons r rs ih =>
    cases es with
    | nil =>
      simp [compare] at ok
    | cons e es =>
      simp only [compare] at ok
      split at ok
      · contradiction
      · rename_i eq
        split at ok
        · rename_i accepted
          have same : r.rule = e.rule := by
            simpa using eq
          obtain ⟨ids, plans⟩ := ih ok
          simp [same, ids, accepted, plans]
        · contradiction

def verify (g : Values.Snapshot) (optimized : Bool) (used : Array Bool)
    (rows : Array Encoding.State) (report : Report) : Except String Unit := do
  let expected ← requirements g optimized used rows report.location report.accumulators
  compare expected report.entries

theorem verify_sound {g : Values.Snapshot} {optimized : Bool} {used : Array Bool}
    {rows : Array Encoding.State} {report : Report}
    (ok : verify g optimized used rows report = .ok ()) :
    ∃ rs, requirements g optimized used rows report.location report.accumulators = .ok rs ∧
      rs.map Requirement.rule = report.entries.map Entry.rule ∧
      ∀ r e, (r, e) ∈ rs.zip report.entries → matchesPlan r e = true := by
  unfold verify at ok
  cases h : requirements g optimized used rows report.location report.accumulators with
  | error why =>
    rw [h] at ok
    contradiction
  | ok rs =>
    rw [h] at ok
    obtain ⟨ids, all⟩ := compare_sound (rs := rs) (es := report.entries) ok
    exact ⟨rs, rfl, ids, fun r e pair => List.all_eq_true.mp all (r, e) pair⟩

end RustyLR.SemanticStack
