import Lean.Data.Json
import Std.Data.HashMap

structure RustyLR.LR.Policy where
  levels : Array (Option Nat)
  otherToken : Nat
  errorLevel : Option Nat
  associativity : Array (Option String)
  deriving Lean.FromJson, Lean.ToJson, DecidableEq, Inhabited

/- Replay grammar optimization between the two semantic liveness passes.
   Storage positions are source production and occurrence identities within
   a pass. Only the terminal quotient deliberately projects alternatives. -/
namespace RustyLR.GrammarEvidence

structure Item where
  sym : Nat
  binding : Option String
  steps : Array Nat
  deriving Lean.FromJson, Lean.ToJson, BEq, Hashable, Inhabited

structure Production where
  rhs : Array Item
  action : String
  reads : Array String
  inputs : Array Nat
  required : Bool
  discarded : Option String
  prec : Option String
  dprec : Option Nat
  order : Option String
  deriving Lean.FromJson, Lean.ToJson, BEq, Hashable, Inhabited

structure Nonterminal where
  name : String
  pattern : Option String
  root : Bool
  merge : Option String
  ty : Option String
  boxed : Bool
  rules : Array Production
  deriving Lean.FromJson, Lean.ToJson, BEq, Inhabited

structure Helper where
  action : String
  required : Bool
  input : Option (String × String)
  loc : Option String
  output : Option String
  deriving Lean.FromJson, Lean.ToJson, BEq, ReflBEq, LawfulBEq, Inhabited

structure Snapshot where
  nts : Array Nonterminal
  helpers : Array Helper
  classes : Array (Array Nat)
  owners : Array Nat
  other : Nat
  deriving Lean.FromJson, Lean.ToJson, BEq

structure Change where
  kind : String
  output : Snapshot
  deriving Lean.FromJson, Lean.ToJson

structure Trace where
  source : Snapshot
  changes : Array Change
  output : Snapshot
  roots : Array String
  tokenType : String
  lr : LR.Policy
  deriving Lean.FromJson, Lean.ToJson

abbrev Check := Except String Unit

/-- Also checked when optimization is disabled and there is no rewrite trace. -/
def checkClasses (s : Snapshot) (levels : Array (Option Nat)) (otherToken : Nat) : Check := do
  unless s.owners.size == levels.size && s.owners[otherToken]? == some s.other do
    throw "terminal index"
  let mut seen := Array.replicate s.owners.size false
  for c in [:s.classes.size] do
    let members := s.classes[c]!
    if members.isEmpty then throw "empty class"
    for i in members do
      unless s.owners[i]? == some c && !seen[i]! do throw "terminal partition"
      unless levels[i]? == levels[members[0]!]? do throw "terminal precedence"
      seen := seen.set! i true
  if seen.contains false then throw "missing terminal"

/-- The generator starts with one class per terminal in declaration
    order and appends the fallback last, before any class quotient. -/
def initialClasses (s : Snapshot) : Bool :=
  s.owners == Array.range s.classes.size && s.other + 1 == s.classes.size

/-- Nonterminals and ordinary classes are numbered separately. Error has
    code 2. Only the augmented rules contain virtual starts and EOF. -/
def validItem (s : Snapshot) (n : Nonterminal) (x : Item) : Bool :=
  x.steps.all (· < s.helpers.size) &&
  match x.sym % 4 with
  | 0 => x.sym / 4 < s.nts.size
  | 1 => x.sym / 4 < s.classes.size
  | 2 => x.sym == 2 || (n.name == "Augmented" && (x.sym - 6) / 4 < n.rules.size)
  | _ => x.sym == 3 && n.name == "Augmented"

def validate (t : Trace) (s : Snapshot) : Check := do
  if t.roots.isEmpty then throw "missing start"
  for name in t.roots do
    unless s.nts.any (fun n => n.root && n.name == name) do throw s!"unprotected root {name}"
  checkClasses s t.lr.levels t.lr.otherToken
  for n in s.nts do
    for p in n.rules do
      for x in p.rhs do
        unless validItem s n x do throw s!"bad reference in {n.name}"

def derives (ready : Array Bool) (terminals : Bool) (sym : Nat) : Bool :=
  if sym % 4 == 0 then ready[sym / 4]? == some true else terminals

-- A synchronous least fixed point independent of the Rust work queue.
private def iterate (s : Snapshot) (terminals : Bool) : Nat → Array Bool → Array Bool
  | 0, ready => ready
  | steps + 1, ready =>
    let next := s.nts.map fun n =>
      n.rules.any fun p => p.rhs.all fun x => derives ready terminals x.sym
    if ready == next then ready else iterate s terminals steps next

def derivable (s : Snapshot) (terminals : Bool) : Array Bool :=
  iterate s terminals s.nts.size (Array.replicate s.nts.size false)

/-- A finite derivation with a production for every nonterminal occurrence.
    With terminals disabled the same relation witnesses nullability. -/
inductive Derivable (s : Snapshot) (terminals : Bool) : Nat → Prop where
  | rule {i : Nat} {n : Nonterminal} {p : Production} : s.nts[i]? = some n → p ∈ n.rules →
      (∀ x ∈ p.rhs, x.sym % 4 = 0 → Derivable s terminals (x.sym / 4)) →
      (∀ x ∈ p.rhs, x.sym % 4 ≠ 0 → terminals = true) → Derivable s terminals i

private theorem iterate_sound {s : Snapshot} {b : Bool} {k : Nat} {ready : Array Bool}
    (prev : ∀ j, ready[j]? = some true → Derivable s b j) :
    ∀ i, (iterate s b k ready)[i]? = some true → Derivable s b i := by
  induction k generalizing ready with
  | zero =>
    exact prev
  | succ k ih =>
    intro j found
    simp only [iterate] at found
    split at found
    · exact prev j found
    · refine ih ?_ j found
      intro i hit
      rw [Array.getElem?_map] at hit
      obtain ⟨n, here, win⟩ := Option.map_eq_some_iff.mp hit
      obtain ⟨j, hj, children⟩ := Array.any_eq_true.mp win
      refine .rule here (Array.mem_iff_getElem.mpr ⟨j, hj, rfl⟩) ?_ ?_
      · intro x hx nt
        obtain ⟨m, hm, rfl⟩ := Array.mem_iff_getElem.mp hx
        apply prev
        simpa [derives, nt] using Array.all_eq_true.mp children m hm
      · intro x hx term
        obtain ⟨m, hm, rfl⟩ := Array.mem_iff_getElem.mp hx
        simpa [derives, term] using Array.all_eq_true.mp children m hm

theorem derivable_sound {s : Snapshot} {b : Bool} {i : Nat}
    (hit : (derivable s b)[i]? = some true) : Derivable s b i := by
  unfold derivable at hit
  refine iterate_sound ?_ i hit
  intro j
  simp [Array.getElem?_replicate]

def productiveStarts (s : Snapshot) (starts : Array Nat) : Bool :=
  let ready := derivable s true
  starts.all (fun i => ready[i]? == some true)

theorem starts_sound {s : Snapshot} {starts : Array Nat} (ok : productiveStarts s starts = true) :
    ∀ i ∈ starts, Derivable s true i := by
  intro i h
  obtain ⟨j, hj, rfl⟩ := Array.mem_iff_getElem.mp h
  exact derivable_sound (beq_iff_eq.mp (Array.all_eq_true.mp ok j hj))

def Snapshot.hasEmptySets (s : Snapshot) : Bool :=
  s.nts.any (fun n => n.rules.isEmpty && n.pattern == some "TerminalSet")

/-- A greatest fixed point keeps recursive definitions, even ones with
    no finite yield. Only a missing definition can start this cascade. -/
def Snapshot.lowerEmptySets (s : Snapshot) : Snapshot :=
  if s.hasEmptySets then
    let defined := iterate s true s.nts.size (Array.replicate s.nts.size true)
    {s with nts := s.nts.map fun n =>
      {n with rules := n.rules.filter (fun p => p.rhs.all fun x => derives defined true x.sym)}}
  else s

def Snapshot.competitive (s : Snapshot) : Bool :=
  s.nts.any (fun n => n.rules.any (fun p => p.prec.isSome || p.dprec.getD 0 > 0))

def prune (s : Snapshot) (productive : Bool) : Array Nonterminal := Id.run do
  if productive then
    -- A dead continuation may still win a conflict in its live prefix.
    -- Even if the winning rule is elsewhere, deleting its caller can
    -- remove a lookahead and thereby restore a losing action.
    if s.competitive then
      return s.nts
    let ready := derivable s true
    return s.nts.map fun n =>
      {n with rules := n.rules.filter (fun p => p.rhs.all fun x => derives ready true x.sym)}
  let mut live := s.nts.map (·.root)
  for _ in [:s.nts.size] do
    let mut changed := false
    for i in [:s.nts.size] do
      if live[i]! then
        for p in s.nts[i]!.rules do
          for x in p.rhs do
            if x.sym % 4 == 0 && !live[x.sym / 4]! then
              live := live.set! (x.sym / 4) true
              changed := true
    if !changed then break
  return s.nts.mapIdx fun i n => if live[i]! then n else {n with rules := #[]}

def compact (s : Snapshot) : Except String (Array Nonterminal) := do
  let mut kept := #[]
  let mut ids := #[]
  for n in s.nts do
    if n.root || !n.rules.isEmpty then
      ids := ids.push (some kept.size)
      kept := kept.push n
    else ids := ids.push none
  kept.mapM fun n => do
    let rules ← n.rules.mapM fun p => do
      let rhs ← p.rhs.mapM fun x => do
        if x.sym % 4 != 0 then return x
        let some i := ids[x.sym / 4]! | throw "compaction through a removed nonterminal"
        return {x with sym := 4 * i}
      return {p with rhs}
    return {n with rules}

-- A nullable-context edge i -> j means all siblings of that occurrence
-- of j can disappear. The greatest fixed point retains paths to cycles.
def cyclePaths (s : Snapshot) : Array Bool := Id.run do
  let nullable := derivable s false
  let edges := s.nts.map fun n => n.rules.flatMap fun p =>
    let strong := p.rhs.filter fun x => !derives nullable false x.sym
    let choices := if strong.isEmpty then p.rhs else if strong.size == 1 then strong else #[]
    choices.filterMap fun x => if x.sym % 4 == 0 then some (x.sym / 4) else none
  let mut paths := Array.replicate s.nts.size true
  for _ in [:s.nts.size] do
    let next := edges.map fun out => out.any fun j => paths[j]!
    if next == paths then break
    paths := next
  return paths

def unitHelper (tokenType : String) (s : Snapshot) (n : Nonterminal) (p : Production)
    (x : Item) : Except String (Option Helper) := do
  if p.prec.isSome || p.dprec.isSome || p.order.isSome then throw s!"priority on {n.name}"
  let ty := match x.steps.back? with
    | some i => s.helpers[i]!.output
    | none => if x.sym % 4 == 0 then s.nts[x.sym / 4]!.ty else some tokenType
  if p.action == "None" then
    if n.ty.isSome then throw s!"missing value for {n.name}"
    return none
  if p.action == "Identity(0)" then
    -- The source type may use a Rust alias. Only rustc can establish
    -- compatibility, but the forwarded value must still exist.
    if n.ty.isSome && ty.isNone then throw s!"missing identity input for {n.name}"
    return none
  unless p.action.startsWith "custom:" do throw s!"structured unit {n.name}"
  if p.reads.contains "__rustylr_location0" then throw s!"moved parent location in {n.name}"
  let name := x.binding.getD ""
  let raw := if name.startsWith "r#" then (name.drop 2).toString else name
  let loc := "__rustylr_location_" ++ raw
  let dataArg := p.reads.contains "__rustylr_data_0"
  let locArg := p.reads.contains "__rustylr_location_0"
  let dataName := x.binding.isSome && p.reads.contains name
  let locName := x.binding.isSome && p.reads.contains loc
  if dataName && dataArg || locName && locArg then
    throw s!"unsafe helper binding in {n.name}"
  if (dataName || dataArg) && ty.isNone then throw s!"missing helper input for {n.name}"
  let input := if dataArg || dataName then
    ty.map fun t => (if dataArg then "__rustylr_data_0" else name, t)
    else none
  return some {
    action := p.action, required := p.required, input, output := n.ty.orElse fun _ => p.discarded
    loc := if locArg then some "__rustylr_location_0" else if locName then some loc else none
  }

abbrev Expansion := Nat × Array Helper

def checkSplice (inner outer actual : Array Helper) : Bool := inner ++ outer == actual

def edge (units : Array (Option Expansion)) (sym : Nat) : Option Expansion :=
  if sym % 4 == 0 then units[sym / 4]?.join else none

-- Tail recursion walks from the caller down to the surviving child,
-- collecting the helper suffix to be run on the way back up.
def expand (units : Array (Option Expansion)) : Nat → Nat → Array Helper → Except String Expansion
  | 0, _, _ => .error "cyclic unit chain"
  | fuel + 1, sym, pending =>
    match edge units sym with
    | none => .ok (sym, pending)
    | some (next, steps) => expand units fuel next (steps ++ pending)

-- The abstract source semantics runs the child's reductions before the
-- caller's. An observation can include a rejection or a synthesized trace.
inductive Reduces {α : Type} (run : α → Helper → α) (units : Array (Option Expansion)) :
    Nat → Nat → α → α → Prop where
  | stop {sym : Nat} {v : α} : edge units sym = none → Reduces run units sym sym v v
  | step {sym next : Nat} {steps : Array Helper} {target : Nat} {v w : α} :
      edge units sym = some (next, steps) →
      Reduces run units next target v w →
      Reduces run units sym target v (steps.foldl run w)

theorem expand_execution {α : Type} (run : α → Helper → α) (state : α)
    {units : Array (Option Expansion)} {fuel sym target : Nat} {pending actual : Array Helper}
    (valid : expand units fuel sym pending = .ok (target, actual)) :
    ∃ v, Reduces run units sym target state v ∧ actual.foldl run state = pending.foldl run v := by
  induction fuel generalizing sym pending with
  | zero =>
    cases valid
  | succ fuel ih =>
    cases e : edge units sym with
    | none =>
      simp [expand, e] at valid
      obtain ⟨rfl, rfl⟩ := valid
      exact ⟨state, .stop e, rfl⟩
    | some candidate =>
      obtain ⟨next, steps⟩ := candidate
      simp only [expand, e] at valid
      obtain ⟨v, proof, eq⟩ := ih valid
      exact ⟨(Array.foldl run v steps), .step e proof, by rw [eq, Array.foldl_append]⟩

-- Every accepted splice executes an entire source chain before its old
-- consumer, for any interpretation of the individual helper bodies.
theorem splice_execution {α : Type} (run : α → Helper → α) (state : α)
    {units : Array (Option Expansion)} {sym target : Nat} {inner outer actual : Array Helper}
    (valid : expand units (units.size + 1) sym #[] = .ok (target, inner))
    (accepted : checkSplice inner outer actual = true) :
    ∃ v, Reduces run units sym target state v ∧ actual.foldl run state = outer.foldl run v := by
  obtain ⟨v, proof, eq⟩ := expand_execution run state valid
  unfold checkSplice at accepted
  refine ⟨v, proof, ?_⟩
  rw [← eq_of_beq accepted, Array.foldl_append, eq]
  rfl

-- Overapproximate item closure for each incoming symbol. Count distinct
-- contexts, including duplicates, but open each nonterminal only once.
def guardContexts (s : Snapshot) (units images : Array (Option Expansion)) : Check := do
  let mut groups : Std.HashMap Nat (Array (Nat × Bool)) := {}
  for n in s.nts do
    for p in n.rules do
      for i in [1:p.rhs.size] do
        let key := p.rhs[i - 1]!.sym
        groups := groups.insert key ((groups.getD key #[]).push (p.rhs[i]!.sym, i + 1 == p.rhs.size))
  for (_, initial) in groups do
    let mut uses : Std.HashMap Nat Nat := {}
    let mut frontier := initial
    for _ in [:s.nts.size + 1] do
      if frontier.isEmpty then break
      let mut next := #[]
      for (sym, tail) in frontier do
        let count := uses.getD sym 0 + 1
        uses := uses.insert sym count
        if sym % 4 == 0 then
          let i := sym / 4
          if let some (_, steps) := images[i]! then
            if !steps.isEmpty && (!tail || count != 1) then
              throw s!"delayed unit action in {s.nts[i]!.name}"
          if count == 1 then
            for p in s.nts[i]!.rules do
              if let some x := p.rhs[0]? then next := next.push (x.sym, p.rhs.size == 1)
      frontier := next
    for (sym, _) in uses do
      if sym % 4 == 0 then
        if let some (target, _) := units[sym / 4]! then
          unless uses.getD target 0 == 1 do
            throw s!"competing reductions after substitution of {s.nts[sym / 4]!.name}"

def checkUnits (tokenType : String) (s out : Snapshot) : Check := do
  let cycles := cyclePaths s
  let mut units := Array.replicate s.nts.size (none : Option Expansion)
  let mut added := out.helpers.extract s.helpers.size out.helpers.size
  unless out.helpers.extract 0 s.helpers.size == s.helpers do throw "changed previous helpers"
  for i in [:s.nts.size] do
    let n := s.nts[i]!
    if n.rules.isEmpty || !out.nts[i]!.rules.isEmpty then continue
    unless !n.root && !cycles[i]! && n.rules.size == 1 && n.rules[0]!.rhs.size == 1 do
      throw s!"illegal unit deletion of {n.name}"
    let p := n.rules[0]!
    let x := p.rhs[0]!
    let mut steps := x.steps.map fun id => s.helpers[id]!
    if let some h ← unitHelper tokenType s n p x then
      unless added.contains h do throw s!"missing or mistyped helper for {n.name}"
      added := added.erase h
      steps := steps.push h
    units := units.set! i (some (x.sym, steps))
  unless added.isEmpty do throw "extra helper"
  let mut images := units
  for i in [:units.size] do
    if units[i]!.isSome then images := images.set! i (some (← expand units (units.size + 1) (4 * i) #[]))
  guardContexts s units images
  for i in [:s.nts.size] do
    if units[i]!.isSome then continue
    let n := s.nts[i]!
    let after := out.nts[i]!
    unless n.rules.size == after.rules.size do throw s!"production count in {n.name}"
    for p in n.rules, q in after.rules do
      unless {p with rhs := q.rhs} == q && p.rhs.size == q.rhs.size do
        throw s!"production header in {n.name}"
      for x in p.rhs, y in q.rhs do
        let (sym, steps) := if x.sym % 4 == 0 then images[x.sym / 4]!.getD (x.sym, #[]) else (x.sym, #[])
        let outer := x.steps.map (s.helpers[·]!)
        let actual := y.steps.map (out.helpers[·]!)
        unless sym == y.sym && x.binding == y.binding && checkSplice steps outer actual do
          throw s!"unit substitution or helper order in {n.name}"

-- Project only classes. Error, EOF, virtual starts and nonterminals keep
-- distinct tags. Canonical representatives come from the new class lists.
def project (image : Array Nat) (p : Production) : Production :=
  {p with rhs := p.rhs.map fun x =>
    if x.sym % 4 == 1 then {x with sym := 4 * image[x.sym / 4]! + 1} else x}

-- Generated actions refer to slots, never user binding names. The default
-- dynamic precedence of a production is zero.
def key (p : Production) : Production :=
  if p.action.startsWith "custom:" then p else
  {p with rhs := p.rhs.map fun x => {x with binding := none}, dprec := some (p.dprec.getD 0)}

def competing (p q : Production) : Bool := Id.run do
  for i in [:min p.rhs.size q.rhs.size] do
    if p.rhs[p.rhs.size - i - 1]!.sym != q.rhs[q.rhs.size - i - 1]!.sym then return false
  return true

structure Alternatives where
  latest : Nat
  members : Std.HashMap Production Nat

-- Check Cartesian coverage without enumerating an exponential product.
-- Every observed original projects to the key by construction. Thus its
-- fiber is full exactly when it has the product cardinality.
def checkQuotient (s out : Snapshot) : Check := do
  let mut image := #[]
  let mut widths := Array.replicate out.classes.size 0
  for members in s.classes do
    let i := out.owners[members[0]!]!
    unless members.all (fun t => out.owners[t]! == i) do throw "split class"
    image := image.push i
    widths := widths.modify i (· + 1)
  let reps := out.classes.map fun members => s.owners[members[0]!]!
  for n in s.nts, m in out.nts do
    let projected := n.rules.map (project image)
    let mut kept := #[]
    let mut buckets : Std.HashMap Production Alternatives := {}
    for i in [:n.rules.size] do
      let p := n.rules[i]!
      let q := projected[i]!
      if project reps q == p then kept := kept.push q
      let k := key q
      let group := buckets.getD k ⟨i, {}⟩
      if q.rhs.any (fun x => x.sym % 4 == 1 && widths[x.sym / 4]! > 1) then
        if q.action.startsWith "custom:" then throw s!"merged custom production in {n.name}"
        for j in [group.latest + 1:i] do
          if competing q projected[j]! then throw s!"crossed competing reduction in {n.name}"
      let counts := group.members
      let original := key p
      buckets := buckets.insert k ⟨i, counts.insert original (counts.getD original 0 + 1)⟩
    unless kept == m.rules do throw s!"representative production sequence in {n.name}"
    for (q, group) in buckets do
      let mut cardinality := 1
      for x in q.rhs do
        if x.sym % 4 == 1 then
          cardinality := cardinality * widths[x.sym / 4]!
          if cardinality > group.members.size then throw s!"incomplete terminal family in {n.name}"
      unless cardinality == group.members.size do throw s!"class cardinality in {n.name}"
      if cardinality > 1 then
        for (_, count) in group.members do
          unless count == 1 do throw s!"ambiguous terminal family in {n.name}"

def checkChange (t : Trace) (s : Snapshot) (c : Change) : Check := do
  let out := c.output
  validate t out
  if c.kind != "terminal" && {s with nts := out.nts, helpers := out.helpers} != out then
    throw "unexpected class changes"
  if c.kind != "unit" && s.helpers != out.helpers then throw "unexpected helper changes"
  unless s.nts.size == out.nts.size do throw "unexpected number of nonterminals"
  for n in s.nts, m in out.nts do
    unless {n with rules := m.rules} == m do throw s!"nonterminal metadata in {n.name}"
  match c.kind with
  | "unit" => checkUnits t.tokenType s out
  | "terminal" => checkQuotient s out
  | "reach" | "productive" =>
    unless prune s (c.kind == "productive") == out.nts do throw "pruning mismatch"
  | _ => throw "unknown grammar pass"

def replay (t : Trace) : Check := do
  let mut current := t.source
  validate t current
  for c in t.changes do
    match checkChange t current c with
    | .error e => throw s!"{c.kind}: {e}"
    | .ok () => current := c.output
  validate t t.output
  let nts ← compact current
  unless {current with nts} == t.output do throw "compaction mismatch"

end RustyLR.GrammarEvidence

def RustyLR.checkGrammar (payload : Lean.Json) : Except String Unit := do
  GrammarEvidence.replay (← Lean.fromJson? payload)

-- Small verifier mutations. The real trace corpus comes from Rust, so
-- these exercise refusals that working optimizations should never emit.
namespace RustyLR.GrammarEvidence.Tests

private def diagnose (r : Check) : String := match r with
  | .ok () => "ok"
  | .error e => e

private def prod (rhs : Array Item) :
    Production := ⟨rhs, "None", #[], #[], false, none, none, none, none⟩
private def a : Item := ⟨1, none, #[]⟩
private def b : Item := ⟨5, none, #[]⟩
private def source (rules : Array Production) : Snapshot :=
  ⟨#[⟨"S", none, true, none, none, false, rules⟩], #[], #[#[0], #[1]], #[0, 1], 0⟩

private def quotient (rules : Array Production) : String :=
  let out := {source #[prod #[a]] with classes := #[#[0, 1]], owners := #[0, 0]}
  diagnose (checkQuotient (source rules) out)

#guard quotient #[prod #[a], prod #[b]] == "ok"
#guard quotient #[prod #[a]] == "incomplete terminal family in S"
#guard quotient #[prod #[a], prod #[], prod #[b]] == "crossed competing reduction in S"
#guard quotient #[prod #[a], prod #[b], prod #[b]] == "ambiguous terminal family in S"

private def dead (p : Production) : Snapshot :=
  let s := source #[p, prod #[a, ⟨4, none, #[]⟩]]
  {s with nts := s.nts.push ⟨"Never", none, false, none, none, false, #[prod #[b, ⟨4, none, #[]⟩]]⟩}

#guard ((prune (dead (prod #[a])) true)[0]!).rules.size == 1
#guard ((prune (dead {prod #[] with dprec := some 1}) true)[0]!).rules.size == 2
#guard ((prune (dead {prod #[] with prec := some "Fixed(1)"}) true)[0]!).rules.size == 2

private def substitution (steps : Array Nat) (ty : String) (tail : Array Item)
    (competition : Bool) : String :=
  let outer : Helper := ⟨"custom:outer", false, none, none, none⟩
  let inner : Helper := ⟨"custom:inner", false, some ("x", ty), none, none⟩
  let p := {prod #[{b with binding := some "x"}] with action := inner.action, reads := #["x"]}
  let child : Nonterminal := ⟨"A", none, false, none, none, false, #[p]⟩
  let mk := fun x => source (#[prod (#[a, x] ++ tail)] ++ if competition then #[prod #[a, b]] else #[])
  let before := mk ⟨4, none, #[0]⟩
  let after := mk {b with steps}
  let s := {before with nts := before.nts.push child, helpers := #[outer]}
  let out := {after with nts := after.nts.push {child with rules := #[]}, helpers := #[outer, inner]}
  diagnose (checkUnits "char" s out)

#guard substitution #[1, 0] "char" #[] false == "ok"
#guard substitution #[0, 1] "char" #[] false == "unit substitution or helper order in S"
#guard substitution #[1, 0] "u8" #[] false == "missing or mistyped helper for A"
#guard substitution #[1, 0] "char" #[a] false == "delayed unit action in A"
#guard substitution #[1, 0] "char" #[] true == "competing reductions after substitution of A"

end RustyLR.GrammarEvidence.Tests
