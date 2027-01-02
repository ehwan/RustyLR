import RustyLR.Early

/-! Reconstruct the LR automaton from the ordered productions and declared
    conflict policy. The candidate rows and their item sets are outputs to
    compare, never seeds for closure or lookahead propagation. -/
namespace RustyLR.LR
open Std Lean Normalization
open Encoding (Symbol)

local instance {α β : Type} [Ord α] [Ord β] : Ord (α × β) := Ord.lex inferInstance inferInstance

abbrev Check := Except String
private abbrev Dot := Nat × Nat
private abbrev Kernel := Array (Dot × Nat)
private abbrev Reductions := Array (Symbol × Array Nat)
private abbrev Successors := Array (Symbol × Kernel)

-- The number of classes fixes the error and EOF bits. The virtual start
-- is always first in an augmented production and never a lookahead.
private def index (classes : Nat) (t : Symbol) : Nat :=
  if t.1 == 0 then t.2 else classes + t.1 - 1

private def terminal (classes bit : Nat) : Symbol :=
  if bit < classes then (0, bit) else (bit - classes + 1, 0)

private structure Info where
  rules : Array BuilderRule
  heads : Array (Array Nat)
  classes : Nat
  augmented : Nat
  initial : Nat
  levels : Array (Option Nat)
  prec : Array (Option Nat)
  assoc : Array (Option String)
  first : Array (Nat × Bool)

private def suffix (classes : Nat) (first : Array (Nat × Bool)) (rhs : Array Symbol)
    (start inherited : Nat) : Nat × Bool := Id.run do
  let mut mask := 0
  for i in [start:rhs.size] do
    let x := rhs[i]!
    if x.1 != 4 then return (mask ||| (1 <<< index classes x), false)
    let (fs, nullable) := first[x.2]!
    mask := mask ||| fs
    unless nullable do return (mask, false)
  return (mask ||| inherited, true)

/-- Use the least fixed point. Every change adds a terminal or nullability
    to one nonterminal. Each augmentation can contribute one virtual start. -/
private def firsts (rules : Array BuilderRule) (count classes starts : Nat) :
    Array (Nat × Bool) := Id.run do
  let mut first := Array.replicate count (0, false)
  for _ in [:count * (classes + starts + 3)] do
    let mut changed := false
    for r in rules do
      let (mask, empty) := suffix classes first r.rhs 0 0
      let (old, nullable) := first[r.lhs]!
      let next := (old ||| mask, nullable || empty)
      if next != (old, nullable) then
        first := first.set! r.lhs next
        changed := true
    unless changed do break
  return first

private def prepare (p : Policy) (g : Values.Snapshot) (rs : Array BuilderRule) :
    Check Info := do
  let classes := g.ir.classes.size
  let some root := g.ir.nts.findIdx? (·.name == "Augmented") | throw "missing augmented start"
  unless !g.starts.isEmpty && p.levels.size == g.ir.owners.size &&
      p.associativity.all (fun x => x.isNone || x == some "Left" || x == some "Right") do
    throw "invalid LR policy"
  let mut levels := #[]
  for members in g.ir.classes do
    let some i := members[0]? | throw "empty terminal class"
    let some level := p.levels[i]? | throw "missing terminal precedence"
    unless members.all (fun j => p.levels[j]? == some level) do throw "mixed class precedence"
    levels := levels.push level
  levels := levels.push p.errorLevel
  unless levels.all (fun v => v.all (· < p.associativity.size)) do throw "unknown precedence level"
  -- Extra nonterminals are synthetic markers, each with its own rule.
  -- Bound the index before allocating by a caller-supplied symbol number.
  unless rs.all (·.lhs < g.ir.nts.size + rs.size) do throw "invalid LR left side"
  let count := rs.foldl (fun n r => max n (r.lhs + 1)) g.ir.nts.size
  let mut heads := Array.replicate count #[]
  let mut prec := #[]
  for r in rs, id in [:rs.size] do
    heads := heads.modify r.lhs (·.push id)
    for (k, i) in r.rhs do
      unless (k == 0 && i < classes) || (k == 1 && i == 0) ||
          (k == 4 && i < count && i != root) ||
          (r.lhs == root && ((k == 2 && i == 0) || (k == 3 && i < g.starts.size))) do
        throw "invalid LR symbol"
    if r.prec == "None" then prec := prec.push none
    else
      let some n := ((r.prec.drop 6).dropEnd 1).toString.toNat? | throw "bad rule precedence"
      unless n < p.associativity.size && r.prec == s!"Fixed({n})" do throw "bad rule precedence"
      prec := prec.push (some n)
  unless heads[root]!.size == g.starts.size do throw "wrong augmented start count"
  for id in heads[root]!, i in [:g.starts.size] do
    unless rs[id]!.rhs == #[(3, i), (4, g.starts[i]!), (2, 0)] do throw "wrong augmented production"
  return ⟨rs, heads, classes, root, g.ir.nts.size, levels, prec, p.associativity,
    firsts rs count classes g.starts.size⟩

private def sorted {α β : Type} [Ord α] (xs : Array (α × β)) :=
  xs.qsort (fun x y => compare x.1 y.1 == .lt)

/-- Accumulate incoming lookaheads per predicted nonterminal. A prediction
    with an empty mask still introduces all of its dot-zero items. -/
private def close (g : Info) (kernel : Kernel) : Check Kernel := do
  let mut predictions : Array (Option Nat) := Array.replicate g.heads.size none
  let mut pending := kernel
  let mut atItem := 0
  let limit := kernel.size + g.rules.size * (g.classes + 3)
  for _ in [:limit] do
    let some ((i, dot), incoming) := pending[atItem]? | break
    atItem := atItem + 1
    let rhs := g.rules[i]!.rhs
    let some (4, n) := rhs[dot]? | continue
    let mask := (suffix g.classes g.first rhs (dot + 1) incoming).1
    let next := mask ||| predictions[n]!.getD 0
    if predictions[n]! == some next then continue
    predictions := predictions.set! n (some next)
    if g.heads[n]!.isEmpty then throw "undefined nonterminal in LR closure"
    for id in g.heads[n]! do pending := pending.push ((id, 0), next)
  unless atItem == pending.size do throw "incomplete LR closure"
  let mut items := kernel
  for mask in predictions, n in [:predictions.size] do
    if let some bits := mask then
      for id in g.heads[n]! do items := items.push ((id, 0), bits)
  return sorted items

private abbrev ShiftSite := Nat × Symbol × Items
/-- A veto names the precise missing decision. `none` denotes a shift.
    These sites come from closure and policy, never from the certificate's
    grouped diagnostics, which lose both state and lookahead. -/
structure Veto where
  row : Nat
  column : Nat
  rule : Option Nat
  deriving DecidableEq, Repr, Hashable

private structure Resolutions where
  vetoes : List Veto := []
  sr : HashMap ShiftSite (HashSet Nat) := {}
  rr : HashSet (Nat × Array Nat × Array Nat) := {}

/-- Diagnostics group repeated decisions. Rotation uses these barriers
    even when the losing items have disappeared from the table. -/
private def barriers (s : Resolutions) : Resolved :=
  let shifts := (sorted s.sr.toArray).map fun ((_, _, items), ids) =>
    (items.map Prod.fst, ids.toArray.qsort (· < ·))
  shifts ++ (s.rr.toArray.qsort (fun a b => compare a b == .lt)).map Prod.snd

private def atDot (g : Info) (x : Dot) := g.rules[x.1]!.rhs[x.2]?

/-- Apply %dprec to ordinary reductions first. A competing shift disappears
    only when every surviving reduction wins against it. -/
private def resolve (g : Info) (q : Nat) (items : Items) (rs : Reductions)
    (prior : Resolutions) : Items × Reductions × HashSet Symbol × Resolutions := Id.run do
  let mut vetoes := prior.vetoes
  let mut sr := prior.sr
  let mut rr := prior.rr
  let mut gone : HashSet Symbol := {}
  let mut result := #[]
  for (a, ids) in rs do
    let real := fun id : Nat => g.rules[id]!.lhs < g.initial
    let ordinary := ids.filter real
    let best := ordinary.foldl (fun n id => max n g.rules[id]!.priority) 0
    let wins := fun id : Nat => g.rules[id]!.priority == best
    let lost := ordinary.filter (fun id => !wins id)
    if !lost.isEmpty then rr := rr.insert (best, ordinary.filter wins, lost)
    let mut keep := ids.filter fun id => !real id || wins id
    if let some level := g.levels[index g.classes a]?.join then
      let shifts := items.filter (fun x => atDot g x == some a)
      if !shifts.isEmpty then
        let assoc := g.assoc[level]!
        let beats := fun id : Nat => (g.prec[id]!).any fun v =>
          v > level || (v == level && assoc == some "Left")
        let beaten := fun id : Nat => (g.prec[id]!).any fun v =>
          v < level || (v == level && assoc == some "Right")
        let dropShift := keep.all beats
        let removed := keep.filter beaten
        if dropShift then gone := gone.insert a
        if dropShift || !removed.isEmpty then
          let dots := shifts.map (fun (i, j) => (i, j + 1))
          let site := (dropShift.toNat, a, dots)
          let participants := if dropShift then keep else removed
          sr := sr.alter site fun old =>
            some (participants.foldl (fun s id => s.insert id) (old.getD {}))
        keep := keep.filter fun id => !beaten id
    let col := index g.classes a
    if gone.contains a then vetoes := ⟨q, col, none⟩ :: vetoes
    if ids.size != keep.size then
      for id in ids do
        unless keep.contains id do vetoes := ⟨q, col, some id⟩ :: vetoes
    if !keep.isEmpty then result := result.push (a, keep)
  let visible := items.filter fun x => !(atDot g x).any gone.contains
  return (visible, result, gone, ⟨vetoes, sr, rr⟩)

/-- Moves and reductions come from closure, including all tokens in each
    completed item's lookahead set. The augmentation has an empty mask. -/
private def expand (g : Info) (q : Nat) (kernel : Kernel) (resolved : Resolutions) :
    Check (Cell × Successors × Resolutions) := do
  let items ← close g kernel
  let mut edges : HashMap Symbol Kernel := {}
  let mut reduce : HashMap Symbol (Array Nat) := {}
  for (dot, mask) in items do
    if let some x := atDot g dot then
      edges := edges.alter x fun old => some ((old.getD #[]).push ((dot.1, dot.2 + 1), mask))
    else
      for bit in [:mask.log2 + 1] do
        if mask.testBit bit then
          reduce := reduce.alter (terminal g.classes bit) fun old =>
            some ((old.getD #[]).push dot.1)
  let (core, reds, gone, next) := resolve g q (items.map Prod.fst) (sorted reduce.toArray) resolved
  let successors := (sorted edges.toArray).filter fun x => !gone.contains x.1
  return (⟨core, #[], #[], reds⟩, successors, next)

/-- The kernel determines closure. Number first visits in terminal then
    nonterminal order so that the indices can be checked directly. -/
private def canonical (g : Info) : Check (Array Cell × Resolutions) := do
  let root := g.heads[g.augmented]!.map (fun i => ((i, 0), 0))
  let mut pending := [root]
  -- A kernel can differ only in high bits of the lookahead masks.
  -- Compare entire masks even for grammars with many terminal classes.
  let mut seen : TreeMap Kernel Nat := {}
  let mut rows : Array Cell := #[]
  let mut edges : Array Successors := #[]
  let mut resolved : Resolutions := {}
  -- A dotted item is either absent or carries a subset of lookaheads.
  -- Each new kernel can enqueue at most one successor per dot.
  let dots := g.rules.foldl (fun n r => n + r.rhs.size + 1) 0
  let bound := 1 + dots * (1 <<< ((g.classes + 3) * dots))
  for _ in [:bound] do
    let k :: more := pending | break
    pending := more
    if seen.contains k then continue
    seen := seen.insert k rows.size
    let (row, successors, next) ← expand g rows.size k resolved
    resolved := next
    rows := rows.push row
    edges := edges.push successors
    for (_, kernel) in successors.reverse do pending := kernel :: pending
  unless pending.isEmpty do throw "incomplete canonical LR graph"
  for i in [:rows.size] do
    let mut shifts := #[]
    let mut gotos := #[]
    for (x, k) in edges[i]! do
      let some dst := seen[k]? | throw "missing LR successor"
      if x.1 == 4 then gotos := gotos.push (x.2, dst)
      else shifts := shifts.push (x, dst)
    rows := rows.modify i fun row => {row with shifts, gotos}
  return (rows, resolved)

/-- The builder shares equal cores only if labelled successors and every
    overlapping reduction list agree. This is separate from the later
    lookahead extension, which is checked on the optimized stack graph. -/
private def joinReductions (a b : Cell) : Option Reductions := do
  let mut red := HashMap.ofList a.reductions.toList
  for (t, ids) in b.reductions do
    if let some old := red[t]? then guard (old == ids)
    else red := red.insert t ids
  return sorted red.toArray

/-- Compare the exact reductions at shifts. Checking only shared reduction
    keys misses a conflict present on one side. -/
def atShifts (a : Cell) :=
  a.reductions.filter fun (t, _) => a.shifts.any (·.1 == t)

def joinRows (a b : Cell) : Option Cell :=
  if a.items == b.items && a.shifts == b.shifts && a.gotos == b.gotos then
    match joinReductions a b with
    | none => none
    | some rs =>
      let c := {a with reductions := rs}
      if atShifts a == atShifts c && atShifts b == atShifts c then some c else none
  else none

/-- Even a mistaken partition cannot authorize overwriting a successor
    or turning a plain shift in either caller into a new conflict. -/
theorem joined_targets {a b c : Cell} (ok : joinRows a b = some c) :
    a.shifts = c.shifts ∧ b.shifts = c.shifts ∧ a.gotos = c.gotos ∧ b.gotos = c.gotos ∧
    atShifts a = atShifts c ∧ atShifts b = atShifts c := by
  unfold joinRows at ok
  split at ok
  · rename_i edges
    split at ok
    · contradiction
    simp only at ok
    split at ok
    · rename_i reductions
      obtain rfl := Option.some.inj ok
      simp only [Bool.and_eq_true, beq_iff_eq] at edges reductions
      exact ⟨rfl, edges.1.2.symm, rfl, edges.2.symm, reductions⟩
    · contradiction
  · contradiction

private def rename (row : Cell) (image : Array Nat) : Cell :=
  {row with
    shifts := row.shifts.map fun (a, q) => (a, image[q]!)
    gotos := row.gotos.map fun (n, q) => (n, image[q]!)}

private def relabel (vs : List Veto) (image : Array Nat) :=
  vs.map fun v => {v with row := image[v.row]!}

private def merge (cells : Array Cell) (vs : List Veto) : Array Cell × List Veto := Id.run do
  let mut vetoes := vs
  let mut classes : HashMap Items (Array Nat) := {}
  for c in cells, i in [:cells.size] do
    classes := classes.alter c.items fun old => some ((old.getD #[]).push i)
  let mut rows := cells
  let mut removed := Array.replicate cells.size false
  for _ in [:cells.size] do
    let mut image := Array.range cells.size
    let mut changed := false
    for (_, ids) in classes do
      for i in ids do
        if removed[i]! then continue
        for j in ids do
          if i >= j || removed[j]! then continue
          let some joined := joinRows rows[i]! rows[j]! | continue
          rows := rows.set! i joined
          image := image.set! j i
          removed := removed.set! j true
          changed := true
    unless changed do break
    rows := rows.map (rename · image)
    vetoes := relabel vetoes image
  let mut result := #[]
  let mut index := #[]
  for row in rows, gone in removed do
    index := index.push result.size
    unless gone do result := result.push row
  return (result.map (rename · index), relabel vetoes index)

def build (p : Policy) (g : Values.Snapshot) (rs : Array BuilderRule) :
    Check (Contexts × List Veto) := do
  let (full, history) ← canonical (← prepare p g rs)
  let (rows, vetoes) := merge full history.vetoes
  return (⟨rows, barriers history⟩, vetoes)

def reconstruct (p : Policy) (g : Values.Snapshot) (rs : Array BuilderRule) :
    Check Contexts :=
  Prod.fst <$> build p g rs

private def difference (expected actual : Contexts) : String := Id.run do
  if expected.cells.size != actual.cells.size then
    return s!"LR state count: expected {expected.cells.size}, found {actual.cells.size}"
  for e in expected.cells, a in actual.cells, i in [:actual.cells.size] do
    if e.items != a.items then return s!"LR items at state {i}"
    if e.shifts != a.shifts then return s!"LR shifts at state {i}"
    if e.gotos != a.gotos then return s!"LR gotos at state {i}"
    if e.reductions != a.reductions then return s!"LR reductions at state {i}"
  return "LR resolved conflicts"

/-- Compare every row of a trial, including those no longer reachable
    after priority pruning. -/
def check (p : Policy) (g : Values.Snapshot) (trial : Trial) : Check Unit :=
  match reconstruct p g trial.rules with
  | .error e => .error e
  | .ok expected => if expected == trial.rows then .ok () else .error (difference expected trial.rows)

theorem check_sound {p : Policy} {g : Values.Snapshot} {trial : Trial}
    (ok : check p g trial = .ok ()) : reconstruct p g trial.rules = .ok trial.rows := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  · simp_all
  · contradiction

def trials (t : Normalization.Trace) : List Trial :=
  t.expanded.toList ++
    (match t.choices with
     | none => []
     | some selection => selection.plain :: selection.trials.toList) ++
    t.prior.toList

private def checkTrials (p : Policy) (g : Values.Snapshot) : List Trial → Check Unit
  | [] => .ok ()
  | x :: xs =>
    match check p g x with
    | .error e => .error e
    | .ok () => checkTrials p g xs

private theorem trials_sound {p : Policy} {g : Values.Snapshot} {xs : List Trial}
    (ok : checkTrials p g xs = .ok ()) :
    ∀ x ∈ xs, reconstruct p g x.rules = .ok x.rows := by
  induction xs with
  | nil =>
    simp
  | cons x xs ih =>
    rw [checkTrials] at ok
    split at ok
    · contradiction
    · rename_i h
      exact List.forall_mem_cons.mpr ⟨check_sound h, ih ok⟩

/-- Inputs retained by the complete file verifier. Collect the declarations,
    all trial tables and the actual final builder rows at one boundary. -/
structure Builder where
  optimized : Bool
  policy : Policy
  trace : Normalization.Trace
  raw : Early.Raw

def Builder.Valid (b : Builder) : Prop :=
  let g := b.trace.source
  g.starts.isEmpty = false ∧
  GrammarEvidence.checkClasses g.ir b.policy.levels b.policy.otherToken = .ok () ∧
  (b.optimized || GrammarEvidence.initialClasses g.ir) = true ∧
  (∀ i ∈ g.starts, GrammarEvidence.Derivable g.ir true i) ∧
  (∀ x ∈ trials b.trace, reconstruct b.policy g x.rules = .ok x.rows) ∧
  reconstruct b.policy g b.raw.rules = .ok (Early.contexts b.raw)

/-- A successful final table cannot excuse a fabricated optional trial or
    an inaccurate conflict barrier before repetition rotation. -/
def assess (b : Builder) : Check (List Veto) :=
  let g := b.trace.source
  if g.starts.isEmpty then .error "missing start"
  else match GrammarEvidence.checkClasses g.ir b.policy.levels b.policy.otherToken with
    | .error e => .error e
    | .ok () =>
      if !(b.optimized || GrammarEvidence.initialClasses g.ir) then .error "invalid initial terminal partition"
      else if GrammarEvidence.productiveStarts g.ir g.starts then
        match checkTrials b.policy g (trials b.trace) with
        | .error e => .error e
        | .ok () =>
          match build b.policy g b.raw.rules with
          | .error e => .error e
          | .ok (rows, vs) =>
            if rows != Early.contexts b.raw then .error (difference rows (Early.contexts b.raw))
            else if b.raw.resolved.isEmpty && !vs.isEmpty then .error "unreported LR veto"
            else .ok vs
      else .error "unproductive start"

def Builder.Sites (b : Builder) (vs : List Veto) : Prop :=
  build b.policy b.trace.source b.raw.rules = .ok (Early.contexts b.raw, vs) ∧
    (b.raw.resolved.isEmpty = true → vs = [])

theorem assess_sound {b : Builder} {vs : List Veto} (ok : assess b = .ok vs) :
    b.Valid ∧ b.Sites vs := by
  simp only [assess] at ok
  split at ok
  · contradiction
  rename_i starts
  split at ok
  · contradiction
  rename_i classes
  split at ok
  · contradiction
  rename_i initial
  split at ok
  · rename_i productive
    split at ok
    · contradiction
    · rename_i trialsOK
      have domain : (b.optimized || GrammarEvidence.initialClasses b.trace.source.ir) = true := by
        cases h : b.optimized
        · simpa [h] using initial
        · simp
      split at ok
      · contradiction
      rename_i rows cuts built
      split at ok
      · contradiction
      rename_i same
      split at ok
      · contradiction
      rename_i report
      cases ok
      have eq : rows = Early.contexts b.raw := by
        simpa using same
      subst rows
      refine ⟨⟨by simpa using starts, classes, domain, GrammarEvidence.starts_sound productive,
        trials_sound trialsOK, ?_⟩, built, ?_⟩
      · unfold reconstruct
        rw [built]
        rfl
      · intro empty
        simpa [empty] using report
  · contradiction

def checkBuilder (b : Builder) : Check Unit := (fun _ => ()) <$> assess b

theorem checkBuilder_sound {b : Builder} (ok : checkBuilder b = .ok ()) : b.Valid := by
  cases h : assess b with
  | error =>
    unfold checkBuilder at ok
    rw [h] at ok
    contradiction
  | ok =>
    exact (assess_sound h).1

end RustyLR.LR
