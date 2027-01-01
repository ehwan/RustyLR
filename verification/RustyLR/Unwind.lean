import RustyLR.GrammarPath
import RustyLR.PostorderCheck

/-! Rebuild a concrete postorder one checked grammar pass at a time. All
    indices and variant numbers come from the validated production sequence.
    The original word disambiguates terminal quotient representatives. -/
namespace RustyLR.Unwind
open DFS
open GrammarEvidence hiding Trace

structure Rule where
  lhs : Nat
  index : Nat
  arity : Nat

def index (g : Snapshot) : Array Rule := Id.run do
  let mut out := #[]
  for n in g.nts, i in [:g.nts.size] do
    for p in n.rules, j in [:n.rules.size] do
      out := out.push (Rule.mk i j p.rhs.size)
  return out

structure Pass where
  old : Snapshot
  next : Snapshot
  kind : Language.Rewrite
  entry : Option Nat
  catalog : Array (Nat × Language.Rhs)
  offsets : Array Nat
  rules : Array Rule
  image : Array Nat

def prepare (old : Snapshot) (entry : Option Nat) (step : Language.Step) : Pass := Id.run do
  let mut offset := 0
  let mut starts := #[]
  for n in old.nts do
    starts := starts.push offset
    offset := offset + n.rules.size
  let image := old.classes.map fun ids =>
    (ids[0]?.bind (step.snapshot.owners[·]?)).getD step.snapshot.classes.size
  return ⟨old,step.snapshot,step.rewrite,entry,Language.catalog (Language.grammar old),
    starts,index step.snapshot,image⟩

-- In a rotated list, collect the items and separators first. The original
-- right recursion closes with one base reduction followed by all the steps.
structure Rotation where
  base : Nat
  count : Nat

structure Piece where
  sym : Nat
  rev : Trace
  pending : Option Rotation := none

def Piece.close (x : Piece) : Trace :=
  match x.pending with
  | none => x.rev
  | some r => List.replicate r.count (.reduce (r.base+1)) ++ .reduce r.base :: x.rev

def join (args : Array Piece) : Trace :=
  args.foldl (fun acc x => if acc.isEmpty then x.close else x.close ++ acc) []

def Pass.node (p : Pass) (lhs idx : Nat) (args : Array Piece) : Option Piece := do
  let offset ← p.offsets[lhs]?
  let prod ← (← p.old.nts[lhs]?).rules[idx]?
  guard (args.size == prod.rhs.size)
  return ⟨4*lhs, .reduce (offset+idx) :: join args, none⟩

/-- A removed unit always had exactly one production and one child.
    Wrap from the innermost substitution outwards, as helper calls run. -/
def Pass.wrap (p : Pass) (child : Piece) (sym : Nat) : Option Piece := do
  let mut current := sym
  let mut chain := []
  for _ in [:p.old.nts.size] do
    if current % 4 != 0 then break
    let i := current / 4
    let n ← p.next.nts[i]?
    if !n.rules.isEmpty then break
    let #[prod] := (← p.old.nts[i]?).rules | none
    let #[x] := prod.rhs | none
    chain := i :: chain
    current := x.sym
  let mut result := child
  for i in chain do
    result ← p.node i 0 #[result]
  return result

def agrees (s : Snapshot) (prod : Production) (args : Array Piece) : Bool := Id.run do
  if prod.rhs.size != args.size then return false
  for x in prod.rhs, arg in args do
    let sym := arg.sym
    if sym % 4 == 1 then
      if s.owners[sym/4]? != some (x.sym/4) || x.sym % 4 != 1 then return false
    else if sym != x.sym then return false
  return true

/-- Count equal keys before this occurrence. A terminal family with more
    than one representative is required by checkQuotient to have multiplicity
    one for each original production. Unmerged duplicates keep their rank. -/
def Pass.quotient (p : Pass) (r : Rule) (args : Array Piece) : Option Nat := do
  let rules := (← p.next.nts[r.lhs]?).rules
  let target := key (← rules[r.index]?)
  let mut rank := (rules.extract 0 r.index).countP fun q => key q == target
  let original := (← p.old.nts[r.lhs]?).rules
  for q in original, j in [:original.size] do
    if agrees p.old q args && key (project p.image q) == target then
      if rank == 0 then return j
      rank := rank - 1
  none

def Pass.pruned (p : Pass) (r : Rule) : Option Nat := do
  let rules := (← p.next.nts[r.lhs]?).rules
  let target ← rules[r.index]?
  let mut rank := (rules.extract 0 r.index).countP (· == target)
  let original := (← p.old.nts[r.lhs]?).rules
  for q in original, j in [:original.size] do
    if q == target then
      if rank == 0 then return j
      rank := rank - 1
  none

/-- The optional expansion appends the taking variants for each successive
    occurrence. Its local variant number is the little-endian bit mask. -/
def Pass.optional (p : Pass) (r : Rule) (idx : Nat) (args : Array Piece) : Option Piece := do
  if r.lhs == p.old.nts.size then
    guard args.isEmpty
    return ⟨4*r.lhs,[],none⟩
  let n ← p.old.nts[r.lhs]?
  let mut slot := r.index
  for prod in n.rules, j in [:n.rules.size] do
    let expand := n.pattern != some "Optional" && Normalization.maySplit prod (4*idx)
    let count := if expand then prod.rhs.countP (·.sym == 4*idx) else 0
    let variants := 2^count
    if slot >= variants then
      slot := slot - variants
      continue
    if count == 0 then return ← p.node r.lhs j args
    let mut cursor := 0
    let mut oldArgs := #[]
    for x in prod.rhs do
      if x.sym != 4*idx then
        oldArgs := oldArgs.push (← args[cursor]?)
        cursor := cursor + 1
      else
        if slot % 2 == 0 then
          oldArgs := oldArgs.push (← p.node idx 1 #[])
        else
          if p.next.nts.size > p.old.nts.size then
            guard ((← args[cursor]?).sym == 4*p.old.nts.size)
            cursor := cursor + 1
          oldArgs := oldArgs.push (← p.node idx 0 #[← args[cursor]?])
          cursor := cursor + 1
        slot := slot / 2
    guard (cursor == args.size)
    return ← p.node r.lhs j oldArgs
  none

def Pass.markers (p : Pass) (r : Rule) (initial : Nat) (args : Array Piece) : Option Piece := do
  let marker := fun sym : Nat => sym % 4 == 0 && sym / 4 >= initial
  if r.lhs >= initial then
    guard args.isEmpty
    return ⟨4*r.lhs,[],none⟩
  let plain := args.filter fun x => !marker x.sym
  let prod ← (← p.old.nts[r.lhs]?).rules[r.index]?
  let mut oldArgs := #[]
  let mut cursor := 0
  for x in prod.rhs do
    if marker x.sym then
      oldArgs := oldArgs.push (← p.node (x.sym/4) 0 #[])
    else
      oldArgs := oldArgs.push (← plain[cursor]?)
      cursor := cursor + 1
  guard (cursor == plain.size)
  p.node r.lhs r.index oldArgs

def Pass.reduce (p : Pass) (r : Rule) (args : Array Piece) : Option Piece := do
  match p.kind with
  | .prune => p.node r.lhs (← p.pruned r) args
  | .quotient => p.node r.lhs (← p.quotient r args) args
  | .units =>
    let prod ← (← p.old.nts[r.lhs]?).rules[r.index]?
    let mut oldArgs := #[]
    for arg in args, item in prod.rhs do
      oldArgs := oldArgs.push (← p.wrap arg item.sym)
    p.node r.lhs r.index oldArgs
  | .optional idx => p.optional r idx args
  | .markers initial => p.markers r initial args
  | .rotation =>
    if (← p.old.nts[r.lhs]?).pattern == (← p.next.nts[r.lhs]?).pattern then
      return ← p.node r.lhs r.index args
    let base ← p.offsets[r.lhs]?
    if r.index == 0 then return ⟨4*r.lhs,join args,some ⟨base,0⟩⟩
    let prior ← args[0]?
    let pending ← prior.pending
    guard (pending.base == base && r.index == 1)
    return ⟨4*r.lhs,join (args.extract 1 args.size) ++ prior.rev,some ⟨base,pending.count+1⟩⟩
  | .same | .compact => none -- these two preserve global rule indices

def Pass.restore (p : Pass) (word : List Nat) (log : Trace) : Option Trace := do
  match p.kind with
  | .same | .compact => return log
  | _ => pure ()
  let mut input := word
  let mut stack : Array Piece := #[]
  for move in log do
    match move with
    | .shift =>
      let a :: rest := input | none
      stack := stack.push ⟨4*a+1,[.shift],none⟩
      input := rest
    | .reduce k =>
      let r ← p.rules[k]?
      guard (r.arity ≤ stack.size)
      let pos := stack.size - r.arity
      let node ← p.reduce r (stack.extract pos stack.size)
      stack := (stack.shrink pos).push node
  guard (input.isEmpty && stack.size == 1)
  return (← stack[0]?).close.reverse

def schedule (source : Values.Snapshot) (start : Nat) (steps : List Language.Step) : List Pass := Id.run do
  let mut passes := []
  let mut prev := source.ir
  let mut entry := source.starts[start]?
  for step in steps do
    passes := prepare prev entry step :: passes
    prev := step.snapshot
    entry := step.output.starts[start]?
  return passes

def restore (passes : List Pass) (word : List Nat) (fuel : Nat) (log : Trace) :
    Except String Trace := do
  let mut body := log.tail.dropLast
  let tokens := Handles.spelled word
  for pass in passes do
    let some restored := pass.restore word body | throw "cannot restore a production occurrence"
    if restored.length > fuel then throw "source tree step limit reached"
    let some start := pass.entry | throw "missing earlier start symbol"
    unless PostorderCheck.run pass.catalog start restored tokens [] do
      throw "restored postorder does not match the preceding grammar"
    body := restored
  return body

end RustyLR.Unwind
