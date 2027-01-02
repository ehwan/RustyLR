import RustyLR.Origins
import RustyLR.PostorderCheck

/-! Rebuild a concrete postorder one checked grammar pass at a time. All
    indices and variant numbers come from the validated production sequence.
    The original word disambiguates terminal quotient representatives. -/
namespace RustyLR.Unwind
open DFS
open GrammarEvidence hiding Trace

open Origins

structure Pass extends Stage where
  entry : Option Nat
  catalog : Array (Nat × Language.Rhs)

def makePass (start : Nat) (p : Stage) : Pass :=
  ⟨p, p.starts[start]?, Language.catalog (Language.grammar p.old)⟩

-- In a rotated list, collect the items and separators first. The original
-- right recursion closes with one base reduction followed by all the steps.
structure Rotation where
  base : Nat
  count : Nat

-- Concatenating traces at each parent repeatedly copied right-recursive
-- children. Store reversed fragments and visit each node once per pass.
inductive Log where
  | chunk (moves : Trace)
  | cat (left right : Log)

def Log.append (a b : Log) : Log :=
  match a, b with
  | .chunk [], _ => b
  | _, .chunk [] => a
  | _, _ => .cat a b

private noncomputable def weight : List Log → Nat
  | [] => 0
  | x :: xs => sizeOf x + weight xs

-- Start with a single reversed log. An explicit work list also handles
-- left- and right-deep trees without recursion on the native call stack.
def flatten : List Log → Trace → Trace
  | [], acc => acc
  | .chunk ms :: rest, acc => flatten rest (ms.reverseAux acc)
  | .cat l r :: rest, acc => flatten (l :: r :: rest) acc
termination_by work _ => weight work
decreasing_by
  all_goals simp [weight, Log.chunk.sizeOf_spec, Log.cat.sizeOf_spec]
  all_goals omega

def Log.moves : Log → Trace
  | .chunk ms => ms
  | .cat l r => l.moves ++ r.moves

theorem flatten_spec (work : List Log) (acc : Trace) :
    flatten work acc = (work.flatMap Log.moves).reverse ++ acc := by
  induction work, acc using flatten.induct
  all_goals simp_all [flatten, Log.moves]

structure Piece where
  sym : Nat
  rev : Log
  pending : Option Rotation := none

def Piece.close (x : Piece) : Log :=
  match x.pending with
  | none => x.rev
  | some r =>
    .cat (.chunk (List.replicate r.count (.reduce (r.base + 1)) ++ [.reduce r.base])) x.rev

def join (args : Array Piece) : Log :=
  args.foldl (fun acc x => x.close.append acc) (.chunk [])

theorem Log.append_moves (l r : Log) : (l.append r).moves = l.moves ++ r.moves := by
  unfold Log.append
  split
  all_goals simp [Log.moves]

theorem close_moves (x : Piece) : x.close.moves = (match x.pending with
    | none => []
    | some r => List.replicate r.count (.reduce (r.base + 1)) ++ [.reduce r.base]) ++ x.rev.moves := by
  unfold Piece.close
  cases x.pending
  all_goals simp [Log.moves]

private theorem join_acc (xs : List Piece) (acc : Log) :
    (xs.foldl (fun t x => x.close.append t) acc).moves =
      xs.reverse.flatMap (fun x => x.close.moves) ++ acc.moves := by
  induction xs generalizing acc
  all_goals simp_all [Log.append_moves]

theorem join_moves (args : Array Piece) :
    (join args).moves = args.toList.reverse.flatMap (fun x => x.close.moves) := by
  simpa [join, Log.moves] using join_acc args.toList (.chunk [])

def Pass.node (p : Pass) (lhs idx : Nat) (args : Array Piece) : Option Piece := do
  let offset ← p.bases[lhs]?
  let prod ← (← p.old.nts[lhs]?).rules[idx]?
  guard (args.size == prod.rhs.size)
  return ⟨4 * lhs, .cat (.chunk [.reduce (offset + idx)]) (join args), none⟩

theorem Pass.node_id {p : Pass} {lhs j : Nat} {args : Array Piece} {x : Piece}
    (ok : p.toStage.check = true) (made : p.node lhs j args = some x) :
    ∃ (q : Production) (id : Nat), (Normalization.productions p.old)[id]? = some (lhs, q) ∧
      (p.old.nts[lhs]?.bind (·.rules[j]?)) = some q ∧ args.size = q.rhs.size ∧
      x.rev.moves = .reduce id :: (join args).moves := by
  have ids := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ok).1).2
  simp only [node, bind, Option.bind_eq_some_iff] at made
  obtain ⟨base, start, n, row, q, slot, h, guarded, eq⟩ := made
  simp at guarded eq
  subst x
  refine ⟨q, base + j, id_of_address ids row slot start, ?_, ?_, rfl⟩
  · simp [row, slot]
  · by_cases eq : args.size = q.rhs.size
    all_goals simp_all [guard]

/-- A removed unit always had exactly one production and one child.
    Wrap from the innermost substitution outwards, as helper calls run. -/
def Pass.wrap (p : Pass) (child : Piece) (sym : Nat) : Option Piece := do
  let (_, chain) ← p.chain sym
  let mut result := child
  for i in chain do
    result ← p.node i 0 #[result]
  return result

def spelling (s : Snapshot) (args : Array Piece) :=
  args.map fun arg =>
    if arg.sym % 4 == 1 then 4 * (s.owners[arg.sym/4]?.getD s.classes.size) + 1 else arg.sym

def agrees (s : Snapshot) (prod : Production) (args : Array Piece) : Bool :=
  args.all (fun arg => arg.sym % 4 != 1 || arg.sym/4 < s.owners.size) &&
  prod.rhs.map Item.sym == spelling s args

theorem quotient_unique {s : Snapshot} {args : Array Piece} {rs ns : Array Production}
    {i j k : Nat} {a b : Production} {f : Array Nat} (ha : rs[j]? = some a) (hb : rs[k]? = some b)
    (xa : aligned rs ns (some f) i j = true) (xb : aligned rs ns (some f) i k = true)
    (ua : agrees s a args = true) (ub : agrees s b args = true) : j = k := by
  cases hq : ns[i]?
  all_goals simp [aligned, ha, hb, hq] at xa xb
  have syms := (eq_of_beq (Bool.and_eq_true_iff.mp ua).2).trans
    (eq_of_beq (Bool.and_eq_true_iff.mp ub).2).symm
  exact rank_injective (f := key) ha hb (preimage_key (xa.1.trans xb.1.symm) syms)
    (xa.2.trans xb.2.symm)

/-- The token identities select a member of the statically checked
    family. No path can choose another duplicate of the same production. -/
def Pass.quotientChoice (p : Pass) (r : Rule) (args : Array Piece) : Option Nat :=
  (p.family r.lhs r.index).toList.find? fun j =>
    ((p.old.nts[r.lhs]?).bind (·.rules[j]?)).any (fun q => agrees p.old q args)

/-- The optional expansion appends the taking variants for each successive
    occurrence. Its local variant number is the little-endian bit mask. -/
def Pass.optional (p : Pass) (r : Rule) (idx : Nat) (args : Array Piece) : Option Piece := do
  if r.lhs == p.old.nts.size then
    guard args.isEmpty
    return ⟨4 * r.lhs, .chunk [], none⟩
  let n ← p.old.nts[r.lhs]?
  let (j, take) ← p.variant r
  let prod ← n.rules[j]?
  let some bits := take | return ← p.node r.lhs j args
  let mut k := 0
  let mut cursor := 0
  let mut oldArgs := #[]
  for x in prod.rhs do
    if x.sym != 4 * idx then
      oldArgs := oldArgs.push (← args[cursor]?)
      cursor := cursor + 1
    else
      if !presentAt bits k then
        oldArgs := oldArgs.push (← p.node idx 1 #[])
      else
        if p.next.nts.size > p.old.nts.size then
          guard ((← args[cursor]?).sym == 4 * p.old.nts.size)
          cursor := cursor + 1
        oldArgs := oldArgs.push (← p.node idx 0 #[← args[cursor]?])
        cursor := cursor + 1
      k := k + 1
  guard (cursor == args.size)
  return ← p.node r.lhs j oldArgs

def Pass.markers (p : Pass) (r : Rule) (initial : Nat) (args : Array Piece) : Option Piece := do
  let marker := fun sym : Nat => sym % 4 == 0 && sym / 4 >= initial
  if r.lhs >= initial then
    guard args.isEmpty
    return ⟨4 * r.lhs, .chunk [], none⟩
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
  | .prune => p.node r.lhs (← p.pruned r.lhs r.index) args
  | .quotient => p.node r.lhs (← p.quotientChoice r args) args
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
    let base ← p.bases[r.lhs]?
    if r.index == 0 then return ⟨4 * r.lhs, join args, some ⟨base, 0⟩⟩
    let prior ← args[0]?
    let pending ← prior.pending
    guard (pending.base == base && r.index == 1)
    return ⟨4 * r.lhs, (join (args.extract 1 args.size)).append prior.rev, some ⟨base, pending.count + 1⟩⟩
  | .same | .compact => none -- these two preserve global rule indices

-- State the result at a concrete reduction independently of the table
-- lookup used by reduce. In particular two equal alternatives cannot swap
-- their source IDs and still satisfy these postconditions.
theorem Pass.pruned_node {p : Pass} {r : Rule} {n : Nonterminal} {args : Array Piece} {x : Piece}
    (checked : p.toStage.check = true) (prune : p.kind = .prune)
    (row : p.next.nts[r.lhs]? = some n) (bound : r.index < n.rules.size)
    (made : p.reduce r args = some x) :
    ∃ a j u v, p.old.nts[r.lhs]? = some a ∧ a.rules[j]? = some u ∧
      n.rules[r.index]? = some v ∧ (u == v) = true ∧
      rank a.rules id j u = rank n.rules id r.index v ∧ p.node r.lhs j args = some x := by
  replace checked := Stage.mapped checked
  simp only [Stage.mapping, prune] at checked
  obtain ⟨a, j, u, v, ha, slot, hu, hv, eq, same⟩ := pruned_sound checked row bound
  exact ⟨a, j, u, v, ha, hu, hv, eq, same, by simpa [reduce, prune, slot] using made⟩

theorem Pass.quotient_node {p : Pass} {r : Rule} {n : Nonterminal} {args : Array Piece} {x : Piece}
    (checked : p.toStage.check = true) (merge : p.kind = .quotient)
    (row : p.next.nts[r.lhs]? = some n) (bound : r.index < n.rules.size)
    (made : p.reduce r args = some x) :
    ∃ a j q, p.old.nts[r.lhs]? = some a ∧ a.rules[j]? = some q ∧ agrees p.old q args = true ∧
      aligned a.rules n.rules (some p.image) r.index j = true ∧
      p.node r.lhs j args = some x := by
  replace checked := Stage.mapped checked
  simp only [Stage.mapping, merge] at checked
  obtain ⟨a, ha, _, all⟩ := quotient_sound checked row
  simp only [reduce, merge, bind, Option.bind_eq_some_iff] at made
  obtain ⟨j, found, node⟩ := made
  have hit := List.find?_some found
  rw [ha] at hit
  cases hq : a.rules[j]?
  all_goals simp [hq] at hit
  exact ⟨a, j, _, ha, by assumption, hit, (all r.index bound).2 j (List.mem_of_find?_eq_some found), node⟩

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
      stack := stack.push ⟨4 * a + 1, .chunk [.shift], none⟩
      input := rest
    | .reduce k =>
      let r ← p.rules[k]?
      guard (r.arity ≤ stack.size)
      let pos := stack.size - r.arity
      let node ← p.reduce r (stack.extract pos stack.size)
      stack := (stack.shrink pos).push node
  guard (input.isEmpty && stack.size == 1)
  return flatten [(← stack[0]?).close] []

def schedule (source : Values.Snapshot) (start : Nat) (steps : List Language.Step) : List Pass :=
  (stages source steps).map (makePass start)

theorem schedule_checked {source : Values.Snapshot} {steps : List Language.Step}
    (valid : Valid source steps) (start : Nat) :
    ∀ p ∈ schedule source start steps, p.toStage.check = true := by
  intro p mem
  obtain ⟨q, h, rfl⟩ := List.mem_map.mp mem
  exact valid q h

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
