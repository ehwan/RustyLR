import RustyLR.OrderedPaths
import RustyLR.Uniqueness

/-! Synthesize a finite relation, then check it independently against
    both translations. A missed pair, a limit or a rejected candidate
    can only prevent a proof. No input or execution report is consumed. -/
namespace RustyLR.OrderedGraph
open DFS Generator

abbrev Families := Array (List Tag)

/-- Walk checked catalogs in generation order. Unit elimination removes
    only wrappers. Compaction removes empty rows and therefore keeps
    global production indices. Fresh markers start at local slot zero. -/
def advance (fs : Families) (p : Origins.Stage) : Families :=
  match p.kind with
  | .compact | .same | .rotation => fs
  | kind => p.rules.map fun r =>
    let atOld := fun j => (p.bases[r.lhs]?.bind fun base => fs[base + j]?).getD []
    match kind with
    | .prune | .quotient => (p.family r.lhs r.index).toList.flatMap atOld
    | .optional _ =>
      match p.variant r with
      | some (j, some mask) => (atOld j).map fun (i, ms) => (i, mask :: ms)
      | some (j, none) => atOld j
      | none => if r.lhs == p.old.nts.size && r.index == 0 then [(0, [])] else []
    | .markers initial => if r.lhs >= initial then [(r.index, [])] else atOld r.index
    | _ => atOld r.index

def families (a : Emission) : Families :=
  let first := (Origins.index a.original.ir).map fun r => [(r.index, [])]
  (Origins.stages a.original a.transformations).reverse.foldl advance first

/-- Canonicalize a terminal quotient to its least original ordinal.
    Use both catalogs so a concrete alternative and its merged family
    carry the same label. The action check also requires actual overlap. -/
private def representatives (a : Emission) (fs : Families) :
    Std.HashMap Label Nat := Id.run do
  let mut out := {}
  for r in Origins.index a.grammar.ir, f in fs do
    let some n := a.grammar.ir.nts[r.lhs]? | continue
    let some t := f.head? | continue
    let k := f.foldl (fun i j => min i j.1) t.1
    for j in f do
      out := out.insert (n.name, j) k
  return out

private def descriptors (a b : Emission) (fs gs : Families) : Side :=
  let nts := a.grammar.ir.nts
  let names := Std.HashSet.ofList (b.grammar.ir.nts.map (·.name)).toList
  let other := representatives b gs
  let ids := Origins.index a.grammar.ir
  let hidden := ids.map fun r =>
    (nts[r.lhs]?).any fun nt =>
      r.arity == 1 && nt.rules.size == 1 && !names.contains nt.name
  let labels := ids.mapIdx fun i r => do
    guard (!(hidden[i]?.getD false))
    let nt ← nts[r.lhs]?
    let f ← fs[i]?
    let t ← f.head?
    let k := f.foldl (fun j x => min j (min x.1 (other.getD (nt.name, x) x.1))) t.1
    return (nt.name, k, t.2)
  ⟨control a.payload.source a.builder.raw.states, fun i => labels[i]?.join,
    fun i => hidden[i]?.getD false, fun i => fs[i]?.getD []⟩

def side (a b : Emission) := descriptors a b (families a) (families b)

def alphabet (a b : Emission) : List Pair :=
  let x := a.payload.source.terminals
  let y := b.payload.source.terminals
  let tokens := (List.range a.original.ir.owners.size).map fun i =>
    (Handles.classify a.grammar i, Handles.classify b.grammar i)
  let starts := (List.range a.original.starts.size).map fun i => (x + 2 + i, y + 2 + i)
  ((x + 1, y + 1) :: (starts ++ tokens)).eraseDups

def comparison (a b : Emission) : Model :=
  let ids := (List.range a.grammar.ir.nts.size).filterMap fun i => do
    let n ← a.grammar.ir.nts[i]?
    let j ← b.grammar.ir.nts.findIdx? (·.name == n.name)
    return (i, j)
  let xs := families a
  let ys := families b
  ⟨descriptors a b xs ys, descriptors b a ys xs, alphabet a b, ids⟩

theorem inputs {a b : Emission} {i : Nat} {xs : List Nat} (start : i < a.original.starts.size)
    (valid : Handles.ValidTokens a.original xs) :
    Inputs (comparison a b) (Handles.framed a.grammar a.payload.source i xs).input
      (Handles.framed b.grammar b.payload.source i xs).input := by
  apply Inputs.cons
  · simp only [comparison, alphabet, List.mem_eraseDups, List.mem_cons, List.mem_append]
    exact .inr (.inl (List.mem_map.mpr ⟨i, List.mem_range.mpr start, rfl⟩))
  induction xs with
  | nil =>
    exact .cons (by simp [comparison, alphabet]) .endOfInput
  | cons x xs ih =>
    apply Inputs.cons
    · simp only [comparison, alphabet, List.mem_eraseDups, List.mem_cons, List.mem_append]
      exact .inr (.inr (List.mem_map.mpr ⟨x, List.mem_range.mpr (valid x List.mem_cons_self), rfl⟩))
    · exact ih fun y hy => valid y (List.mem_cons_of_mem x hy)

private def Model.successors (m : Model) (e : Edge) : List Edge := Id.run do
  let (q, b) := e
  let mut out := []
  for (u, v) in m.symbols do
    if let some x := m.left.machine.goto q.1 u then
      if let some y := m.right.machine.goto q.2 v then
        out := ((x, y), q) :: out
  for (u, v) in m.alphabet do
    let xs := m.left.options q.1 u
    let ys := m.right.options q.2 v
    if let some i := m.left.silent xs then
      if let some x := m.left.skip b.1 i then
        out := ((x, q.2), b) :: out
    else if let some i := m.right.silent ys then
      if let some y := m.right.skip b.2 i then
        out := ((q.1, y), b) :: out
    else if let some x := m.left.target q.1 u then
      if let some y := m.right.target q.2 v then
        out := ((x, y), q) :: out
  return out

/-- The proposer is not part of verification. Limit the number of
    distinct edges to avoid constructing a large Cartesian product. -/
def Model.propose (m : Model) (limit : Nat := 100000) : Option Graph := Id.run do
  let mut known : Graph := { (root, root) }
  let mut todo := [(root, root)]
  for _ in [:limit] do
    let e :: es := todo | break
    todo := es
    for f in m.successors e do
      unless known.contains f do
        if known.size >= limit then return none
        known := known.insert f
        todo := f :: todo
  return if todo.isEmpty then some known else none

def distinct (a : Emission) : Bool :=
  let names := a.grammar.ir.nts.map (·.name)
  (Std.HashSet.ofList names.toList).size == names.size

def compatible (a b : Emission) : Bool :=
  decide (a.original = b.original) && a.declared == b.declared &&
    a.classifier.ranges == b.classifier.ranges

def Compatible (a b : Emission) : Prop :=
  a.original = b.original ∧ a.declared = b.declared ∧ a.classifier.ranges = b.classifier.ranges

theorem compatible_sound {a b : Emission} (h : compatible a b = true) : Compatible a b := by
  simpa [compatible, Compatible, and_assoc] using h

end RustyLR.OrderedGraph
