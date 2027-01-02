import RustyLR.Contexts
import Std.Data.HashSet

/-! Peel sinks from a directed graph and prove that a successful peel
    excludes infinite paths. Apply the test to pushes and replacements
    that may repeat without consuming input. -/
namespace RustyLR.Normalization
open GrammarEvidence
open Encoding (Symbol)

-- A possible reduction at a fixed stack base and lookahead. The first
-- RHS edge can be an existing nonterminal. All later ones must be built
-- without consuming a token.
private abbrev Edge := Nat × Nat × Symbol
private structure Reduction where
  target : Edge
  dst : Nat
  path : Array Edge
  deriving Inhabited

section
variable {α : Type} [BEq α] [Hashable α]

private def pruneSinks (edges : Array (α × α)) : Array (α × α) :=
  let sources := Std.HashSet.ofList (edges.map Prod.fst).toList
  edges.filter (sources.contains ·.2)

private def peel : Nat → Array (α × α) → Bool
  | 0, edges => !edges.isEmpty
  | fuel + 1, edges =>
    if edges.isEmpty then false else
    let next := pruneSinks edges
    if next.size == edges.size then true else peel fuel next

def cyclic (edges : Array (α × α)) : Bool := peel edges.size edges

/-- Every edge of an infinite path survives a peeling round, since its
    destination is the source of the next edge. This covers both the
    replacement and the growth graphs, conditional on their construction. -/
theorem no_infinite_path [LawfulBEq α] (edges : Array (α × α))
    (ok : cyclic edges = false) (walk : Nat → α) :
    ¬ ∀ i, (walk i, walk (i + 1)) ∈ edges := by
  intro path
  unfold cyclic at ok
  generalize edges.size = fuel at ok
  induction fuel generalizing edges with
  | zero =>
    have ne : edges.isEmpty = false := by
      simp [Array.isEmpty, Nat.ne_of_gt (Array.size_pos_of_mem (path 0))]
    simp [peel, ne] at ok
  | succ fuel ih =>
    have ne : edges.isEmpty = false := by
      simp [Array.isEmpty, Nat.ne_of_gt (Array.size_pos_of_mem (path 0))]
    simp only [peel, ne, Bool.false_eq_true, ↓reduceIte] at ok
    split at ok
    · contradiction
    refine ih (pruneSinks edges) ?_ ok
    intro i
    refine Array.mem_filter.mpr ⟨path i, ?_⟩
    have h : walk (i + 1) ∈ edges.map Prod.fst :=
      Array.mem_map.mpr ⟨_, path (i + 1), rfl⟩
    simpa [Std.HashSet.contains_iff_mem, Std.HashSet.mem_ofList] using h
end


/-- Compute empty derivations from the least fixed point of reductions that
    really survived resolution. Detect both repeated replacement of the top
    nonterminal and unbounded growth at the same input position. -/
def hasCycle (g : Snapshot) (ctx : Contexts) : Bool := Id.run do
  let rules := productions g
  let nullable := derivable g false
  let productive := derivable g true
  let mut steps : Array Reduction := #[]
  for (lhs, p) in rules, id in [:rules.size] do
    if !p.rhs.all (fun x => x.sym % 4 == 0) then continue
    if let some x := p.rhs[0]? then
      if !productive[x.sym/4]! then continue
    if !(p.rhs.extract 1 p.rhs.size).all (fun x => nullable[x.sym/4]!) then continue
    for row in ctx.cells, base in [:ctx.cells.size] do
      let some dst := row.goto lhs | continue
      let mut q := base
      let mut path := #[]
      for x in p.rhs do
        let n := x.sym / 4
        let some j := ctx.cells[q]!.goto n | break
        path := path.push (q, n)
        q := j
      if path.size != p.rhs.size then continue
      for (t, ids) in ctx.cells[q]!.reductions do
        if ids.contains id then
          steps := steps.push ⟨(base, lhs, t), dst, path.map fun (a, b) => (a, b, t)⟩
  let mut empty : Std.HashSet Edge := {}
  for _ in [:steps.size] do
    let before := empty.size
    for step in steps do
      if step.path.all empty.contains then empty := empty.insert step.target
    if empty.size == before then break
  let mut pushes := #[]
  let mut replacements := #[]
  for step in steps do
    let (q, _, t) := step.target
    if empty.contains step.target then pushes := pushes.push ((q, t), (step.dst, t))
    if let some src := step.path[0]? then
      if (step.path.extract 1 step.path.size).all empty.contains then
        replacements := replacements.push (src, step.target)
  return cyclic pushes || cyclic replacements

end RustyLR.Normalization
