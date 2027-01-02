import RustyLR.Progress

/-! Synthesize a candidate for the independent verifier in Progress.lean.
    A reduction replaces some stack edges by one goto. Give that goto
    strictly less weight than the removed edges on every incoming path.
    Lookaheads are independent since a shift shortens the input. -/
namespace RustyLR.DFS.Ranking
open Std

private abbrev Arc := Position × Position
private abbrev Graph := HashMap Position (List Position)

private structure Task where
  src : Position
  lhs : Nat
  len : Nat
  deriving BEq, Hashable

private structure Actions where
  shifts : Array Arc := #[]
  reductions : HashSet Task := {}
  groups : HashMap Nat (Array Task) := {}

/-- An append retains a previous frame, so it creates no new stack edge. -/
private def actions (t : Table) : Actions := Id.run do
  let mut shifts := #[]
  let mut reductions : HashSet Task := {}
  let mut groups : HashMap Nat (Array Task) := {}
  for e in t.entries do
    if let some edge := e.cell.edge then
      if edge.append.isNone then shifts := shifts.push (e.src, edge.target)
    for id in e.cell.plan.rules do
      let some (lhs, n) := t.rule id | continue
      let task : Task := ⟨e.src, lhs, n⟩
      reductions := reductions.insert task
      groups := groups.alter e.term fun prev => some ((prev.getD #[]).push task)
  return ⟨shifts, reductions, groups⟩

/-- Symbolically represent a signed weight as either B - cost or -cost.
    B is chosen after solving. An edge obtainable without consuming input
    needs negative weight because an empty reduction adds such an edge. -/
private structure Price where
  material : Bool := true
  cost : Nat := 0
  deriving Inhabited

private def tighter (p old : Price) : Bool :=
  (old.material && !p.material) || (old.material == p.material && old.cost < p.cost)

/-- Compute the most restrictive path to each exposed base. Two material
    edges already pay for any result once B exceeds the cost of a full RHS.
    For reachability alone every edge has price zero. -/
private def bases (graph : Graph) (task : Task) (price : Arc → Price) :
    HashMap Position Price := Id.run do
  let mut layer : HashMap Position Price := {}
  layer := layer.insert task.src ⟨false, 1⟩
  for _ in [:task.len] do
    let mut next : HashMap Position Price := {}
    for (q, prev) in layer do
      for b in graph.getD q [] do
        let edge := price (b, q)
        if prev.material && edge.material then continue
        let p : Price := ⟨prev.material || edge.material, prev.cost + edge.cost⟩
        if tighter p (next.getD b {}) then next := next.insert b p
    if next.isEmpty then return next
    layer := next
  return layer

private def live (graph : Graph) (q : Position) : Bool :=
  q == (0, 0) || graph.contains q

/-- Saturate from the root. A goto for an unproductive symbol may exist
    under %optimize none even though no reduction can ever push it. -/
private def predecessors (t : Table) (act : Actions) (gotoCount : Nat) : Graph := Id.run do
  let mut graph : Graph := {}
  for _ in [:act.shifts.size + gotoCount + 1] do
    let mut changed := false
    for (b, d) in act.shifts do
      if live graph b && !(graph.getD d []).contains b then
        graph := graph.alter d fun old => some (b :: old.getD [])
        changed := true
    for task in act.reductions do
      unless live graph task.src do continue
      for (b, _) in bases graph task (fun _ => ⟨false, 0⟩) do
        let some dst := t.goto b.1 task.lhs | continue
        let d := (dst, 0)
        unless (graph.getD d []).contains b do
          graph := graph.alter d fun old => some (b :: old.getD [])
          changed := true
    unless changed do break
  return graph

/-- The same finite graph can witness a stack simulation without a
    termination argument on the source. All its pushes and pops are
    checked separately in Alignment. -/
def reachability (t : Table) (gotoCount : Nat) : Ranking :=
  let graph := predecessors t (actions t) gotoCount
  ⟨fun q => graph.getD q [], fun _ _ => 0, fun _ _ _ => 0⟩

private abbrev Prices := HashMap Arc Price

private def relax (t : Table) (graph : Graph) (tasks : Array Task) (gotoCount : Nat) :
    Prices := Id.run do
  let mut prices : Prices := {}
  -- Read only the previous round. A recursive constraint in a bad table
  -- cannot amplify its cost repeatedly within one pass. A tight finite
  -- derivation need not repeat any result edge on the same branch.
  for _ in [:gotoCount + 1] do
    let mut next := prices
    let mut changed := false
    for task in tasks do
      unless live graph task.src do continue
      for (b, p) in bases graph task (prices.getD · {}) do
        let some dst := t.goto b.1 task.lhs | continue
        let arc := (b, (dst, 0))
        if tighter p (next.getD arc {}) then
          next := next.insert arc p
          changed := true
    unless changed do break
    prices := next
  return prices

private structure Solution where
  prices : Prices := {}
  heights : HashMap Position Nat := {}
  reserve : Nat := 0
  deriving Inhabited

/-- Use the longest remaining path of negative edges as a potential.
    Adding height(src) - height(dst) to each edge and height(top) to
    the stack total changes every total by the same bottom potential.
    The verifier uses only natural numbers and checks strict descent anew. -/
private def solve (t : Table) (g : Graph) (tasks : Array Task) (count : Nat) : Solution := Id.run do
  let prices := relax t g tasks count
  let mut heights : HashMap Position Nat := {}
  let mut largest := 0
  let mut negative := #[]
  for ((b, d), price) in prices do
    largest := max largest price.cost
    if !price.material then negative := negative.push (b, d, price.cost)
  for _ in [:negative.size] do
    let mut changed := false
    for (b, d, cost) in negative do
      let h := heights.getD d 0 + cost
      if heights.getD b 0 < h then
        heights := heights.insert b h
        changed := true
    unless changed do break
  let width := tasks.foldl (fun n task => max n task.len) 0
  let reserve := (1 + largest) * (2 + width + negative.size)
  return ⟨prices, heights, reserve⟩

private def Solution.charge (s : Solution) (b d : Position) : Nat :=
  let p := s.prices.getD (b, d) {}
  let base := if p.material then s.reserve else 0
  base + s.heights.getD b 0 - (s.heights.getD d 0 + p.cost)

/-- Bounds limit synthesis only. Even an incomplete candidate must satisfy
    the independent local checks for shifts, appends and reductions. -/
def synthesize (t : Table) (gotoCount : Nat) : Ranking := Id.run do
  let act := actions t
  let graph := predecessors t act gotoCount
  let mut ranks : HashMap Nat Solution := {}
  for (a, tasks) in act.groups do
    ranks := ranks.insert a (solve t graph tasks gotoCount)
  return {
    pred := fun q => graph.getD q []
    top := fun a q => (ranks.getD a {}).heights.getD q 0
    edge := fun a => (ranks.getD a {}).charge
  }

end RustyLR.DFS.Ranking
