import RustyLR.DFSTables

/-! Read the keys a query enumerates, including nonterminal membership.
    DFS.decodeProgram uses the logical row boundaries. Here the decoder
    starts with the occupied slots alone. It uses the flat table whenever
    one exists, including when a separate direct interpreter is present. -/
namespace RustyLR.Queries.Layout
open Encoding DFS

structure Image where
  program : Program
  states : Array State
  rules : Array (Nat × Nat)
  deriving DecidableEq

/-- Decode one occupied cell or finish one row per iteration. Dense holes
    require no expansion. Sparse rows index keys with the physical slot. -/
private def group {α : Type} (height stride : Nat) (physical : Option Rows)
    (sparse : Bool) (cells : Array (Nat × α)) : Check (Array (Array (Nat × α))) := do
  let mut rows := #[]
  let mut current := #[]
  let mut i := 0
  for _ in [:height + cells.size] do
    let (base, first, len) ← match physical with
      | some raw =>
        if stride != 0 then pure (rows.size * stride, 0, stride)
        else do
          let some #[base, first, len] := raw.spans[rows.size]? | throw "missing query span"
          pure (base, first, len)
      | none => pure (rows.size * stride, 0, stride)
    if let some (slot, v) := cells[i]? then
      if slot < base then throw "unordered query slots"
      if slot < base + len then
        let key ← if sparse then do
          let some k := physical.bind (fun r => r.keys[slot]?) | throw "missing query key"
          pure k
        else pure (first + (slot - base))
        current := current.push (key, v)
        i := i + 1
        continue
    rows := rows.push current
    current := #[]
  unless rows.size == height && i == cells.size do throw "query row count"
  return rows

def flatGoto (words : Words) : Check (Nat × (Nat × Bool)) := do
  let #[slot, 0, dst, push] := words | throw "invalid query goto"
  return (slot, dst, push != 0)

def directGoto (pair : Nat × Nat) := (pair.1, pair.2 % 32768, decide (pair.2 >= 32768))

private def chains (p : Payload) : Check (Array (Option Chain)) := do
  let mut out := Array.replicate p.source.states.size none
  let mut atStep := 0
  unless p.chains.size % 3 == 0 do throw "truncated query chain"
  for i in [:p.chains.size / 3] do
    let some row := p.chains[3 * i]? | throw "missing chain row"
    let some dst := p.chains[3 * i + 1]? | throw "missing chain target"
    let some len := p.chains[3 * i + 2]? | throw "missing chain length"
    unless out[row]? == some none && atStep + len ≤ p.steps.size do throw "invalid query chain"
    let steps := (p.steps.extract atStep (atStep + len)).map fun w =>
      ((0, w % 32768), decide (w >= 32768))
    out := out.set! row (some (Chain.mk dst steps))
    atStep := atStep + len
  unless atStep == p.steps.size do throw "extra query steps"
  return out

def decode (p : Payload) : Check Image := do
  let height := p.source.states.size
  let (program, gotos) ← match p.flat, p.direct with
    | some f, _ => do
      let cells ← f.terms.cells.mapM fun words => do
        let some slot := words[0]? | throw "missing query slot"
        let some cell := flatPlan f.folds words | throw "invalid query action"
        pure (slot, cell)
      let program ← group height f.stride (some f.terms) f.sparse cells
      let gotos ← group height f.ntStride (some f.gotos) f.sparse (← f.gotos.cells.mapM flatGoto)
      pure (program, gotos)
    | none, some direct => do
      let cells ← direct.actions.mapM fun (slot, word) => do
        let some cell := directPlan direct.folds word | throw "invalid direct query action"
        pure (slot, cell)
      let program ← group height p.width none false cells
      let gotos ← group height p.ntWidth none false (direct.gotos.map directGoto)
      pure (program, gotos)
    | _, _ => throw "missing query table"
  let chain ← chains p
  let states := p.source.states.mapIdx fun i row =>
    let edges := (gotos[i]?.getD #[]).map fun (k, d, push) => Goto.mk k d push #[0, 0, 0]
    {row with gotos := edges, chain := chain[i]?.join}
  return ⟨program, states, p.names.zip p.lengths⟩

def logicalImage (s : Source) (m : Logical) : Image := ⟨reference m, s.states, s.rules⟩

def Image.table (img : Image) (s : Source) :=
  DFS.table {s with states := img.states, rules := img.rules} img.program

-- Enumeration can emit a cell with no reductions directly. A competing
-- shift can be saved as just a state index, with no fold or chain cursor.
def coherent (c : Cell) : Bool :=
  (c.plan.shift || !c.plan.rules.isEmpty) && c.plan.shift == c.edge.isSome &&
    (c.plan.rules.isEmpty || c.edge.all fun e => e.append.isNone && e.target.2 == 0)

-- A virtual start has no saved alternative. It can be removed from
-- the buffer even if the scheduler has kept an exhausted cursor.
def validEntry (terms : Nat) (e : Entry) :=
  coherent e.cell &&
    (e.term < terms + 2 || (e.src == (0, 0) && e.cell.plan.rules.isEmpty)) &&
    e.cell.edge.all (fun edge => edge.target != (0, 0))

def PlainStarts (t : Table) (terms : Nat) : Prop :=
  ∀ q a, terms + 2 ≤ a → (t.lookup q a).plan.rules = []

/-- The physical iterators need no range filter after the virtual start.
    A compressed row can return its single step without scanning gotos. -/
structure Columns (t : Table) (terms nts : Nat) : Prop where
  plain : PlainStarts t terms
  privateStart : ∀ q a, terms + 2 ≤ a → q ≠ (0, 0) → t.lookup q a = {}
  target : ∀ q a edge, (t.lookup q a).edge = some edge → edge.target ≠ (0, 0)
  nonterminal : ∀ q k, (t.goto q k).isSome = true → k < nts

def validRow (nts : Nat) (row : State) :=
  (row.chain.isNone || row.gotos.isEmpty) && row.gotos.all (fun g => g.nt < nts)

def GotoRows (t : Table) (states : Array State) :=
  ∀ q r, states[q]? = some r →
    (r.chain.isSome = true → r.gotos = #[]) ∧
    ∀ k, (t.goto q k).isSome = true ↔ ∃ g ∈ r.gotos, g.nt = k

def verifyRows (p : Payload) (m : Logical) : Check Unit :=
  match decode p with
  | .ok img =>
    if img == logicalImage p.source m &&
        (img.table p.source).entries.all (validEntry p.source.terminals) &&
        img.states.all (validRow p.source.nonterms) then .ok ()
    else .error "invalid query rows, saved shifts or virtual starts"
  | .error e => .error e

def verify (p : Payload) : Check Unit := do
  verifyRows p (← logical p)

private theorem columns {s : Source} {rows : Program}
    (all : ∀ e ∈ (table s rows).entries, validEntry s.terminals e = true)
    (bounds : ∀ row ∈ s.states, validRow s.nonterms row = true) :
    Columns (table s rows) s.terminals s.nonterms := by
  let t := table s rows
  have cell (q a) : (s.terminals + 2 ≤ a →
      (t.lookup q a).plan.rules = [] ∧ (q ≠ (0, 0) → t.lookup q a = {})) ∧
      ∀ edge, (t.lookup q a).edge = some edge → edge.target ≠ (0, 0) := by
    unfold Table.lookup
    split
    · rename_i e hit
      have both := Array.find?_some hit
      simp only [Bool.and_eq_true, beq_iff_eq] at both
      have good := all e (Array.mem_of_find?_eq_some hit)
      simp only [validEntry, Bool.and_eq_true, Bool.or_eq_true, decide_eq_true_eq, beq_iff_eq,
        List.isEmpty_iff, both.1, both.2] at good
      constructor
      · intro bound
        obtain ⟨eq, nil⟩ := good.1.2.resolve_left (Nat.not_lt_of_le bound)
        exact ⟨nil, fun ne => absurd eq ne⟩
      · intro edge found
        simpa [found] using good.2
    · simp
  refine ⟨fun q a h => ((cell q a).1 h).1, fun q a h => ((cell q a).1 h).2,
    fun q a => (cell q a).2, ?_⟩
  intro q k
  simp only [table, Option.bind_eq_bind]
  cases row : s.states[q]? with
  | none =>
    simp
  | some r =>
    cases hit : r.gotos.find? (·.nt == k) with
    | none =>
      simp [hit]
    | some g =>
      intro _
      have allGotos := (Bool.and_eq_true_iff.mp (bounds r (Array.mem_of_getElem? row))).2
      have eq := Array.find?_some hit
      rw [← eq_of_beq eq]
      exact of_decide_eq_true (Array.all_eq_true_iff_forall_mem.mp allGotos g
        (Array.mem_of_find?_eq_some hit))

private theorem gotos {s : Source} {rows : Program}
    (bounds : ∀ row ∈ s.states, validRow s.nonterms row = true) :
    GotoRows (table s rows) s.states := by
  intro q r atRow
  constructor
  · intro chain
    have good := (Bool.and_eq_true_iff.mp (bounds r (Array.mem_of_getElem? atRow))).1
    obtain ⟨c, has⟩ := Option.isSome_iff_exists.mp chain
    simpa [has] using good
  intro k
  simp only [table, Option.bind_eq_bind, atRow]
  cases hit : r.gotos.find? (·.nt == k) with
  | some g =>
    have found := Array.find?_some hit
    exact ⟨fun _ => ⟨g, Array.mem_of_find?_eq_some hit, eq_of_beq found⟩, fun _ => by simp [hit]⟩
  | none =>
    refine ⟨by simp [hit], ?_⟩
    rintro ⟨g, mem, eq⟩
    have no := Array.find?_eq_none.mp hit g mem
    simp [eq] at no

theorem sound {p : Payload} {m : Logical} (checked : verify p = .ok ())
    (logicalOK : logical p = .ok m) :
    decode p = .ok (logicalImage p.source m) ∧
    (∀ e ∈ (table p.source (reference m)).entries, coherent e.cell = true) ∧
    GotoRows (table p.source (reference m)) p.source.states ∧
    Columns (table p.source (reference m)) p.source.terminals p.source.nonterms := by
  simp only [verify, logicalOK, bind, Except.bind, verifyRows] at checked
  cases h : decode p with
  | error e =>
    simp [h] at checked
  | ok img =>
    simp only [h] at checked
    split at checked
    case isFalse =>
      contradiction
    rename_i valid
    simp only [Bool.and_eq_true, beq_iff_eq, Array.all_eq_true_iff_forall_mem] at valid
    obtain ⟨⟨rfl, cells⟩, bounds⟩ := valid
    refine ⟨rfl, ?_, gotos bounds, columns cells bounds⟩
    intro e he
    have good := cells e he
    simp only [validEntry, Bool.and_eq_true] at good
    exact good.1.1

/-- A miss cannot be enumerated as an action. A reduction-free hit is
    always a shift and a saved shift needs only its target state. -/
theorem lookup {t : Table} (ok : ∀ e ∈ t.entries, coherent e.cell = true) (q : Position) (a : Nat) :
    let c := t.lookup q a
    (c ≠ {} ↔ ∃ e ∈ t.entries, e.src = q ∧ e.term = a) ∧
    (c ≠ {} → c.plan.rules = [] → c.plan.shift = true) ∧
    (∀ edge, c.edge = some edge → c.plan.rules ≠ [] → edge.append = none ∧ edge.target.2 = 0) := by
  simp only [Table.lookup]
  split
  · rename_i e hit
    have mem := Array.mem_of_find?_eq_some hit
    have both := Array.find?_some hit
    simp only [Bool.and_eq_true, beq_iff_eq] at both
    have good := ok e mem
    have notEmpty : e.cell ≠ {} := by
      intro empty
      simp [coherent, empty] at good
    refine ⟨⟨fun _ => ⟨e, mem, both⟩, fun _ => notEmpty⟩, ?_, ?_⟩
    · intro _ nil
      simp [coherent, nil] at good
      exact good.1
    · intro edge found ne
      simp [coherent, found, ne] at good
      exact good.2
  · rename_i miss
    simp only [ne_eq, not_true_eq_false, false_implies, reduceCtorEq, true_and,
      implies_true]
    refine ⟨⟨False.elim, ?_⟩, trivial⟩
    rintro ⟨e, mem, src, term⟩
    have no := Array.find?_eq_none.mp miss e mem
    simp [src, term] at no

end RustyLR.Queries.Layout
