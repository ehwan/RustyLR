import RustyLR.Values
import RustyLR.Encoding

/-! Observations used before the table optimizer. Builder rows have no payload
   flags, folds or chains yet. Each trial retains its actual production list. -/
namespace RustyLR.Normalization
open GrammarEvidence Lean
open Encoding (Symbol)

abbrev Items := Array (Nat × Nat)
abbrev Resolved := Array (Array Nat × Array Nat)
abbrev Rules := Array (Nat × Production)

def productions (s : Snapshot) : Rules :=
  (s.nts.mapIdx fun i n => n.rules.map (i, ·)).flatten

structure Cell where
  items : Items
  shifts : Array (Symbol × Nat)
  gotos : Array (Nat × Nat)
  reductions : Array (Encoding.Symbol × Array Nat)
  deriving FromJson, ToJson, BEq, ReflBEq, LawfulBEq, Inhabited

structure Contexts where
  cells : Array Cell
  resolved : Resolved
  deriving FromJson, ToJson, BEq, ReflBEq, LawfulBEq, Inhabited

structure BuilderRule where
  lhs : Nat
  rhs : Array Symbol
  prec : String
  priority : Nat
  order : Option String
  deriving FromJson, ToJson, BEq, ReflBEq, LawfulBEq, Inhabited

def tagged (i : Nat) : Symbol :=
  match i % 4 with
  | 0 => (4, i/4)
  | 1 => (0, i/4)
  | 2 => if i == 2 then (1, 0) else (3, i/4 - 1)
  | _ => (2, 0)

def builderRule (r : Nat × Production) : BuilderRule :=
  ⟨r.1, r.2.rhs.map (tagged ·.sym), r.2.prec.getD "None", r.2.dprec.getD 0, r.2.order⟩

/-- IDs in resolved conflicts can disappear from the final item set. -/
def barriers (rules : Rules) (count : Nat) (ctx : Contexts) : Except String (Array Bool) := do
  if ctx.cells.isEmpty then throw "missing LR contexts"
  let mut blocked := Array.replicate count false
  for (as, bs) in ctx.resolved do
    for id in as ++ bs do
      let some (n, _) := rules[id]? | throw "invalid resolution"
      blocked := blocked.set! n true
  for c in ctx.cells do
    let conflict := c.reductions.any fun (t, rs) => rs.size > 1 || c.shifts.any (·.1 == t)
    let recovery := c.shifts.any (·.1 == (1, 0)) || c.reductions.any (·.1 == (1, 0))
    for (_, j) in c.shifts do
      if j >= ctx.cells.size then throw "invalid shift destination"
    for (n, j) in c.gotos do
      if n >= count || j >= ctx.cells.size then throw "invalid goto"
    for (id, dot) in c.items do
      let some (n, p) := rules[id]? | throw "unknown LR item"
      if dot > p.rhs.size then throw "invalid dot"
      if conflict || (recovery && dot > 0) then blocked := blocked.set! n true
    for (_, rs) in c.reductions do
      if rs.isEmpty then throw "empty LR action"
      for id in rs do
        let some (lhs, p) := rules[id]? | throw "unknown reduction"
        unless c.items.contains (id, p.rhs.size) do throw "missing completed item"
        if p.rhs.isEmpty && !c.gotos.any (·.1 == lhs) then throw "missing empty goto"
  return blocked

def Cell.shift (c : Cell) (t : Symbol) : Option Nat :=
  (c.shifts.find? (·.1 == t)).map Prod.snd

def Cell.goto (c : Cell) (n : Nat) : Option Nat :=
  (c.gotos.find? (·.1 == n)).map Prod.snd

def Cell.reduces (c : Cell) (t : Symbol) (id : Nat) : Bool :=
  c.reductions.any fun (u, ids) => t == u && ids.contains id

def Cell.accepts (c : Cell) (t : Symbol) : Bool :=
  (c.shift t).isSome || c.reductions.any (·.1 == t)

abbrev First := Array (Array Symbol)

/-- Caller lookahead propagates only through an entirely nullable suffix. -/
def following (fs : First) (nullable : Array Bool) (rhs : Array Item)
    (start : Nat) (lookahead : Option Symbol) : Array Symbol := Id.run do
  let mut out := #[]
  for i in [start:rhs.size] do
    let x := rhs[i]!.sym
    if x % 4 != 0 then return out.push (tagged x)
    for t in fs[x/4]! do
      if !out.contains t then out := out.push t
    if !nullable[x/4]! then return out
  if let some t := lookahead then out := out.push t
  return out

def firsts (count : Nat) (rs : Rules) (nullable : Array Bool) : First := Id.run do
  let mut fs : First := Array.replicate count #[]
  for _ in [:count] do
    let mut changed := false
    for (n, p) in rs do
      for t in following fs nullable p.rhs 0 none do
        if !fs[n]!.contains t then
          fs := fs.modify n (·.push t)
          changed := true
    if !changed then break
  return fs

/-- A nullable prefix inside a consuming item is allowed. An item that
    can re-enter this decision before its first shift is not. -/
def canTake (g : Snapshot) (opt sym : Nat) : Bool := Id.run do
  if sym % 4 != 0 then return sym % 4 == 1
  let nullable := derivable g false
  if nullable[sym/4]! then return false
  let mut active := (Array.replicate g.nts.size false).set! (sym/4) true
  for _ in [:g.nts.size] do
    let mut changed := false
    for n in [:g.nts.size] do
      if !active[n]! then continue
      if n == opt then return false
      for p in g.nts[n]!.rules do
        for x in p.rhs do
          if x.sym % 4 == 1 then break
          if x.sym % 4 != 0 then return false
          let child := x.sym / 4
          if !active[child]! then
            active := active.set! child true
            changed := true
          if !nullable[child]! then break
    if !changed then break
  return true

/-- Recovering a single failed prefix twice changes result multiplicity.
    Close stack edges in both directions, separating sibling first tokens. -/
def recoverySites (g : Snapshot) (ctx : Contexts) : Items := Id.run do
  let rows := ctx.cells
  let mut below := rows.map (·.accepts (1, 0))
  if !below.contains true then return #[]
  let mut above := below
  for _ in [:rows.size] do
    let mut changed := false
    for c in rows, i in [:rows.size] do
      for j in c.shifts.map Prod.snd ++ c.gotos.map Prod.snd do
        if below[i]! && !below[j]! then
          below := below.set! j true
          changed := true
        if above[j]! && !above[i]! then
          above := above.set! i true
          changed := true
    if !changed then break
  let nullable := derivable g false
  let rs := productions g
  let fs := firsts g.nts.size rs nullable
  let mut sites := #[]
  for c in rows, i in [:rows.size] do
    unless below[i]! || above[i]! do continue
    let exposed := fun t =>
      (c.shift t).any (fun j => above[j]!) ||
      c.gotos.any fun (n, j) =>
        above[j]! && (fs[n]!.contains t || (nullable[n]! && rows[j]!.accepts t))
    for (id, dot) in c.items do
      let some x := rs[id]!.2.rhs[dot]? | continue
      let starts := if x.sym % 4 == 0 then fs[x.sym / 4]! else #[tagged x.sym]
      if below[i]! || starts.any exposed then sites := sites.push (id, dot)
  return sites

end RustyLR.Normalization
