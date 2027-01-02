import RustyLR.Actions

/-! Recover the choices available in each trial from its builder rows.
    Check how the trials are connected and replay the search for the
    preference markers retained by normalization. -/
namespace RustyLR.Normalization
open Lean GrammarEvidence

/-- Evidence comes from the grammar given to the LR builder and its rows.
    No flag from the optimizer can grant permission to drop a preference. -/
structure Trial where
  rules : Array BuilderRule
  rows : Contexts
  deriving FromJson, ToJson

structure Selection where
  plain : Trial
  trials : Array Trial
  deriving FromJson, ToJson

private def marker (initial : Nat) (x : Item) : Bool :=
  x.sym % 4 == 0 && x.sym / 4 >= initial

/-- Address each marker by its occurrence or by the ordinary LR item in
    front of it. Only appended marker definitions can be renumbered. -/
def filterTakes (g : Snapshot) (initial : Nat) (compact : Bool)
    (keep : Nat → Nat → Nat → Bool) : Snapshot := Id.run do
  let mut id := 0
  let mut occurrence := 0
  let mut nts := g.nts.extract 0 initial
  let mut used := Array.replicate g.nts.size false
  for n in nts, i in [:initial] do
    let mut rules := #[]
    for p in n.rules do
      let mut rhs := #[]
      let mut dot := 0
      let mut indices := #[]
      for x in p.rhs do
        indices := indices.push rhs.size
        if marker initial x then
          let yes := keep occurrence id dot
          occurrence := occurrence + 1
          if !yes then continue
          used := used.set! (x.sym / 4) true
        else
          dot := dot + 1
        rhs := rhs.push x
      let inputs := p.inputs.map fun k => indices[k]?.getD k
      rules := rules.push {p with rhs, inputs}
      id := id + 1
    nts := nts.set! i {n with rules}
  if !compact then return {g with nts := nts ++ g.nts.extract initial g.nts.size}
  let mut remap := Array.range g.nts.size
  for i in [initial:g.nts.size] do
    if used[i]! then
      remap := remap.set! i nts.size
      nts := nts.push g.nts[i]!
  nts := nts.map fun n =>
    {n with rules := n.rules.map fun p =>
      {p with rhs := p.rhs.map fun x =>
        if marker initial x then {x with sym := 4 * remap[x.sym/4]!} else x}}
  return {g with nts}

def validateTrial (s : Snapshot) (trial : Trial) : Except String (Array Bool) := do
  let rs := productions s
  unless rs.map builderRule == trial.rules do throw "wrong LR trial grammar"
  let blocked ← barriers rs s.nts.size trial.rows
  for c in trial.rows.cells do
    unless (c.shifts.map Prod.fst).toList.Nodup && (c.gotos.map Prod.fst).toList.Nodup &&
        (c.reductions.map Prod.fst).toList.Nodup do throw "duplicate LR action"
    for (_, ids) in c.reductions do
      unless ids.toList.Pairwise (· < ·) do throw "invalid trial reduction order"
  return blocked

/-- Consume exactly one witness for this grammar, including failed trials. -/
private def probe (xs : Array Trial) (idx : Nat) (g : Snapshot) (initial : Nat)
    (plain : Contexts) : Except String (Contexts × Array Difference) := do
  let some trial := xs[idx]? | throw "missing optional trial"
  let _ ← validateTrial g trial
  return (trial.rows, ← differences g initial plain trial.rows)

private def connected (trials : Array Trial) (used : Nat) (last expected : Contexts) : Check := do
  unless used == trials.size do throw "unused optional trials"
  unless last == expected do throw "disconnected optional table"

/-- First try the full set. For each removal, replay the search for two
    adjacent prefixes that disagree about one particular ordinary action.
    A failure at an unrelated conflict cannot stand in for that change. -/
def searchTakes (g plain : Snapshot) (initial : Nat) (original : Contexts)
    (run : Nat → Snapshot → Except String (Contexts × Array Difference)) :
    Except String (Snapshot × Nat × Contexts) := do
  let protectedSites := recoverySites plain original
  let base := filterTakes g initial true fun _ id dot => !protectedSites.contains (id, dot)
  let (first, changes) ← run 0 base
  if changes.isEmpty then
    return (base, 1, first)

  let count := (productions base).foldl
    (fun acc r => acc + (r.2.rhs.filter (marker initial)).size) 0
  let mut enabled := Array.replicate count true
  let mut failures := changes
  let mut index := 1
  for _ in [:count] do
    let some change := failures[0]? | break
    let mut lo := 0
    let mut hi := count
    for _ in [:count] do
      if hi - lo <= 1 then break
      let mid := lo + (hi - lo) / 2
      let candidate := filterTakes base initial false fun i _ _ => i < mid && enabled[i]!
      let (_, observed) ← run index candidate
      index := index + 1
      if observed.contains change then hi := mid else lo := mid
    unless hi == lo + 1 && enabled[lo]? == some true do throw "invalid optional removal"
    enabled := enabled.set! lo false
    let candidate := filterTakes base initial false fun i _ _ => enabled[i]!
    let (_, observed) ← run index candidate
    index := index + 1
    failures := observed
  unless failures.isEmpty do throw "no safe optional selection"
  let final := filterTakes base initial true fun i _ _ => enabled[i]!
  let (last, changes) ← run index final
  unless changes.isEmpty do throw "compacted selection changed an action"
  return (final, index + 1, last)

def selectTakes (g : Snapshot) (initial : Nat) (evidence : Option Selection)
    (expected : Contexts) : Except String Snapshot := do
  if g.nts.size == initial then
    if evidence.isSome then throw "unexpected optional trials"
    return g
  let some evidence := evidence | throw "missing optional trials"
  let plain := filterTakes g initial false (fun _ _ _ => false)
  let _ ← validateTrial plain evidence.plain
  let original := evidence.plain.rows
  let (final, used, last) ← searchTakes g plain initial original fun idx candidate =>
    probe evidence.trials idx candidate initial original
  connected evidence.trials used last expected
  return final

end RustyLR.Normalization
