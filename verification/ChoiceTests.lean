import RustyLR.Refinement
import RustyLR.Early
import RustyLR.GrammarPath

/-! Start with individual preference decisions and replay nested trials.
    Then exercise grammar rewrites and compare the alternatives available
    before and after lookahead sharing. -/
open RustyLR RustyLR.GrammarEvidence RustyLR.Normalization

private def prod (xs : Array Nat) (order : Option String := none) : Production :=
  ⟨xs.map (⟨·, none, #[]⟩), "None", #[], #[], false, none, none, none, order⟩

private def nt (name : String) (ps : Array Production) (pattern : Option String := none) :
    Nonterminal := ⟨name, pattern, name == "Augmented", none, none, false, ps⟩

private def grammar (nts : Array Nonterminal) : Snapshot :=
  ⟨nts, #[], #[#[0]], #[0], 0⟩

private def trial (g : Snapshot) (cells : Array Cell) : Trial :=
  ⟨(productions g).map builderRule, ⟨cells, #[]⟩⟩

private def empty : Cell := ⟨#[], #[], #[], #[]⟩
private def t : Encoding.Symbol := (0, 0)
private def eof : Encoding.Symbol := (2, 0)
private def greedy := some "ReduceFirst"
private def lazyOrder := some "ShiftFirst"

-- Isolate one decision before the first consumed token.
private def g := grammar #[nt "Augmented" #[prod #[4, 1, 3]], nt "take" #[prod #[] greedy]]
private def stripped := filterTakes g 1 false (fun _ _ _ => false)
private def plain := trial stripped #[
  ⟨#[(0, 0)], #[(t, 1)], #[], #[]⟩, ⟨#[(0, 1)], #[(eof, 2)], #[], #[]⟩, empty]
private def chosen := trial g #[
  ⟨#[(0, 0), (1, 0)], #[], #[(1, 1)], #[(t, #[1])]⟩,
  ⟨#[(0, 1)], #[(t, 2)], #[], #[]⟩, ⟨#[(0, 2)], #[(eof, 3)], #[], #[]⟩, empty]

private def select (xs : Array Trial) (expected : Contexts := chosen.rows) :=
  (selectTakes g 1 (some ⟨plain, xs⟩) expected).toOption

#guard select #[chosen] == some g
#guard (select #[]).isNone
#guard (select #[chosen, chosen]).isNone
#guard (select #[plain]).isNone
#guard (select #[chosen] plain.rows).isNone
#guard (select #[{chosen with rows := {chosen.rows with
  cells := chosen.rows.cells.modify 0 fun c => {c with reductions := #[]}}}]).isNone

-- A failed trial alone cannot justify removal. After removing the only
-- occurrence the two checks differ by the unused definition.
private def failed := {chosen with rows := {chosen.rows with
  cells := chosen.rows.cells.modify 1 fun c => {c with shifts := #[]}}}
private def dropped := filterTakes g 1 true (fun _ _ _ => false)
private def finalTrial := trial dropped plain.rows.cells
#guard select #[failed, plain, finalTrial] plain.rows == some dropped
#guard (select #[failed, finalTrial] plain.rows).isNone
#guard (select #[failed, plain, plain] plain.rows).isNone

-- Recovery in a sibling state matters only on a matching lookahead.
private def recovery := {plain.rows with cells := plain.rows.cells.modify 1 fun c =>
  {c with shifts := c.shifts.push ((1, 0), 2)}}
#guard (recoverySites stripped recovery).contains (0, 0)
#guard !(recoverySites stripped plain.rows).contains (0, 0)
#guard !canTake g 0 0 && !canTake g 0 4 && !canTake g 0 2 && canTake g 0 1
-- A nullable prefix followed by a terminal is safe unless the prefix
-- re-enters the very optional being expanded.
private def prefixed := {g with nts := g.nts.push (nt "other" #[prod #[]])}
#guard canTake prefixed 2 0
#guard !canTake prefixed 1 0
#guard !(recoverySites stripped {recovery with cells := recovery.cells.modify 0 fun c =>
  {c with shifts := #[(eof, 1)]}}).contains (0, 0)

-- Include native preferences, both marker ranks and equal priorities. The
-- unmarked actions alone decide the shift when they express a preference.
private def ranks : Rules := #[(0, prod #[]), (0, prod #[] greedy),
  (1, prod #[] greedy), (2, prod #[] lazyOrder)]
#guard (Early.checkOrder ranks 1 #[1, 2, 0, 3]).toOption == some false
#guard (Early.checkOrder ranks 1 #[0, 1, 2, 3]).toOption.isNone
#guard (Early.checkOrder ranks 1 #[0, 3]).toOption == some true
#guard (Early.checkOrder ranks 1 #[1, 3]).toOption == some false
#guard (Early.checkOrder ranks 1 #[0, 1]).toOption == some false
#guard (Early.checkOrder (ranks.set! 0 (0, {prod #[] with dprec := some 2})) 1 #[1, 2, 0]).toOption.isNone
#guard (Early.checkOrder (ranks.set! 0 (0, {prod #[] lazyOrder with dprec := some 2})) 1
  #[2, 0]).toOption == some true
#guard (#[3, 2, 0, 1].map fun k => Difference.shift 0 k 0).qsort
  (fun a b => compare a b == .lt) == #[0, 1, 2, 3].map (fun k => Difference.shift 0 k 0)

private def values (s : Snapshot) : Values.Snapshot :=
  ⟨"char", false, #[0], s, Array.replicate s.nts.size false, #[true]⟩

private def identityTrace (s : Snapshot) : Normalization.Trace :=
  ⟨values s, #[], none, none, values s, default⟩

-- A -> B -> A is productive and the stack depth need never change. Changing
-- the lookahead on one of the two reductions breaks the cycle.
private def unit := grammar #[nt "Augmented" #[prod #[4, 3]], nt "A" #[prod #[8]],
  nt "B" #[prod #[4], prod #[1]]]
private def rows (u : Encoding.Symbol) : Contexts := ⟨#[
  {empty with gotos := #[(1, 1), (2, 2)]},
  {empty with items := #[(2, 1)], reductions := #[(u, #[2])]},
  {empty with items := #[(1, 1)], reductions := #[(eof, #[1])]}], #[]⟩
private def rejects {α : Type} (x : Except String α) (message : String) : Bool :=
  match x with
  | .ok _ => false
  | .error e => e == message

#guard rejects (Normalization.check false (identityTrace unit) (rows eof)) "reduction cycle"
#guard (Normalization.check false (identityTrace unit) (rows t)).toOption.isSome
#guard hasCycle g {chosen.rows with cells := chosen.rows.cells.modify 0 fun c =>
  {c with gotos := #[(1, 0)]}}
#guard !hasCycle g chosen.rows

private def right :=
  {unit with nts := unit.nts.push (nt "list" #[prod #[1], prod #[1, 12]] (some "PlusRight"))}
private def left :=
  {unit with nts := unit.nts.push (nt "list" #[prod #[1], prod #[12, 1]] (some "PlusLeft"))}
private def rotated (prior : Trial) : Normalization.Trace :=
  ⟨values right, #[], none, some prior, values left, default⟩
#guard (Normalization.check true (rotated (trial right (rows t).cells)) (rows t)).toOption.isSome
#guard rejects (Normalization.check true (rotated (trial unit (rows t).cells)) (rows t))
  "wrong LR trial grammar"
#guard rejects (Normalization.check true (rotated (trial right (rows eof).cells)) (rows t))
  "reduction cycle before rotation"
#guard rejects (Normalization.check true (rotated (trial right (rows t).cells)) (rows eof))
  "reduction cycle"
#guard rejects (Normalization.check false
  {identityTrace unit with expanded := #[plain]} (rows t)) "too many optional expansions"

-- The triggering table contains the original optional. Each occurrence
-- gets its own present/absent branch. Only the named child supplies a value.
private def twice := grammar #[
  nt "Augmented" #[{prod #[4, 4, 1] with action := "custom:x", inputs := #[2]}],
  nt "opt" #[prod #[1], prod #[] lazyOrder] (some "Optional")]
private def expanded := (expandOptional twice 1 6).toOption
#guard (expanded.map fun s =>
  s.nts[0]!.rules.map (fun p => (p.rhs.map (·.sym), p.inputs))) ==
    some #[(#[1], #[0]), (#[8, 1, 1], #[2]), (#[8, 1, 1], #[2]), (#[8, 1, 8, 1, 1], #[4])]
#guard (expanded.map fun s =>
  let out := filterTakes s 2 true (fun i _ _ => i == 3)
  out.nts[0]!.rules.map (·.inputs)) == some #[#[0], #[1], #[1], #[3]]
private def untriggered := trial twice #[{empty with
  items := #[(2, 0)], gotos := #[(1, 1)], reductions := #[(t, #[2])]}, empty]
#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[untriggered]} (rows t)) "missing optional cycle"
#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[trial twice #[{empty with
     items := #[(2, 0)], gotos := #[(1, 0)], reductions := #[(t, #[2])]}]]}
  (rows t)) "missing optional trials"

#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[plain]} (rows t)) "wrong LR trial grammar"

-- Preserve the nested helper until its own turn. Three separate rewrites
-- on two optionals leave two ways to omit both levels of the second use.
private def nested := grammar #[
  nt "Augmented" #[prod #[4, 1], prod #[8, 5]],
  nt "inner" #[prod #[1], prod #[] lazyOrder] (some "Optional"),
  nt "outer" #[prod #[4], prod #[] lazyOrder] (some "Optional")]

private def replayNested : Except String (Array (Array Nat)) := do
  let first ← expandOptional nested 1 12
  unless first.nts[2]! == nested.nts[2]! do throw "nested definition changed"
  let second ← expandOptional first 2 12
  let third ← expandOptional second 1 12
  let out := filterTakes third 3 true (fun _ _ _ => false)
  let trace := {identityTrace nested with target := values out}
  let path := Language.normalize trace ⟨#[], #[(1, first), (2, second), (1, third)], out⟩
  Language.verify (Language.view trace.source) (Language.view trace.target) path.toList
  return out.nts[0]!.rules.map (fun p => p.rhs.map (·.sym))
#guard replayNested.toOption == some #[#[1], #[1, 1], #[5], #[5], #[1, 5]]

-- A helper already attached to the present child would execute after
-- later siblings if it were copied into the expanded parent.
private def delayed := {nested with nts := nested.nts.modify 1 fun n =>
  {n with rules := n.rules.modify 0 fun p =>
    {p with rhs := p.rhs.modify 0 fun x => {x with steps := #[0]}}}}
#guard rejects (expandOptional delayed 1 12) "delayed helper in optional"

/- Exercise the semantic boundary directly. None of the exact replay
   checks can explain rejection of these deliberately bad proposals. -/
namespace GrammarWords
open RustyLR.Language

private def a := Atom.tokens [1]
private def b := Atom.tokens [5]
private def both := Atom.tokens [1, 5]
private def direct : Proposal := {rename := .keep}

-- Projected alternatives must cover off-diagonal combinations too.
#guard Language.check #[[[both, both]]] #[[[a, a], [a, b], [b, a], [b, b]]] direct
#guard !Language.check #[[[both, both]]] #[[[a, a], [b, b], [b, a], [b, a]]] direct
#guard Language.check #[[List.replicate 60 both]] #[[List.replicate 60 both]] direct

-- Ambiguous residuals sharing a long suffix used to split at every
-- token and search more than a trillion times.
private def mid := List.replicate 40 both
#guard subset [both :: mid ++ [both]]
  [both :: mid ++ [a], a :: mid ++ [b], b :: mid ++ [b]]
#guard !subset [both :: mid ++ [both]]
  [both :: mid ++ [a], a :: mid ++ [b]]

private def dropUnit : Proposal := {rename := fun i => if i == 0 then .keep 0 else .inline, depth := 2}
private def expose : Proposal := {rename := .keep, hide := (· != 0), depth := 2}
private def source : View := ⟨#[[[.nt 1], [.nt 0, a]], [[.nt 2]], [[b]]], [0]⟩
private def target : View := ⟨#[[[b], [.nt 0, a]]], [0]⟩

#guard connects source target (.equations dropUnit expose)
#guard !connects source {target with body := #[[[a], [.nt 0, a]]]} (.equations dropUnit expose)
#guard !connects source target (.equations {dropUnit with depth := 0} expose)
#guard !connects source target (.equations dropUnit direct)
#guard !connects source target (.equations {rename := fun _ => .forget} expose)

private def pair : View := ⟨#[[[a]], [[b]]], [0, 1]⟩
#guard !connects pair {pair with starts := [1, 0]} (.equations direct direct)
#guard !connects pair {pair with starts := [0]} (.equations direct direct)

-- Cycles with no base have no words. Epsilon is a base.
private def dead : Proposal := {rename := localBindings (· != 0)}
#guard Language.check #[[[a], [.nt 1]], [[.nt 2]], [[.nt 1]]] #[[[a]]] dead
#guard !Language.check #[[[a], [.nt 1]], [[.nt 2]], [[.nt 1], []]] #[[[a]]] dead

private def optional : Proposal := {dead with hide := (· != 0), depth := 1}
private def before : View := ⟨#[[[.nt 1, .nt 1]], [[a], []]], [0]⟩
private def after : View := ⟨#[[[], [.nt 2, a], [a], [a, a]], [], [[]]], [0]⟩
#guard connects before after (.equations optional optional)
#guard !connects before {after with body := #[[[], [.nt 2, a], [a], [a, a]], [], [[b]]]}
  (.equations optional optional)
#guard !connects before {after with body := #[[[], [a], [a]]]} (.equations optional optional)

-- A second use can be ineligible for expansion. Do not enumerate its
-- 2^80 presentations to check one expanded occurrence.
private def shared := List.replicate 80 (Atom.nt 1)
#guard Language.check #[[[.nt 1], shared], [[a], []]] #[[[a], [], shared], [[a], []]] optional
#guard !Language.check #[[[.nt 1], shared], [[a], []]] #[[[a], [], b :: shared], [[a], []]] optional

private def separated : Language.Repeat := ⟨a, [b]⟩
#guard rotation #[separated.right 0] #[separated.left 0] #[some separated]
#guard !rotation #[separated.right 0] #[[[a], [.nt 0, a, b]]] #[some separated]
#guard !rotation #[separated.right 0] #[[[a], [.nt 1, b, a]]] #[some separated]

end GrammarWords

namespace LookaheadTests
open RustyLR.Language RustyLR.Marked

-- A nullable prefix rejects the first element of {1,5}. Removing the
-- test is safe only if the suffix can never begin with 1.
private def exampleSide (tests terms : List Nat) : Side :=
  ⟨⟨#[[[.nt 1, .nt 2]], [literals (marks tests)], [[.tokens terms]]], [0]⟩,
    .unchanged, #["S", "Empty", "Tail"], #[]⟩

private def both := exampleSide [1] [1, 5]
private def one := exampleSide [] [5]
private def accepts (a b : Side) := (pair a b #[]).accepts a.view b.view 2

#guard !(pair both one #[]).check both.view one.view
#guard accepts both one == some true
#guard accepts one both == some true
#guard accepts both (exampleSide [] [1, 5]) == some false
#guard accepts (exampleSide [5] [1, 5]) one == some false

-- EOF is the next token after an empty suffix. Nested zero-width tests
-- must not obscure it.
private def atEnd (ps : Family) : Side :=
  ⟨⟨#[ps], [0]⟩, .unchanged, #["End"], #[]⟩

#guard accepts (atEnd [literals (marks [1, 3, 5])]) (atEnd []) == some true
#guard accepts (atEnd [literals (marks [1, 5])]) (atEnd []) == some false
#guard accepts (atEnd [literals (marks [1, 5])]) (atEnd [[]]) == some true

private def corrupt : Bool := Id.run do
  let some c := Index.candidate both [1, 3, 5] 10 | return false
  let v := c.side.view
  let i := c.index.name 2 3 1
  let missing := {v with body := v.body.set! i []}
  -- Append an extra word without deleting the real one. Forward
  -- inclusion still holds, so only the converse can reject it.
  let extra := {v with body := v.body.modify i ([] :: ·)}
  let altered := {c.index with first := fun n j =>
    if n == 2 && j == 3 then (c.index.first n j).erase 1 else c.index.first n j}
  let alias := fun to => {c.index with name := fun n j t =>
    if n == 2 && j == 3 && t == 1 then to else c.index.name n j t}
  let check := c.index.check 10 both.view
  let ok := fun (idx : Index) => idx.check 10 both.view v
  return check v && !check missing && !check extra && !check {v with starts := []} &&
    !ok altered && !ok {c.index with count := 1} && !ok {c.index with tokens := [1, 5]} &&
    ok (alias (c.index.name 2 5 1)) && !ok (alias (c.index.name 2 3 5)) &&
    !c.index.check 0 both.view v && (Index.candidate both [1, 3, 5] 1).isNone

#guard corrupt

private def repeated (s : Side) : Side :=
  {s with view := {s.view with body := s.view.body.modify 1 ([.nt 1, .nt 1] :: ·)}}

#guard accepts (repeated both) (repeated one) == some true
#guard accepts (repeated both) (repeated (exampleSide [] [1, 5])) == some false
end LookaheadTests
