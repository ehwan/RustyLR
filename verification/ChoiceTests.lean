import RustyLR.Early

open RustyLR RustyLR.GrammarEvidence RustyLR.Normalization

private def prod (xs : Array Nat) (order : Option String := none) : Production :=
  ⟨xs.map (⟨·,none,#[]⟩), "None", #[], #[], false, none, none, none, order⟩

private def nt (name : String) (ps : Array Production) (pattern : Option String := none) :
    Nonterminal := ⟨name,pattern,name == "Augmented",none,none,false,ps⟩

private def grammar (nts : Array Nonterminal) : Snapshot :=
  ⟨nts, #[], #[#[0]], #[0], 0⟩

private def trial (g : Snapshot) (cells : Array Cell) : Trial :=
  ⟨(productions g).map builderRule, ⟨cells,#[]⟩⟩

private def empty : Cell := ⟨#[],#[],#[],#[]⟩
private def t : Encoding.Symbol := (0,0)
private def eof : Encoding.Symbol := (2,0)
private def greedy := some "ReduceFirst"
private def lazyOrder := some "ShiftFirst"

-- Isolate one decision before the first consumed token.
private def g := grammar #[nt "Augmented" #[prod #[4,1,3]], nt "take" #[prod #[] greedy]]
private def stripped := filterTakes g 1 false (fun _ _ _ => false)
private def plain := trial stripped #[
  ⟨#[(0,0)],#[(t,1)],#[],#[]⟩, ⟨#[(0,1)],#[(eof,2)],#[],#[]⟩, empty]
private def chosen := trial g #[
  ⟨#[(0,0),(1,0)],#[],#[(1,1)],#[(t,#[1])]⟩,
  ⟨#[(0,1)],#[(t,2)],#[],#[]⟩, ⟨#[(0,2)],#[(eof,3)],#[],#[]⟩, empty]

private def select (xs : Array Trial) (expected := chosen.rows) :=
  (selectTakes g 1 (some ⟨plain,xs⟩) expected).toOption

#guard select #[chosen] == some g
#guard (select #[]).isNone
#guard (select #[chosen,chosen]).isNone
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
#guard select #[failed,plain,finalTrial] plain.rows == some dropped
#guard (select #[failed,finalTrial] plain.rows).isNone
#guard (select #[failed,plain,plain] plain.rows).isNone

-- Recovery in a sibling state matters only on a matching lookahead.
private def recovery := {plain.rows with cells := plain.rows.cells.modify 1 fun c =>
  {c with shifts := c.shifts.push ((1,0),2)}}
#guard (recoverySites stripped recovery).contains (0,0)
#guard !(recoverySites stripped plain.rows).contains (0,0)
#guard !canTake g 0 0 && !canTake g 0 4 && !canTake g 0 2 && canTake g 0 1
-- A nullable prefix followed by a terminal is safe unless the prefix
-- re-enters the very optional being expanded.
private def prefixed := {g with nts := g.nts.push (nt "other" #[prod #[]])}
#guard canTake prefixed 2 0
#guard !canTake prefixed 1 0
#guard !(recoverySites stripped {recovery with cells := recovery.cells.modify 0 fun c =>
  {c with shifts := #[(eof,1)]}}).contains (0,0)

-- Include native preferences, both marker ranks and equal priorities. The
-- unmarked actions alone decide the shift when they express a preference.
private def ranks : Rules := #[(0,prod #[]),(0,prod #[] greedy),
  (1,prod #[] greedy),(2,prod #[] lazyOrder)]
#guard (Early.checkOrder ranks 1 #[1,2,0,3]).toOption == some false
#guard (Early.checkOrder ranks 1 #[0,1,2,3]).toOption.isNone
#guard (Early.checkOrder ranks 1 #[0,3]).toOption == some true
#guard (Early.checkOrder ranks 1 #[1,3]).toOption == some false
#guard (Early.checkOrder ranks 1 #[0,1]).toOption == some false
#guard (Early.checkOrder (ranks.set! 0 (0,{prod #[] with dprec := some 2})) 1 #[1,2,0]).toOption.isNone
#guard (Early.checkOrder (ranks.set! 0 (0,{prod #[] lazyOrder with dprec := some 2})) 1
  #[2,0]).toOption == some true
#guard (#[3,2,0,1].map fun k => Difference.shift 0 k 0).qsort
  (fun a b => compare a b == .lt) == #[0,1,2,3].map (fun k => Difference.shift 0 k 0)

private def values (s : Snapshot) : Values.Snapshot :=
  ⟨"char",false,#[0],s,Array.replicate s.nts.size false,#[true]⟩

private def identityTrace (s : Snapshot) : Normalization.Trace :=
  ⟨values s,#[],none,none,values s⟩

-- A → B → A is productive and the stack depth need never change. Changing
-- the lookahead on one of the two reductions breaks the cycle.
private def unit := grammar #[nt "Augmented" #[prod #[4,3]],nt "A" #[prod #[8]],
  nt "B" #[prod #[4],prod #[1]]]
private def rows (u : Encoding.Symbol) : Contexts := ⟨#[
  {empty with gotos := #[(1,1),(2,2)]},
  {empty with items := #[(2,1)],reductions := #[(u,#[2])]},
  {empty with items := #[(1,1)],reductions := #[(eof,#[1])]}],#[]⟩
private def rejects {α : Type} (x : Except String α) (message : String) : Bool :=
  match x with
  | .ok _ => false
  | .error e => e == message

#guard rejects (Normalization.check false (identityTrace unit) (rows eof)) "reduction cycle"
#guard (Normalization.check false (identityTrace unit) (rows t)).toOption.isSome
#guard hasCycle g {chosen.rows with cells := chosen.rows.cells.modify 0 fun c =>
  {c with gotos := #[(1,0)]}}
#guard !hasCycle g chosen.rows

private def right :=
  {unit with nts := unit.nts.push (nt "list" #[prod #[1], prod #[1,12]] (some "PlusRight"))}
private def left :=
  {unit with nts := unit.nts.push (nt "list" #[prod #[1], prod #[12,1]] (some "PlusLeft"))}
private def rotated (prior : Trial) : Normalization.Trace :=
  ⟨values right,#[],none,some prior,values left⟩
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
  nt "Augmented" #[{prod #[4,4,1] with action := "custom:x", inputs := #[2]}],
  nt "opt" #[prod #[1], prod #[] lazyOrder] (some "Optional")]
private def expanded := (expandOptional twice 1 6).toOption
#guard (expanded.map fun s =>
  s.nts[0]!.rules.map (fun p => (p.rhs.map (·.sym), p.inputs))) ==
    some #[(#[1],#[0]), (#[8,1,1],#[2]), (#[8,1,1],#[2]), (#[8,1,8,1,1],#[4])]
#guard (expanded.map fun s =>
  let out := filterTakes s 2 true (fun i _ _ => i == 3)
  out.nts[0]!.rules.map (·.inputs)) == some #[#[0],#[1],#[1],#[3]]
private def untriggered := trial twice #[{empty with
  items := #[(2,0)], gotos := #[(1,1)], reductions := #[(t,#[2])]}, empty]
#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[untriggered]} (rows t)) "missing optional cycle"
#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[trial twice #[{empty with
     items := #[(2,0)], gotos := #[(1,0)], reductions := #[(t,#[2])]}]]}
  (rows t)) "missing optional trials"

#guard rejects (Normalization.check false
  {identityTrace twice with expanded := #[plain]} (rows t)) "wrong LR trial grammar"

-- Preserve the nested helper until its own turn. Three separate rewrites
-- on two optionals leave two ways to omit both levels of the second use.
private def nested := grammar #[
  nt "Augmented" #[prod #[4,1], prod #[8,5]],
  nt "inner" #[prod #[1], prod #[] lazyOrder] (some "Optional"),
  nt "outer" #[prod #[4], prod #[] lazyOrder] (some "Optional")]

private def replayNested : Except String (Array (Array Nat)) := do
  let first ← expandOptional nested 1 12
  unless first.nts[2]! == nested.nts[2]! do throw "nested definition changed"
  let second ← expandOptional first 2 12
  let third ← expandOptional second 1 12
  let out := filterTakes third 3 true (fun _ _ _ => false)
  return out.nts[0]!.rules.map (fun p => p.rhs.map (·.sym))
#guard replayNested.toOption == some #[#[1],#[1,1],#[5],#[5],#[1,5]]

-- A helper already attached to the present child would execute after
-- later siblings if it were copied into the expanded parent.
private def delayed := {nested with nts := nested.nts.modify 1 fun n =>
  {n with rules := n.rules.modify 0 fun p =>
    {p with rhs := p.rhs.modify 0 fun x => {x with steps := #[0]}}}}
#guard rejects (expandOptional delayed 1 12) "delayed helper in optional"
