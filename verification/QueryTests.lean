import Lean
import RustyLR.QueryTables

/-! Run the query interpreter on certificates emitted by verify.py.
    These tests have no Rust action dispatcher. -/
open Lean RustyLR RustyLR.DFS RustyLR.Queries

structure Fixture where
  p : Encoding.Payload
  c : Classifier.Evidence
  g : Values.Snapshot
  rows : Program
  e : Engine
  d : Symbols

namespace Fixture

def read (text : String) : Except String Fixture := do
  let doc ← (← Json.parse text).getArr?
  let header ← doc[1]!.getArrVal? 1
  let c : Classifier.Evidence ← fromJson? (← header.getObjVal? "classifier")
  let g : Values.Snapshot ← fromJson? (← header.getObjVal? "final")
  let p : Encoding.Payload ← fromJson? (← doc.back!.getArrVal? 1)
  Layout.verify p
  let image ← Layout.decode p
  let e := engine p.source (image.table p.source)
  unless e.rank.checks e.table do throw "missing query ranking"
  return ⟨p, c, g, image.program, e, symbols p.source c⟩

def code (f : Fixture) (ch : Char) := Classifier.lookup f.c ch.toNat

def resumeJobs (f : Fixture) (jobs : List Job) (parts : List (List Nat)) (preview : Nat := 0) :
    Except String (List Job) := do
  let some (_, out) := Chunks.suspend f.e.control (fun _ => preview) 2000 jobs parts
    | throw "fixture ran out of scheduling steps"
  return out

def paused (f : Fixture) (text : String) (branch : Nat := 0) (preview : Nat := 0) :
    Except String (List Nat × List Job) := do
  let xs := (f.d.terms + 2 + branch) :: text.toList.map f.code
  let parts := xs.flatMap fun a => [[], [a]]
  return (xs, ← f.resumeJobs [.visit ⟨[(0, 0)], [], []⟩] parts preview)

def pause (f : Fixture) (text : String) (branch : Nat := 0) (preview : Nat := 0) :
    Except String Snapshot := do
  let (xs, jobs) ← f.paused text branch preview
  return Online.snapshot xs jobs

def terms (f : Fixture) (x : Snapshot) := (f.e.expected f.d x).1

def names (f : Fixture) (x : Snapshot) :=
  (f.e.expected f.d x).2.map fun id => f.g.ir.nts[id]!.name

def inputs (f : Fixture) (x : Snapshot) :=
  (List.range 256).filter fun n => f.e.canFeed f.d x f.c (.code n)

def bytes (s : String) := s.toList.map Char.toNat

end Fixture

namespace Trap

-- A finite negative certificate for the real no_completion grammar. Check
-- all possible callers of each reduced lhs, even those outside the region.
private def inside (region : List Nat) : Stack → Bool
  | [] => true
  | q :: _ => region.contains q.1

private def stays (src : Encoding.Source) (region : List Nat) (e : Entry) :=
  (!e.cell.plan.shift || (e.term != src.terminals + 1 && e.cell.edge.any fun edge =>
      edge.append.isNone && region.contains edge.target.1)) &&
  e.cell.plan.rules.all fun i => src.rules[i]?.any fun r =>
    src.states.all fun st => st.gotos.all fun g => g.nt != r.1 || region.contains g.dst

private def closed (src : Encoding.Source) (rows : Program) (region : List Nat) :=
  (table src rows).entries.all fun e => !region.contains e.src.1 || stays src region e

-- Discover a candidate without depending on state numbers. Only the
-- subsequent closed-set check is used in the proof.
def discover (src : Encoding.Source) (rows : Program) :=
  let entries := (table src rows).entries
  let states := List.range src.states.size
  states.foldl (fun region _ => region.filter fun q =>
    entries.all fun e => e.src.1 != q || stays src region e) states

variable {src : Encoding.Source} {rows : Program} {region : List Nat}

private theorem step (ok : closed src rows region = true) {s : Stack} {a : Nat} {m : Move}
    (hs : inside region s = true) (hit : m ∈ choices (machine src rows) s a) :
    inside region (next (machine src rows) s a m) = true ∧
    (m = .shift → a ≠ src.terminals + 1) := by
  cases s with
  | nil =>
    simp [choices, moves, order] at hit
  | cons q qs =>
    change region.contains q.1 = true at hs
    change m ∈ order ((table src rows).lookup q a).plan at hit
    unfold Table.lookup at hit
    split at hit
    · rename_i e found
      have matched := Array.find?_some found
      simp only [Bool.and_eq_true, beq_iff_eq] at matched
      obtain ⟨rfl, rfl⟩ := matched
      have valid := Array.all_eq_true_iff_forall_mem.mp ok e (Array.mem_of_find?_eq_some found)
      simp only [hs, Bool.not_true, Bool.false_or, stays, Bool.and_eq_true] at valid
      cases m with
      | shift =>
        have sh := shift_in_order.mp hit
        have good := valid.1
        simp only [sh, Bool.not_true, Bool.false_or, bne_iff_ne, Option.any_eq_true,
          Bool.and_eq_true, Option.isNone_iff_eq_none] at good
        obtain ⟨ne, edge, he, pop, target⟩ := good
        change inside region (next (table src rows).machine (e.src :: qs) e.term Move.shift) = true ∧ _
        simp [next, child, transition, Table.machine, Table.lookup, found, he, pop, inside, ne] at target ⊢
        exact target
      | reduce i =>
        have mem := reduce_in_order.mp hit
        have good := List.all_eq_true.mp valid.2 i mem
        rw [Option.any_eq_true] at good
        obtain ⟨r, hr, all⟩ := good
        cases pop : (e.src :: qs).drop r.2 with
        | nil =>
          simp [next, child, transition, machine, Table.machine, table, hr, pop, inside]
        | cons base tail =>
          rcases base with ⟨b, _ | off⟩
          · cases state : src.states[b]? with
            | none =>
              simp [next, child, transition, machine, Table.machine, table, hr, pop, state, inside]
            | some st =>
              cases edge : st.gotos.find? (·.nt == r.1) with
              | none =>
                simp [next, child, transition, machine, Table.machine, table, hr, pop, state, edge, inside]
              | some g =>
                have row := Array.all_eq_true_iff_forall_mem.mp all st (Array.mem_of_getElem? state)
                have kept := Array.all_eq_true_iff_forall_mem.mp row g (Array.mem_of_find?_eq_some edge)
                have nt : g.nt = r.1 := by
                  have matching_edge := Array.find?_some edge
                  exact eq_of_beq matching_edge
                simpa [next, child, transition, machine, Table.machine, table, hr, pop, state, edge, inside, nt]
                  using kept
          · simp [next, child, transition, machine, Table.machine, table, hr, pop, inside]
    · simp [order] at hit

private theorem take (ok : closed src rows region = true) {s : Stack} {a : Nat} {u : Stack}
    (hs : inside region s = true) (run : Takes (machine src rows) s a u) :
    inside region u = true ∧ a ≠ src.terminals + 1 := by
  unfold Takes at run
  generalize eq : Outcome.shifted u = v at run
  induction run with
  | here =>
    contradiction
  | shift hit =>
    obtain rfl := Outcome.shifted.inj eq
    obtain ⟨good, ne⟩ := step ok hs hit
    exact ⟨good, ne rfl⟩
  | reduce hit _ ih =>
    exact ih (step ok hs hit).1 eq

private theorem impossible (ok : closed src rows region = true) {s u : Stack}
    (hs : inside region s = true) (xs : List Nat)
    (run : Reads (machine src rows) s (xs ++ [src.terminals + 1]) u) : False := by
  induction xs generalizing s with
  | nil =>
    cases run with
    | cons p =>
      exact (take ok hs p).2 rfl
  | cons _ _ ih =>
    rw [List.cons_append] at run
    cases run with
    | cons p rest =>
      exact ih (take ok hs p).1 rest

def check (src : Encoding.Source) (rows : Program) (region : List Nat) (d : Symbols)
    (x : Snapshot) (a : Nat) :=
  let e := engine src (table src rows)
  d.terms == src.terminals && e.canShift d x a && closed src rows region &&
    (e.live d.err x).all (inside region)

theorem counterexample (d : Symbols) (x : Snapshot) (a : Nat)
    (ok : (engine src (table src rows)).safe)
    (ready : (engine src (table src rows)).Ready x)
    (test : check src rows region d x a = true) :
    (engine src (table src rows)).canShift d x a = true ∧
    ¬ ∃ suffix, Completion (machine src rows) d x a suffix := by
  simp only [check, Bool.and_eq_true, beq_iff_eq] at test
  obtain ⟨⟨⟨terms, yes⟩, trap⟩, all⟩ := test
  refine ⟨yes, ?_⟩
  rintro ⟨suffix, s, h, run⟩
  have valid := Engine.current_valid ok ready h
  have hs := List.all_eq_true.mp all s ((Engine.live_iff ok ready).mpr h)
  obtain ⟨u, path⟩ := (Engine.succeeds ok valid (a :: (suffix ++ [d.eof])) []).mp run
  change Reads _ s (a :: (suffix ++ [d.terms + 1])) u at path
  rw [terms] at path
  exact impossible trap hs (a :: suffix) path

end Trap


namespace Extension
open Encoding
private def eof : Encoding.Symbol := (2, 0)

-- Check an actual extension witness, including a goto exposed by a
-- reduction that fails on the added EOF. A changed caller would let
-- that reduction shift EOF, which must invalidate the same proposal.
private def row (sh : List (Symbol × Nat)) (go : List (Nat × Nat) := [])
    (red : List Symbol := []) : State :=
  ⟨sh.toArray.map (fun (t, q) => ⟨t, q, false, #[0, 0, 0]⟩),
   go.toArray.map (fun (n, q) => ⟨n, q, false, #[0, 0, 0]⟩),
   red.toArray.map (fun t => ⟨t, #[0], false⟩), #[], none⟩

private def merge (bad : Bool) (viaGoto : Bool := false) : Tables.Witness :=
  let root := row [((3, 0), 1)]
  let split := row [((0, 0), 2), ((0, 1), 3)]
  let incoming := fun dst => if viaGoto then
      {row [] [(0, dst), (2, 4)] with reductions := #[⟨eof, #[1], false⟩]}
    else row [((0, 2), 4)] [(0, dst)]
  let caller := row (if bad then [(eof, 8)] else [((0, 3), 8)]) [(1, 8)]
  let both := row [] [] [(0, 3), eof]
  let input := #[root, split, incoming 6, row [((0, 2), 5)] [(0, 7)],
    row [] [] [(0, 3)], both, caller, row [(eof, 8)], row []]
  let output := #[root, split, incoming 5, row [((0, 2), 4)] [(0, 6)],
    both, row (if bad then [(eof, 7)] else [((0, 3), 7)]) [(1, 7)], row [(eof, 7)], row []]
  ⟨"Merge", input, output, #[0, 1, 2, 3, 4, 4, 5, 6, 7].map (fun q => some (q, 0))⟩

#guard (Lookahead.check #[(0, 1)] (merge false)).isOk
#guard (Lookahead.prepare #[(0, 1)] (merge true)).isOk
#guard !(Lookahead.check #[(0, 1)] (merge true)).isOk
-- A nullable reduction on EOF enters row 4 by goto. Switching to class
-- 3 there would incorrectly justify reporting nonterminal 1 from row 2.
#guard (Lookahead.prepare #[(0, 1), (2, 0)] (merge false true)).isOk
#guard !(Lookahead.check #[(0, 1), (2, 0)] (merge false true)).isOk

-- A transition-only alignment can miss a goto which no reduction takes.
-- The query check must still reject removing it from the row after start.
private def missingGoto : Alignment :=
  let rank : Ranking := ⟨fun q => if q == (1, 0) then [(0, 0)] else [],
    fun _ _ => 0, fun _ _ _ => 0⟩
  let lookup := fun (q : DFS.Position) (k : Nat) =>
    if q == (0, 0) && k == 3 then Cell.mk {shift := true} (some ⟨(1, 0), none⟩) else {}
  let t : Machine := ⟨lookup, fun _ => none, fun q k =>
    if q == 1 && k == 0 then some 1 else none⟩
  ⟨⟨2, 4, rank⟩, t, {t with goto := fun _ _ => none}, id⟩

#guard missingGoto.check
#guard !missingGoto.observes 1 1
#guard {missingGoto with dst := missingGoto.src : Alignment}.observes 1 1

-- A shift saved below reductions cannot carry a folded pop or an offset.
#guard !Layout.coherent {}
#guard !Layout.coherent ⟨{shift := true}, none⟩
#guard Layout.coherent ⟨{shift := true, rules := [0]}, some ⟨(1, 0), none⟩⟩
#guard !Layout.coherent ⟨{shift := true, rules := [0]}, some ⟨(1, 1), none⟩⟩
#guard !Layout.coherent ⟨{shift := true, rules := [0]}, some ⟨(1, 0), some 1⟩⟩

-- A reduction can use EOF but cannot compete with a virtual start.
#guard Layout.validEntry 1 ⟨(0, 0), 2, ⟨{rules := [0]}, none⟩⟩
#guard Layout.validEntry 1 ⟨(0, 0), 3, ⟨{shift := true}, some ⟨(1, 0), none⟩⟩⟩
#guard !Layout.validEntry 1 ⟨(0, 0), 3, ⟨{shift := true, rules := [0]}, some ⟨(1, 0), none⟩⟩⟩
#guard !Layout.validEntry 1 ⟨(1, 0), 3, ⟨{shift := true}, some ⟨(2, 0), none⟩⟩⟩
#guard !Layout.validEntry 1 ⟨(1, 0), 0, ⟨{shift := true}, some ⟨(0, 0), some 1⟩⟩⟩

private def withGoto : Encoding.State := ⟨#[], #[⟨1, 2, false, #[0, 0, 0]⟩], #[], #[], none⟩
#guard Layout.validRow 2 withGoto
#guard !Layout.validRow 1 withGoto
#guard !Layout.validRow 2 {withGoto with chain := some ⟨1, #[]⟩}

-- A completing suffix contains only inhabited ordinary classes.
private def hidden : Classifier.Evidence := ⟨#[], #[], #[], #[], 1, some 1⟩
example : Classifier.Feasible hidden 2 [0, 0] := by
  simp [Classifier.Feasible, hidden]
example : ¬ Classifier.Feasible hidden 2 [0, 1] := by
  simp [Classifier.Feasible, hidden]
example : ∀ a ≥ 2, ¬ Classifier.Feasible hidden 2 [a] := by
  intro a h possible
  exact Nat.not_lt_of_ge h (possible a List.mem_cons_self).1

end Extension

-- Include the negative certificate in the same axiom policy as Audit.lean.
run_cmd do
  for ax in ← collectAxioms ``Trap.counterexample do
    unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
      throwError "Unexpected counterexample axiom {ax}"

namespace Fixture

-- Compare a paused search with a fresh DFS on each extended prefix.
-- An exhausted test bound is always a failure.
def compare (f : Fixture) (text : String) (branch : Nat := 0) : Except String Snapshot := do
  let x ← f.pause text branch
  let pair := f.e.expected f.d x
  unless Enumeration.expected f.e f.d x == pair do throw "occupied keys disagree"
  let ordinary := x.compact 1 0
  unless x.canDrop 1 && ordinary.buffer == text.toList.map f.code &&
      f.e.live f.d.err ordinary == f.e.live f.d.err x && f.e.expected f.d ordinary == pair do
    throw "discarding the virtual start changed a checkpoint"
  let memo := Memo.replay f.e (fun _ => true) [[(0, 0)]] x.buffer
  let live := f.e.live f.d.err x
  unless SavedActions.live f.e f.d.err ordinary == live do throw "direct saved actions disagree"
  unless memo.all live.contains && live.all memo.contains do throw "memoized replay disagrees"
  unless (live.flatMap (Enumeration.terminals f.e)).all (· < f.d.terms + 2) do
    throw "virtual start in a live row"
  let depth := depthReport f.p.source f.e.table f.e.rank
  unless live.all (fun u => u.length ≤ depth.bound text.length) do throw "replay exceeds budget"
  for a in [:f.d.terms + 2] do
    if a != f.d.err then
      let limit := depth.bound (if a == f.d.eof then text.length else text.length + 1)
      for u in live do
        unless (f.e.explore u a).all (fun v => v.stack.length ≤ limit) do
          throw s!"query exceeds budget on {text} + {a}"
    let c : Config := ⟨[(0, 0)], x.buffer ++ [a], []⟩
    unless covered f.e.control 1024 c do throw s!"incomplete reference on {text} + {a}"
    let shift := !(paths f.e.control 1024 c).isEmpty
    unless f.e.canShift f.d x a == shift && pair.1.contains a == (shift && f.d.empty != some a) do
      throw s!"reference disagreement on {text} + {a}"
    unless shift do
      let i := text.length
      let prior : List Failure := [⟨i, none⟩, ⟨i + 1, some [(0, 0)]⟩]
      let log := prior ++ misses f.e (fun _ => true) x.buffer i a
      let want := if x.active.isSome then some (pair.1.filter (· != f.d.err)) else none
      unless f.e.diagnostic f.d log i == want && Enumeration.diagnostic f.e f.d log i == want do
        throw s!"failure scope disagreement on {text} + {a}"
  unless pair.1.contains f.d.eof == f.e.canAccept f.d x do throw "EOF disagreement"
  for n in [1, 4] do
    unless f.e.expected f.d (← f.pause text branch n) == pair do throw "preview changed answers"
  return x

def buffered (f : Fixture) : Except String Unit := do
  let x ← f.compare "sxp"
  let [a, b, d, u] := f.e.live f.d.err x | throw "wrong branches"
  let [cp] := x.saved.filter Checkpoint.pending | throw "missing fork"
  let .pending saved := cp.kind | throw "wrong checkpoint kind"
  let [.reduce _, .reduce dead, .reduce _, .shift] := rest saved | throw "wrong pending order"
  unless cp.index == 2 && f.inputs x == bytes "abdu" && f.e.canAccept f.d x &&
      f.names x == ["N", "Tail"] do throw "branch union or nullable goto"
  let real := x.compact 1 0
  unless real.saved.map Checkpoint.index == [1] && real.canDrop 1 && !real.canDrop 2 do
    throw "oldest checkpoint"
  let trimmed := x.compact cp.index cp.index
  unless f.e.expected f.d trimmed == f.e.expected f.d x do throw "rebased buffer"
  let only := fun (p : Saved) => {trimmed with saved := [{cp with kind := .pending p}]}
  for y in [only ⟨[dead], false⟩, only ⟨[9999], false⟩, only ⟨[], false⟩,
      {trimmed with saved := [{cp with index := 1}]},
      {trimmed with saved := [{cp with index := x.buffer.length}]}] do
    unless f.inputs y == bytes "a" && !f.e.canAccept f.d y do throw "impossible checkpoint"
  unless f.inputs (only ⟨[], true⟩) == bytes "au" do throw "pending shift"
  let some (.reduce _, todo) := DFS.resume saved | throw "missing reduction"
  let discarded := {only todo with active := some b}
  unless f.inputs discarded == bytes "bdu" && f.e.canAccept f.d discarded do
    throw "discarded branch returned"
  let invalid := {x with active := none}
  unless f.e.expected f.d invalid == ([], []) && !f.e.canAccept f.d invalid &&
      (f.inputs invalid).isEmpty do throw "invalid context"
  -- D would reject its action, and an earlier miss cannot contribute d.
  let log := [Failure.mk 3 (some a), ⟨3, some b⟩, ⟨3, none⟩, ⟨3, some u⟩, ⟨2, some d⟩, ⟨3, some a⟩]
  unless Enumeration.diagnostic f.e f.d log 3 == f.e.diagnostic f.d log 3 &&
      f.e.diagnostic f.d log 3 == some ([f.code 'a', f.code 'b', f.code 'u', f.d.eof]) &&
      f.e.diagnostic f.d log 2 == some [f.code 'd'] &&
      (f.e.diagnostic f.d [⟨3, none⟩] 3).isNone do throw "wrong failure scope"
  let y ← f.compare "sxf"
  unless f.inputs y == List.range 256 && f.inputs {y with saved := []} == bytes "f" &&
      (f.terms y).contains f.c.fallback do throw "fallback only on saved branch"
  let r ← f.compare "r"
  unless f.terms r == [f.d.err] && (f.inputs r).isEmpty &&
      f.e.diagnostic f.d [⟨1, r.active⟩] 1 == some [] do throw "error visibility"
  unless f.terms (← f.compare "es") == [f.d.eof] do throw "action-independent EOF"

def recovery (f : Fixture) : Except String Unit := do
  let err := f.d.err
  let bang := f.code '!'
  let [s] := f.e.live err (← f.compare "s" 1) | throw "missing recovery fork"
  let [.reduce i, .reduce j] := choices f.e.control s err | throw "wrong error reductions"
  let cp := fun k => Checkpoint.mk s 13 (.pendingError ⟨[k], false⟩)
  let [a] := f.e.start err (cp i) bang | throw "absorption"
  let [b] := f.e.start err (cp j) bang | throw "mandatory retry"
  unless f.e.start err ⟨s, 13, .panic⟩ bang == [a, b] &&
      (f.e.start err ⟨s, 13, .pendingError ⟨[], true⟩⟩ bang).isEmpty do throw "invalid saved shift"
  let [p, q] := f.e.live err (← f.compare "sp" 1) | throw "missing panic candidate"
  let [pa] := f.e.start err ⟨p, 13, .panic⟩ bang | throw "panic absorption"
  let [shallow] := f.e.advance p.tail err | throw "no shallower candidate"
  let [done] := f.e.advance pa (f.code 'a') | throw "unfinished recovery"
  unless pa != shallow && f.e.unwind err done == [pa] do throw "wrong recovery depth"
  for x in [Snapshot.mk (some a) [cp j] 13 [bang], ⟨some pa, [⟨q, 13, .panic⟩], 13, [bang]⟩] do
    unless SavedActions.live f.e err x == f.e.live err x do throw "direct recovery actions disagree"
    unless f.inputs x == bytes "ab" && !f.e.canAccept f.d x do throw "retry or absorption"
    let [saved] := x.saved | throw "expected one saved choice"
    let afterB := {x with buffer := [bang, f.code 'b']}
    unless (f.e.restore err afterB saved).any (fun v => f.e.shifts v f.d.eof) do
      throw "replay missed saved b"
    unless (f.e.restore err {x with buffer := [bang, bang]} saved).isEmpty do
      throw "recovery restarted while replaying"
  unless (f.e.unwind err [(0, 0)]).isEmpty do throw "popped virtual bottom"

def nested (f : Fixture) : Except String Unit := do
  let x ← f.compare "sxtp"
  let [early, late] := x.saved.filter Checkpoint.pending | throw "missing nested checkpoints"
  unless early.index == 2 && late.index == 4 && (f.e.live f.d.err x).length == 4 &&
      f.inputs x == bytes "abc" && f.e.canAccept f.d x &&
      f.inputs {x with saved := [late]} == bytes "ab" &&
      !f.e.canAccept f.d {x with saved := [late]} &&
      f.inputs {x with saved := [early]} == bytes "ac" &&
      f.e.canAccept f.d {x with saved := [early]} do throw "nested replay"
  let (buf, queue) ← f.paused "sxtp"
  let mut jobs := queue
  for answer in ["abc", "bc", "c", ""] do
    let now := Online.snapshot buf jobs
    unless f.inputs now == bytes answer && f.e.canAccept f.d now do throw "wrong DFS remainder"
    let b := f.code 'b'
    let next ← f.resumeJobs jobs [[], [b]] 2
    unless f.e.canAccept f.d (Online.snapshot (buf ++ [b]) next) == answer.contains 'b' do
      throw "extension resurrected a branch"
    jobs ← f.resumeJobs jobs.tail []
  unless jobs.isEmpty do throw "discarded context still active"

def counterexample (f : Fixture) : Except String Unit := do
  let rejected ← f.compare "t"
  unless rejected.active.isNone && f.terms rejected == [] do throw "unreachable prefix"
  let x ← f.compare "a"
  let t := f.code 't'
  let check := fun region => Trap.check f.p.source f.rows region f.d x t
  unless f.terms x == [t] && check (Trap.discover f.p.source f.rows) && !check [] &&
      !check (List.range f.p.source.states.size) do throw "no-completion certificate"
  for text in ["at", "aty", "atyy"] do
    unless f.terms (← f.compare text) == [f.code 'y'] do throw "non-accepting loop"
  unless f.e.canAccept f.d (← f.compare "b") do throw "reachable EOF"

-- Deliberately present a damaged physical row with its original logical
-- metadata. These tests use the query decoder directly.
def rejectLayout (f : Fixture) : Except String Unit := do
  let p := f.p
  let bad := fun q => (Layout.verify q).isOk
  if bad {p with lengths := p.lengths.pop} then throw "missing rule width"
  if let some flat := p.flat then
    if bad {p with flat := some {flat with gotos := {flat.gotos with cells := flat.gotos.cells.pop}}}
      then throw "missing goto"
    if flat.sparse then
      if bad {p with flat := some {flat with terms := {flat.terms with keys := #[]}}}
        then throw "missing sparse keys"
    else if bad {p with flat := some {flat with terms := {flat.terms with cells := flat.terms.cells.pop}}}
      then throw "missing dense key"
  else if let some d := p.direct then
    if bad {p with direct := some {d with gotos := d.gotos.pop}} then throw "missing packed goto"
    if bad {p with direct := some {d with actions := d.actions.pop}} then throw "missing packed key"
  if !p.steps.isEmpty && bad {p with steps := p.steps.pop} then throw "truncated chain"

def run (f : Fixture) (name : String) : Except String Unit := do
  match name with
  | "buffered" =>
    f.buffered
    f.recovery
  | "nested" => f.nested
  | "no_completion" => f.counterexample
  | "error_depth" =>
    let x ← f.compare "y"
    let [u] := f.e.live f.d.err x | throw "expected one prefix"
    let depth := depthReport f.p.source f.e.table f.e.rank
    -- Four empty reductions on error alone. One more ordinary token
    -- would still underestimate this probe. The actual columns suffice.
    let outcomes := f.e.explore u f.d.err
    let limit := 1 + f.e.rank.cost f.e.table (x.buffer ++ [f.d.err])
    unless (f.terms x).contains f.d.err &&
        outcomes.any (fun v => depth.bound 2 < v.stack.length) do
      throw "expected a synthetic error probe outside the ordinary bound"
    unless limit == 8 && outcomes.any (fun v => v.stack.length == limit) &&
        outcomes.all (fun v => v.stack.length ≤ limit) do
      throw "incorrect column-specific budget"
  | "byte_fallback" =>
    let x ← f.compare "a"
    unless f.c.empty == some f.c.fallback && f.inputs x == List.range 256 &&
        !(f.terms x).contains f.c.fallback do throw "uninhabited byte fallback"
    for text in ["b", "def"] do
      unless (f.terms (← f.compare text)).isEmpty do throw "impossible byte class"
    unless f.inputs (← f.compare "c") == (List.range 256).erase 'a'.toNat do throw "negation"
  | "merged_byte_fallback" =>
    unless f.c.empty.isNone && f.code 'Z' == f.c.fallback &&
        f.inputs (← f.compare "") == bytes "Z" do throw "merged fallback"
  | "scalar_fallback" =>
    let y ← f.compare "y"
    unless f.c.empty == some f.c.fallback && f.terms (← f.compare "x") == [f.d.eof] &&
        [0xd7ff, 0xe000, 0x10ffff].all (fun i => f.e.canFeed f.d y f.c (.code i)) &&
        [0xd800, 0xdfff, 0x110000].all (fun i => !Classifier.Input.legal f.g (.code i))
      do throw "scalar boundaries"
  | "last_scalar" =>
    let x ← f.compare ""
    unless f.terms x == [f.c.fallback] && f.e.canFeed f.d x f.c (.code 0x10ffff) &&
        !f.e.canFeed f.d x f.c (.code 0x10fffe) do throw "last scalar"
  | "precedence" =>
    unless f.inputs (← f.compare "x") == bytes "ab" do throw "fixed lookahead"
  | "ambiguity" =>
    let x ← f.compare "1n+n+n"
    let (buf, jobs) ← f.paused "1n+n+n"
    let other := Online.snapshot buf (← f.resumeJobs jobs.tail [])
    unless f.inputs x == bytes "+" && f.e.canAccept f.d x && f.e.canAccept f.d other do
      throw "lost accepting alternative at a certified ambiguity"
    let short ← f.compare "2pbc"
    unless f.inputs short == bytes "xy" && (f.inputs {short with saved := []}).length == 1 do
      throw "distinguishable alternatives sharing a prefix"
  | "caller_priorities" =>
    unless f.inputs (← f.compare "px") == bytes "abc" &&
        f.inputs (← f.compare "qx") == bytes "ab" do throw "wrong caller"
  | "checkpoint" =>
    let x ← f.compare "sxxxxxxxxxxxxxxxx;"
    unless f.inputs x == bytes "ab" && f.inputs {x with saved := []} == bytes "a" do
      throw "right recursion"
  | "unused_pattern" =>
    let x ← f.compare ""
    let feed := fun p => f.e.canFeed f.d x f.c (.matchesPatterns p)
    unless !feed (fun _ => true) && feed (· == 1) && !feed (fun _ => false) do
      throw "first match"
    let ids := List.range f.g.ir.owners.size
    let seen := ids.map fun i => Classifier.custom f.c (· == i)
    unless (List.range f.d.terms).all seen.contains && Classifier.represented f.g f.d.terms &&
        !Classifier.represented f.g (f.d.terms + 1) do throw "missing symbolic class"
  | "dfs_dense" | "dfs_sparse" =>
    f.rejectLayout
    unless f.inputs (← f.compare "p") == bytes "x" && f.e.canAccept f.d (← f.compare "px") &&
        f.inputs (← f.compare "x" 1) == bytes "xy" do throw "forked table"
    let (buf, jobs) ← f.paused "xx" 1
    let next ← f.resumeJobs jobs.tail []
    let a := Online.snapshot buf jobs
    let b := Online.snapshot buf next
    unless a.active == b.active && f.e.canAccept f.d b do
      throw "equal-stack siblings must remain independently discardable"
  | "dfs_packed" | "dfs_folded" =>
    f.rejectLayout
    unless f.inputs (← f.compare "abcd") == bytes "e" &&
        f.inputs (← f.compare "abcdex,x") == bytes ",z" &&
        f.e.canAccept f.d (← f.compare "abcdex,xz") do throw "chain offset or separated append"
  | "real-fork" | "eof-fork" =>
    unless f.inputs (← f.compare "ax") == bytes "dxyz" && !f.e.canAccept f.d (← f.pause "ax") &&
        f.e.canAccept f.d (← f.compare "bx") do throw "shared lookahead"
  | "counted" =>
    unless f.inputs (← f.compare "1") == bytes "0123456789" &&
        f.inputs (← f.compare "12") == bytes "0123456789;" &&
        f.e.canAccept f.d (← f.compare "12;") do throw "counted boundary"
  | _ => throw s!"unknown query fixture {name}"

end Fixture

def main (args : List String) : IO Unit := do
  for arg in args do
    let some name := (System.FilePath.mk arg).fileStem | throw (IO.userError arg)
    let f ← IO.ofExcept (Fixture.read (← IO.FS.readFile arg))
    if let .error msg := f.run name then throw (IO.userError s!"{name}: {msg}")
  IO.println s!"Checked query answers on {args.length} generated tables"
