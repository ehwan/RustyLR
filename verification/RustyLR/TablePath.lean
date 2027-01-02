import RustyLR.Alignment
import RustyLR.DFSTables
import RustyLR.MergeOrder

/-! Pushdown correspondence from the folded machine, through both sides
    of optional lookahead sharing, to the table the iterator actually uses. -/
namespace RustyLR.DFS

def letters (s : Encoding.Source) := s.terminals + 2 + s.starts

def symbol (s : Encoding.Source) (k : Nat) : Encoding.Symbol :=
  if k < s.terminals then (0, k)
  else if k = s.terminals then (1, 0)
  else if k = s.terminals + 1 then (2, 0)
  else (3, k - (s.terminals + 2))

def control (s : Encoding.Source) (rows : Array Encoding.State) :=
  Lookahead.machine (Lookahead.ordinary s.rules rows) (symbol s) true

theorem framed {s : Encoding.Source} {branch : Nat} {tokens : List Nat} {c : Config}
    (ok : initial s branch tokens = some c) : Alphabet (letters s) c.input := by
  unfold initial at ok
  split at ok
  · rename_i dom
    obtain rfl := Option.some.inj ok
    simp only [Alphabet, letters, List.mem_cons, List.mem_append, List.not_mem_nil, or_false]
    simp only [Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true] at dom
    rintro t (rfl | h | rfl)
    · omega
    · have in_range := dom.2 t h
      omega
    · omega
  · contradiction

def visible (count alphabet : Nat) (t : Machine) : Table :=
  let entries := (Array.range count).flatMap fun i =>
    (Array.range alphabet).filterMap fun a =>
      let cell := t.lookup (i, 0) a
      if !cell.plan.shift && cell.plan.rules.isEmpty then none else some (Entry.mk (i, 0) a cell)
  ⟨entries, t.rule, t.goto⟩

/-- The domain candidate only guides the check. Every enabled action in
    every active source row is independently checked by Alignment. -/
def domain (s : Encoding.Source) (rows : Array Encoding.State) (t : Machine) : Domain :=
  let bound := rows.foldl (fun n r => n + r.gotos.size) 0
  ⟨rows.size, letters s, Ranking.reachability (visible rows.size (letters s) t) bound⟩

/-- Use the same termination check on ordinary LR programs as on the
    decoded iterator. Verify the sparse enumeration against live moves
    before applying the ranking theorem. -/
def terminating (s : Encoding.Source) (rows : Array Encoding.State) : Bool :=
  let t := control s rows
  let cells := visible rows.size (letters s) t
  let rank := Ranking.synthesize cells (rows.foldl (fun n r => n + r.gotos.size) 0)
  let same := Alignment.mk ⟨rows.size, letters s, rank⟩ t cells.indexed id
  rank.checks cells && same.check

def Terminates (s : Encoding.Source) (rows : Array Encoding.State) : Prop :=
  ∀ input, Alphabet (letters s) input → ∃ n, covered (control s rows) n ⟨[(0, 0)], input, []⟩ = true

theorem terminating_sound {s : Encoding.Source} {rows : Array Encoding.State}
    (ok : terminating s rows = true) : Terminates s rows := by
  intro input valid
  simp only [terminating, Table.indexed_eq, Bool.and_eq_true] at ok
  obtain ⟨rank, same⟩ := ok
  obtain ⟨n, bound⟩ := Ranking.complete rank ⟨[(0, 0)], input, []⟩ .root
  have start := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp same).2).1
  exact ⟨n, Alignment.covers same n _ (Domain.root (of_decide_eq_true start)) valid bound⟩

abbrev Maps := List (Array (Option Position))

private def follow (maps : Maps) (q : Position) : Position :=
  maps.foldl (fun pos f => (f[pos.1]?.join).getD (0, 0)) q

structure Route where
  bypassed : Array Encoding.State
  folded : Array Encoding.State
  ordinary : Maps
  sharing : Option Lookahead.Sharing

def align (s : Encoding.Source) (rows : Array Encoding.State) (src dst : Machine)
    (maps : Maps) : Alignment := ⟨domain s rows src, src, dst, follow maps⟩

-- Reuse the predecessor graph of each DFS alignment. An expected
-- nonterminal can be visible even when no reduction uses its goto.
def Alignment.observes (r : Alignment) (terms nts : Nat) :=
  terms + 2 ≤ r.d.letters &&
  {r.d with letters := nts}.all fun q k =>
    (r.src.goto q.1 k).isSome == (r.dst.goto (r.rename q).1 k).isSome

def queryIndex (terms : Nat) (t : Encoding.Symbol) :=
  if t.1 == 0 then t.2 else terms + (t.1 - 1)

-- A nonempty report must start on a query column. Lookahead sharing
-- may change the witnessing column while retaining the reported goto.
def queryColumns (terms : Nat) (key : Nat → Encoding.Symbol) (m : Lookahead.Model) (b : Bool) :=
  (Lookahead.entries (if b then m.rows else m.before)).all fun (_, t, i) =>
    queryIndex terms t < terms + 2 && key (queryIndex terms t) == t && i < m.rules.size

def Route.check (r : Route) (s : Encoding.Source) (out : Table) : Bool :=
  let before := control s r.folded
  let verify := fun (a : Alignment) => a.check && a.observes s.terminals s.nonterms
  match r.sharing with
  | none => verify (align s r.folded before out.indexed r.ordinary)
  | some u =>
    match Lookahead.prepare s.rules u.proposal with
    | .error _ => false
    | .ok mid =>
      verify (align s r.folded before (Lookahead.machine mid (symbol s) false) r.ordinary) &&
      verify (align s mid.rows (Lookahead.machine mid (symbol s) true) out.indexed
        [u.proposal.image, u.compression.image]) &&
      (queryColumns s.terminals (symbol s) mid false && queryColumns s.terminals (symbol s) mid true)

theorem Route.sound {r : Route} {s : Encoding.Source} {out : Table}
    (sharing : ∀ u ∈ r.sharing, u.Valid s)
    (ok : r.check s out = true) :
    Correspond (control s r.folded) out.machine (letters s) := by
  rw [← out.indexed_eq]
  simp only [Route.check] at ok
  cases h : r.sharing with
  | none =>
    simp only [h] at ok
    exact Alignment.sound (Bool.and_eq_true_iff.mp ok).1
  | some u =>
    obtain ⟨mid, built, _, _, ordered, _⟩ := sharing u h
    simp only [h, built, Bool.and_eq_true] at ok
    have across : Correspond (Lookahead.machine mid (symbol s) false)
        (Lookahead.machine mid (symbol s) true) (letters s) :=
      fun input _ => ordered (symbol s) input
    exact Correspond.trans (Alignment.sound ok.1.1.1) (across.trans (Alignment.sound ok.1.2.1))

def Route.checkRows (r : Route) (s : Encoding.Source) (m : Encoding.Logical) : Except String Unit :=
  if r.check s (table s (reference m)) then .ok ()
  else .error "unproven LR stack correspondence"

def Route.checkLayout (r : Route) (p : Encoding.Payload) : Except String Unit := do
  r.checkRows p.source (← Encoding.logical p)

/-- Includes failed searches, explicit rule IDs, duplicate successes,
    ordered conflicts and all legal starts. The depth is arbitrary. -/
def Route.Realized (r : Route) (p : Encoding.Payload) : Prop :=
  ∃ m, Encoding.logical p = .ok m ∧ decodeProgram p m = .ok (reference m) ∧
    Correspond (control p.source r.folded) (machine p.source (reference m)) (letters p.source)

theorem Route.realized {r : Route} {p : Encoding.Payload}
    (sharing : ∀ u ∈ r.sharing, u.Valid p.source)
    (dfs : verify p = .ok ()) (ok : r.checkLayout p = .ok ()) : r.Realized p := by
  obtain ⟨m, hm, _, decoded, _⟩ := verify_sound dfs
  refine ⟨m, hm, (check_sound decoded).2.2.2, ?_⟩
  simp only [checkLayout, hm, bind, Except.bind, checkRows] at ok
  split at ok
  · exact Route.sound sharing (by assumption)
  · contradiction

/-- The prefix and incremental theorems can now use paths from the
    pre-pruning machine with its original row IDs, even after a merge. -/
theorem Route.ordered {r : Route} {p : Encoding.Payload}
    (sim : r.Realized p) (orderOK : Ordered p)
    {branch : Nat} {tokens : List Nat} {c : Config}
    (framing : initial p.source branch tokens = some c) :
    ∃ m rows n, Encoding.logical p = .ok m ∧ decodeProgram p m = .ok rows ∧
      (∀ d ≥ n, paths (control p.source r.folded) d c = paths (control p.source r.folded) n c) ∧
      ∀ w, let results := paths (control p.source r.folded) n c
           let parser := machine p.source rows
           Agrees results (observe parser w c) ∧
           (∀ chunks : List (List Nat), chunks.flatten = c.input →
             Agrees results (Chunks.observe parser w c chunks)) ∧
           Chunks.Online parser w c := by
  obtain ⟨m, hm, _, corr⟩ := sim
  obtain ⟨m', rows, hm', _, decoded, result⟩ := orderOK
  rw [hm] at hm'
  cases hm'
  obtain ⟨n, _, stable, answers⟩ := result branch tokens c framing
  refine ⟨m, rows, n, hm, decoded, ?_, ?_⟩
  all_goals
    have valid := framed framing
    unfold initial at framing
    split at framing
    case isFalse =>
      contradiction
    obtain rfl := Option.some.inj framing
    have eq := corr _ valid
  · exact fun d le => (eq d).trans ((stable d le).trans (eq n).symm)
  · rw [eq n]
    exact answers

end RustyLR.DFS
