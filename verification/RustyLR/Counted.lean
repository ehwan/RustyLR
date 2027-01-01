import RustyLR.Encoding
import RustyLR.Values

/-! Equivalence of a private deterministic LR region and a bounded counter.
    Only the first terminal enters the region. Returning hands the *same*
    lookahead and the completed list to the unchanged exterior parser. -/
namespace RustyLR.Counted
open Lean Encoding

structure Field where
  entry : Nat
  key : Nat
  nt : Nat
  keep : Bool
  min : Nat
  max : Nat
  exit : Nat
  early : Nat
  openRow : Nat
  failedReturns : Array Nat
  deriving FromJson, ToJson, BEq, Inhabited

structure Plan where
  fields : Array Field
  image : Array (Option Nat)
  actions : Words
  gotos : Words
  accepting : Words
  count : Nat
  deriving FromJson, ToJson

-- An occurrence number identifies an arbitrary token, not just its class.
-- Concatenation is evaluated in the original production order.
inductive Value where
  | empty
  | token (i : Nat)
  | pending (xs : List Nat)
  | vec (xs : List Nat)
  deriving DecidableEq, Inhabited

-- State, offset within a compressed shift chain, and semantic value.
abbrev Stack := List (Nat × Nat × Value)

structure Region where
  source : Source
  image : Array (Option Nat)
  rules : Array (Option (Nat × GrammarEvidence.Production))
  field : Field

def terminal (f : Field) (i : Nat) : Value := if f.keep then .token i else .empty

def reduce (p : GrammarEvidence.Production) (args : List Value) : Option Value := do
  guard (p.rhs.all (·.steps.isEmpty))
  match p.action, args with
  | "None", xs => guard (xs.all (· == .empty)); return .empty
  | "VecEmpty", [] => return .vec []
  | "VecInit(0)", [.token i] => return .vec [i]
  | "VecCollect", xs => return .vec (← xs.mapM fun x =>
      match x with | .token i => some i | _ => none)
  | "VecConcat", [.vec xs,.vec ys] => return .vec (xs ++ ys)
  | "Identity(0)", [.vec xs] => return .vec xs
  | _, _ => none

inductive Event where
  | miss
  | leave (value : Value)
  | shift (stack : Stack)
  deriving DecidableEq

def symbol (s : Source) (key : Nat) : Symbol :=
  if key < s.terminals then (0,key)
  else if key == s.terminals then (1,0)
  else if key == s.terminals+1 then (2,0)
  else (3,key-s.terminals-2)

/-- Run one lookahead on top of an arbitrary untouched caller stack.
    None rejects the certificate, including exhausted fuel. It never
    stands for a syntax error. -/
def simulate (r : Region) (n k : Nat) : Nat → Stack → Option (Event × Option Stack)
  | 0, _ | _, [] => none
  | fuel+1, (q,offset,v)::tail => do
    let row ← r.source.states[q]?
    let f := r.field
    -- An ordinary empty path can share reduction-only rows.
    guard (q != f.entry && q != f.exit &&
      (r.image[q]? == some none || (row.shifts.isEmpty && row.gotos.isEmpty)))
    let t := symbol r.source k
    let stack := (q,offset,v)::tail
    if let some c := row.chain then
      let some (expected, push) := c.steps[offset]? | none
      guard (push == f.keep)
      if t != expected then return (.miss, if fuel+1 == 512 then none else some stack)
      let (dst,next) := if offset+1 == c.steps.size then (c.dst,0) else (q,offset+1)
      return (.shift ((dst,next,terminal f n)::stack), none)
    guard (offset == 0)
    if let some e := row.shifts.find? (·.term == t) then
      guard (e.push == f.keep)
      return (.shift ((e.dst,0,terminal f n)::stack), none)
    let some cell := row.reductions.find? (·.term == t)
      | return (.miss, if fuel+1 == 512 then none else some stack)
    let #[id] := cell.rules | none
    let (lhs,prod) ← r.rules[id]?.join
    let len := prod.rhs.size
    let (base,k₀,u)::rest := stack.drop len | none
    let row ← r.source.states[base]?
    let g ← row.gotos.find? (·.nt == lhs)
    let result ← reduce prod ((stack.take len).reverse.map (·.2.2))
    guard ((result != .empty) == f.keep && (!f.keep || g.push))
    if lhs == f.nt then
      guard (base == f.entry && rest.isEmpty && g.dst == f.exit)
      let exit ← r.source.states[f.exit]?
      -- A real lookahead commits the private reductions before a miss in
      -- the caller. EOF planning can fail without changing the stack.
      let returned := k < r.source.terminals || exit.shifts.any (·.term == t) || exit.reductions.any (·.term == t)
      return ((if returned then .leave result else .miss), none)
    simulate r n k fuel ((g.dst,0,result)::(base,k₀,u)::rest)

def handoff (r : Region) (n k : Nat) (v : Value) : Event :=
  let t := symbol r.source k
  let row := r.source.states[r.field.exit]!
  if r.field.min ≤ n && (r.field.failedReturns.contains k ||
      row.shifts.any (·.term == t) || row.reductions.any (·.term == t))
    then .leave v else .miss

def result (f : Field) (n : Nat) : Value :=
  if f.keep then .vec (List.range n) else .empty

def exterior (r : Region) (n k : Nat) := handoff r n k (result r.field n)

def alphabet (s : Source) := List.range (s.terminals+2+s.starts)

-- An expected symbol either shifts here or must be tested in the
-- unchanged caller. A failed return has no action there.
inductive Probe where
  | shift
  | delegate
  | miss
  deriving DecidableEq

def probe (r : Region) (k : Nat) : Event → Probe
  | .shift _ => .shift
  | .miss => .miss
  | .leave _ =>
    let row := r.source.states[r.field.exit]!
    let t := symbol r.source k
    if row.shifts.any (·.term == t) || row.reductions.any (·.term == t)
      then .delegate else .miss

def expected (r : Region) (n k : Nat) : Probe :=
  if n < r.field.max && k == r.field.key then .shift
  else probe r k (handoff r n k .empty)

-- Partial private reductions may change the stack before the error.
-- Check all terminal queries at that stack, including EOF.
def diagnostics (r : Region) (n : Nat) (s : Stack) : Bool :=
  (alphabet r.source).all fun k =>
    decide ((simulate r n k 512 s).map (fun x => probe r k x.1) = some (expected r n k))

def step (r : Region) (n k fuel : Nat) (s : Stack) : Option Event := do
  let (e,miss) ← simulate r n k fuel s
  if let some row := miss then
    guard (k ≥ r.source.terminals || diagnostics r n row)
  return e

def agrees (r : Region) (s : Stack) (n : Nat) (more : Bool) : Bool :=
  (alphabet r.source).all fun k =>
    (more && k == r.field.key) || step r n k 512 s == some (exterior r n k)

def walk (r : Region) : Nat → Nat → Stack → Bool
  | 0,n,s => agrees r s n false
  | fuel+1,n,s =>
    agrees r s n true &&
      match step r n r.field.key 512 s with
      | some (.shift next) => walk r fuel (n+1) next
      | _ => false

/-- At each positive length, querying the private LR stack makes the same
    decision as querying its projected row, even before the minimum. -/
theorem probe_sound {r : Region} {n fuel k : Nat} {s : Stack}
    (ok : walk r fuel n s = true) (bound : n + fuel = r.field.max)
    (legal : k ∈ alphabet r.source) :
    (step r n k 512 s).map (probe r k) = some (expected r n k) := by
  have eq : probe r k (exterior r n k) = probe r k (handoff r n k .empty) := by
    unfold exterior handoff
    dsimp
    split <;> rfl
  cases fuel with
  | zero =>
    have h : ¬ n < r.field.max := by omega
    simp only [walk, agrees, List.all_eq_true] at ok
    have ev : step r n k 512 s = some (exterior r n k) := by simpa using ok k legal
    simp [expected, h, ev, eq]
  | succ fuel =>
    have h : n < r.field.max := by omega
    simp only [walk, Bool.and_eq_true, agrees, List.all_eq_true] at ok
    by_cases key : k = r.field.key
    · subst k
      obtain ⟨_,next⟩ := ok
      split at next <;> try contradiction
      rename_i s' ev
      simp [expected, h, ev, probe]
    · have ev : step r n k 512 s = some (exterior r n k) := by
        simpa [key] using ok.1 k legal
      simp [expected, key, ev, eq]

/-- A rejected real token may already have triggered private reductions.
    The resulting diagnostics still agree on each class. -/
theorem miss_sound {r : Region} {n bad k : Nat} {s failed : Stack}
    (ok : step r n bad 512 s = some .miss)
    (trace : simulate r n bad 512 s = some (.miss, some failed))
    (real : bad < r.source.terminals) (legal : k ∈ alphabet r.source) :
    (simulate r n k 512 failed).map (fun x => probe r k x.1) = some (expected r n k) := by
  have h : diagnostics r n failed = true := by
    by_cases h : diagnostics r n failed = true
    · exact h
    · simp [step, trace, Nat.not_le.mpr real, h, guard] at ok
      contradiction
  unfold diagnostics at h
  exact of_decide_eq_true (List.all_eq_true.mp h k legal)

-- Replay the actual private LR stack up to a split in the input.
def advance (r : Region) : Nat → Nat → Stack → Option Stack
  | 0, _, s => some s
  | m+1, n, s => do
    let .shift next ← step r n r.field.key 512 s | none
    advance r m (n+1) next

theorem advance_sound {r : Region} {n fuel m : Nat} {s : Stack}
    (ok : walk r fuel n s = true) (bound : m ≤ fuel) :
    ∃ next, advance r m n s = some next ∧ walk r (fuel-m) (n+m) next = true := by
  induction m generalizing n fuel s with
  | zero => exact ⟨s,rfl,by simpa using ok⟩
  | succ m ih =>
    cases fuel with
    | zero => omega
    | succ fuel =>
      simp only [walk, Bool.and_eq_true] at ok
      obtain ⟨_,next⟩ := ok
      split at next <;> try contradiction
      rename_i s' ev
      obtain ⟨q,e,w⟩ := ih next (by omega)
      exact ⟨q,by simp [advance,ev,e],by simpa [show n+1+m=n+(m+1) by omega] using w⟩

/-- At a chunk boundary the count is retained. Both a miss and a handoff
    leave the lookahead unconsumed. A handoff records the actual value of
    the last private reduction, including the order of token occurrences. -/
inductive Trace where
  | pending (n : Nat)
  | stop (n : Nat) (look : Nat) (returned : Option Value)
  deriving DecidableEq

def finish (n k : Nat) : Event → Option Trace
  | .leave v => some (.stop n k (some v))
  | .miss => some (.stop n k none)
  | .shift _ => none

def original (r : Region) : List Nat → Nat → Stack → Option Trace
  | [], n, _ => some (.pending n)
  | k::ks, n, s => do
    match ← step r n k 512 s with
    | .shift next => original r ks (n+1) next
    | e => finish n k e

def counter (r : Region) : List Nat → Nat → Option Trace
  | [], n => some (.pending n)
  | k::ks,n =>
    if n < r.field.max && k == r.field.key then counter r ks (n+1)
    else finish n k (exterior r n k)

theorem walk_sound {r : Region} {n fuel : Nat} {s : Stack}
    (ok : walk r fuel n s = true) (bound : n+fuel = r.field.max)
    (input : List Nat) (legal : ∀ k ∈ input, k ∈ alphabet r.source) :
    original r input n s = counter r input n := by
  induction input generalizing n fuel s with
  | nil => rfl
  | cons k ks ih =>
    have hk := legal k (by simp)
    have rest : ∀ i ∈ ks, i ∈ alphabet r.source := fun i h => legal i (by simp [h])
    have stopped : exterior r n k = .leave (result r.field n) ∨ exterior r n k = .miss := by
      unfold exterior handoff
      dsimp
      split <;> simp
    cases fuel with
    | zero =>
      have top : ¬ n < r.field.max := by omega
      simp only [walk, agrees, List.all_eq_true] at ok
      have eq : step r n k 512 s = some (exterior r n k) := by simpa using ok k hk
      rcases stopped with e|e <;> simp [original,counter,top,eq,e]
    | succ fuel =>
      have more : n < r.field.max := by omega
      simp only [walk, Bool.and_eq_true, agrees, List.all_eq_true] at ok
      by_cases h : k = r.field.key
      · subst k
        obtain ⟨_,next⟩ := ok
        split at next <;> try contradiction
        rename_i s' eq
        simp [original,counter,more,eq,ih next (by omega) rest]
      · have eq : step r n k 512 s = some (exterior r n k) := by
          simpa [h] using ok.1 k hk
        rcases stopped with e|e <;> simp [original,counter,h,eq,e]


/-- The private frame stores a live count only in the two query rows.
    At the upper bound the ordinary exit is already on the caller stack. -/
inductive Cursor where
  | early (offset : Nat)
  | ready (offset : Nat)
  | full

def project (f : Field) (n : Nat) : Cursor :=
  if n == f.max then .full else if n < f.min then .early n else .ready n

-- A pending list can occupy the terminal slot or a short inline array.
-- The capacity affects allocation timing only. The counter determines
-- which slots are live and every handoff sees the full ordered list.
def pack (f : Field) (cap n : Nat) (xs : List Nat) : Value :=
  if n < f.min ∧ n ≤ cap then .pending xs else .vec xs

def stored (f : Field) (cap n : Nat) : Value :=
  if f.keep then pack f cap n (List.range n) else .empty

def append (f : Field) (cap n : Nat) : Value → Value
  | .empty => .empty
  | .token i => .vec [i,n]
  | .pending xs => pack f cap (n+1) (xs ++ [n])
  | .vec xs => .vec (xs ++ [n])

theorem stored_step (f : Field) (cap n : Nat) :
    append f cap n (stored f cap n) = stored f cap (n+1) := by
  by_cases first : n < f.min ∧ n ≤ cap
  · cases h : f.keep <;> simp [stored, pack, first, h, append, List.range_succ]
  · have next : ¬ (n + 1 < f.min ∧ n + 1 ≤ cap) := by omega
    cases h : f.keep <;> simp [stored, pack, first, next, h, append, List.range_succ]

theorem stored_exit (f : Field) (cap : Nat) {n : Nat} (bound : f.min ≤ n) :
    stored f cap n = result f n := by
  simp [stored, pack, result, Nat.not_lt.mpr bound]

theorem handoff_value (r : Region) (cap n k : Nat) :
    handoff r n k (stored r.field cap n) = exterior r n k := by
  by_cases h : r.field.min ≤ n
  · rw [stored_exit _ _ h]; rfl
  · simp [handoff, exterior, h]

def drive (r : Region) (cap : Nat) : List Nat → Cursor → Value → Option Trace
  | [], .early n, _ | [], .ready n, _ => some (.pending n)
  | [], .full, _ => some (.pending r.field.max)
  | k::_, .full, v => finish r.field.max k (handoff r r.field.max k v)
  | k::ks, .early n, v =>
    if k == r.field.key then drive r cap ks (project r.field (n+1)) (append r.field cap n v)
    else finish n k .miss
  | k::ks, .ready n, v =>
    if k == r.field.key then drive r cap ks (project r.field (n+1)) (append r.field cap n v)
    else finish n k (handoff r r.field.max k v)

/-- The projected driver carries the value it has built so far. The proof
    covers any capacity for the inline prefix, including a single token. -/
theorem projection_sound (r : Region) (input : List Nat) (cap : Nat) {n : Nat}
    (bound : n ≤ r.field.max) :
    counter r input n = drive r cap input (project r.field n) (stored r.field cap n) := by
  induction input generalizing n with
  | nil =>
    by_cases h : n = r.field.max
    · subst n; simp [project, counter, drive]
    by_cases lo : n < r.field.min <;> simp [project, h, lo, counter, drive]
  | cons k ks ih =>
    by_cases h : n = r.field.max
    · subst n; simp [project, counter, drive, handoff_value]
    have lt : n < r.field.max := by omega
    have next := ih (n := n+1) (by omega)
    rw [counter]
    by_cases lo : n < r.field.min
    · have eq : project r.field n = .early n := by simp [project,h,lo]
      have miss : exterior r n k = .miss := by simp [exterior,handoff,Nat.not_le.mpr lo]
      simp [eq, drive, lt, next, miss, stored_step]
    · have eq : project r.field n = .ready n := by simp [project,h,lo]
      have same : handoff r r.field.max k (stored r.field cap n) = exterior r n k := by
        have a : r.field.min ≤ n := by omega
        have b : r.field.min ≤ r.field.max := by omega
        simp [exterior, handoff, a, b, stored_exit _ _ a]
      simp [eq, drive, lt, next, same, stored_step]

/-- A matching literal and a scalar scan over a discarded field can each
    advance several shifts before publishing the state at the next boundary. -/
theorem skip_counter (r : Region) (input : List Nat) {n m : Nat}
    (bound : n + m ≤ r.field.max) :
    counter r (List.replicate m r.field.key ++ input) n = counter r input (n + m) := by
  induction m generalizing n with
  | zero => simp
  | succ m ih =>
    have lt : n < r.field.max := by omega
    have eq := ih (n := n+1) (by omega)
    rw [List.replicate_succ, List.cons_append, counter]
    simp [lt, eq, show n+1+m = n+(m+1) by omega]

theorem skip_sound {r : Region} {n m fuel : Nat} {s : Stack}
    (ok : walk r fuel n s = true) (endAt : n + fuel = r.field.max)
    (bound : n + m ≤ r.field.max) (input : List Nat) (cap : Nat)
    (legal : ∀ k ∈ List.replicate m r.field.key ++ input, k ∈ alphabet r.source) :
    original r (List.replicate m r.field.key ++ input) n s =
      drive r cap input (project r.field (n + m)) (stored r.field cap (n + m)) :=
  (walk_sound ok endAt _ legal).trans ((skip_counter r input bound).trans
    (projection_sound r input cap bound))

def privateGroup (n : GrammarEvidence.Nonterminal) : Bool :=
  n.pattern == some "Group" && !n.root && !n.boxed

def privateRules (v : Values.Snapshot) := Id.run do
  let mut rules := #[]
  for i in [:v.ir.nts.size] do
    let n := v.ir.nts[i]!
    for p in n.rules do
      rules := rules.push (if privateGroup n then some (i,p) else none)
  return rules

def region (g : Values.Snapshot) (s : Source) (p : Plan) (f : Field) : Region :=
  ⟨s,p.image,privateRules g,f⟩

def start (r : Region) : Stack :=
  let f := r.field
  let row := r.source.states[f.entry]!
  let shift := (row.shifts.find? (·.term == (0,f.key))).getD default
  [(shift.dst,0,terminal f 0),(f.entry,0,.empty)]

def live (p : Plan) (q : Nat) : Check Nat := do
  let some (some i) := p.image[q]? | throw "missing exterior row"
  return i

def samePhase (a b : Field) :=
  a.key == b.key && a.nt == b.nt && a.min == b.min && a.max == b.max && a.exit == b.exit &&
    a.failedReturns == b.failedReturns

/-- Rebuild every cell, including misses. In particular no outside reduction
    may request a deleted goto. The target after the last shift is the
    original exit, with no counter left on the caller's stack. -/
def layout (g : Values.Snapshot) (e : Payload) (p : Plan) : Check Unit := do
  let s := e.source
  unless e.packing == "counted" && !e.hasContinuation && !e.hasDefaults &&
      s.states.size ≤ 255 && s.terminals ≤ 64 && e.width == s.terminals+2+s.starts &&
      e.ntWidth == s.nonterms && !p.fields.isEmpty && p.fields.size ≤ 8 &&
      p.image.size == s.states.size && p.count < s.states.size &&
      p.image[0]? == some (some 0) && !g.tokenBoxed &&
      g.ir.nts.all (·.merge.isNone) && (g.tokenType == "u8" || g.tokenType == "char") do
    throw "unsupported counted table"
  let mut count := 0
  let mut outside := #[]
  for i in [:s.states.size] do
    let row := s.states[i]!
    -- Only internal helpers can disappear from the expected nonterminals.
    for t in row.gotos do
      if p.image[i]!.isNone || p.image[t.dst]? == some none then
        let some nt := g.ir.nts[t.nt]? | throw "unknown counted goto"
        unless privateGroup nt do throw "deleted user nonterminal"
    unless (row.chain.isNone || p.image[i]!.isNone) &&
        row.shifts.all (fun t => t.fold == #[0,0,0] && t.term != (1,0)) &&
        row.reductions.all (·.term != (1,0)) &&
        row.gotos.all (·.fold == #[0,0,0]) do throw "chain, recovery or fold in counted table"
    for c in row.reductions do
      let #[id] := c.rules | throw "conflicting reductions"
      if row.shifts.any (·.term == c.term) then throw "competing shift"
      let some (lhs,_) := s.rules[id]? | throw "unknown reduction"
      if p.image[i]!.isSome then outside := outside.push lhs
    if let some j := p.image[i]! then
      unless j == count do throw "invalid counted renumbering"
      count := count + 1
  let mut prev : Array Field := #[]
  for f in p.fields do
    let _ ← live p f.entry
    let _ ← live p f.exit
    let atEntry := s.states[f.entry]!
    let atExit := s.states[f.exit]!
    for k in f.failedReturns do
      unless k < s.terminals && k != f.key &&
          !(atExit.shifts.any (·.term == (0,k)) || atExit.reductions.any (·.term == (0,k))) do
        throw "invalid failed return"
    let some nt := g.ir.nts[f.nt]? | throw "missing repetition"
    unless f.entry > 0 && f.entry != f.exit && f.key < s.terminals &&
        1 ≤ f.min && f.min < f.max && f.max ≤ 256 && nt.ty.isSome == f.keep &&
        atEntry.shifts.any (fun t => t.term == (0,f.key) && t.push == f.keep &&
          p.image[t.dst]? == some none) &&
        atEntry.gotos.any (fun t => t.nt == f.nt && t.dst == f.exit && (!f.keep || t.push)) &&
        atExit.gotos.isEmpty && !(atExit.shifts.isEmpty && atExit.reductions.isEmpty) &&
        !(atExit.shifts.any (·.term == (0,f.key)) || atExit.reductions.any (·.term == (0,f.key))) &&
        !prev.any (fun a => a.entry == f.entry && a.key == f.key) do
      throw "invalid counted boundary"
    if let some a := prev.find? (samePhase f) then
      unless f.early == a.early && f.openRow == a.openRow do throw "inconsistent phase"
    else
      unless f.openRow == count && f.early == count + (f.min > 1 : Bool).toNat do
        throw "invalid counter rows"
      count := f.early + 1
    prev := prev.push f
  unless count == p.count do throw "invalid counted size"
  let mut actions := Array.replicate (count * e.width) 0
  let mut gotos := Array.replicate (count * e.ntWidth) 0
  let mut accepts := #[]
  for i in [:s.states.size] do
    let some q := p.image[i]! | continue
    let row := s.states[i]!
    if row.shifts.isEmpty && row.gotos.isEmpty && row.reductions.isEmpty then
      accepts := accepts.push q
    for t in row.shifts do
      let k ← discriminant s t.term
      let dst ← match p.fields.find? (fun f => f.entry == i && f.key == k) with
        | some f => pure f.early
        | none => live p t.dst
      actions := actions.set! (q*e.width+k) (shiftWord 1 dst t.push)
    for c in row.reductions do
      let k ← discriminant s c.term
      let id := c.rules[0]!
      let (lhs,len) := s.rules[id]!
      actions := actions.set! (q*e.width+k) (reduceWord lhs len id)
    for t in row.gotos do
      unless t.nt < e.ntWidth && t.dst < p.image.size do throw "bad goto"
      if let some d := p.image[t.dst]! then
        gotos := gotos.set! (q*e.ntWidth+t.nt) (target d t.push)
      else unless p.fields.any (·.entry == i) && !outside.contains t.nt do
        throw "deleted live goto"
  for f in p.fields do
    let exit ← live p f.exit
    for k in [:e.width] do
      let shift := shiftWord 1 f.openRow f.keep
      let word := if k == f.key then shift else actions[exit*e.width+k]!
      actions := actions.set! (f.openRow*e.width+k) word
      if k == f.key then actions := actions.set! (f.early*e.width+k) shift
  unless actions == p.actions && gotos == p.gotos && accepts == p.accepting do
    throw "mismatched counted table"

def replay (r : Region) : Bool :=
  0 < r.field.max && walk r (r.field.max-1) 1 (start r)

/-- A parser suspended after any matching prefix can resume at the projected
    count. Both the next-symbol queries and every future suffix agree. -/
theorem resume_sound {r : Region} {m : Nat} (ok : replay r = true)
    (bound : 1 + m ≤ r.field.max) :
    ∃ s, advance r m 1 (start r) = some s ∧
      (∀ k ∈ alphabet r.source,
        (step r (1+m) k 512 s).map (probe r k) = some (expected r (1+m) k)) ∧
      ∀ input : List Nat, (∀ k ∈ input, k ∈ alphabet r.source) → ∀ cap : Nat,
        original r input (1+m) s =
          drive r cap input (project r.field (1+m)) (stored r.field cap (1+m)) := by
  simp only [replay, Bool.and_eq_true] at ok
  obtain ⟨s,h,next⟩ := advance_sound (m := m) ok.2 (by omega)
  refine ⟨s,h,fun _ hk => probe_sound next (by omega) hk,?_⟩
  exact fun input legal cap =>
    (walk_sound next (by omega) input legal).trans (projection_sound _ _ cap bound)

def check (g : Values.Snapshot) (e : Payload) (p : Plan) : Check Unit :=
  match layout g e p with
  | .error msg => .error msg
  | .ok () =>
    if p.fields.toList.all (fun f => replay (region g e.source p f)) then .ok ()
    else .error "counted field does not simulate LR execution"

/-- Every accepted field agrees with its LR subtrace on every finite
    suffix, including the synthesized value on handoff. The theorem starts
    immediately after the shared entry shift. -/
theorem check_sound {g : Values.Snapshot} {e : Payload} {p : Plan}
    (ok : check g e p = .ok ()) {f : Field} (present : f ∈ p.fields.toList)
    (input : List Nat) (legal : ∀ k ∈ input, k ∈ alphabet e.source) (cap : Nat) :
    let r := region g e.source p f
    original r input 1 (start r) = drive r cap input (project f 1) (stored f cap 1) := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  · rename_i pass
    have h := List.all_eq_true.mp pass f present
    simp only [replay, Bool.and_eq_true, decide_eq_true_eq] at h
    exact (walk_sound h.2 (by have := h.1; omega) input legal).trans
      (projection_sound _ _ cap (by have := h.1; omega))
  · contradiction

/-- The ordinary table uses the previous certificate format. A counted
    table must include both its ordinary encoding and its compact rows. -/
def verify (g : Values.Snapshot) (e : Payload) : Option Plan → Check Unit
  | none => if e.packing = "counted" then .error "missing counted witness" else .ok ()
  | some p => if e.packing = "counted" then check g e p else .error "unexpected counted witness"

def Valid (g : Values.Snapshot) (e : Payload) : Option Plan → Prop
  | none => e.packing ≠ "counted"
  | some p => e.packing = "counted" ∧ layout g e p = .ok () ∧
      (∀ f ∈ p.fields.toList, replay (region g e.source p f) = true) ∧
      ∀ f ∈ p.fields.toList, ∀ input : List Nat, (∀ k ∈ input, k ∈ alphabet e.source) →
        ∀ cap : Nat, let r := region g e.source p f
        original r input 1 (start r) = drive r cap input (project f 1) (stored f cap 1)

theorem verify_sound {g : Values.Snapshot} {e : Payload} {plan : Option Plan}
    (ok : verify g e plan = .ok ()) : Valid g e plan := by
  cases plan with
  | none =>
    simp only [verify] at ok
    split at ok
    · contradiction
    · exact (by assumption : e.packing ≠ "counted")
  | some p =>
    simp only [verify] at ok
    split at ok
    · refine ⟨by assumption,?_,?_,fun _ h xs legal => check_sound ok h xs legal⟩
      · unfold check at ok
        split at ok
        · contradiction
        · assumption
      · unfold check at ok
        split at ok
        · contradiction
        split at ok
        · exact List.all_eq_true.mp (by assumption)
        · contradiction
    · contradiction

end RustyLR.Counted
