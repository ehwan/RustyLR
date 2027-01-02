import RustyLR.DFSTables

/-! Rust stores a chain as repeated state IDs and one live cursor. The DFS
    model has a position per frame, including a logical bottom frame. -/
namespace RustyLR.Recovery.Storage
open DFS

abbrev Width := Nat → Nat

def width (s : Encoding.Source) (q : Nat) : Nat :=
  match s.states[q]?.bind (·.chain) with
  | some chain => chain.steps.size
  | none => 1

def locate (w : Width) (b : Position) (q : Nat) : Position :=
  if b.1 == q && b.2 + 1 < w q then (q, b.2 + 1) else (q, 0)

/-- Read top-first, assigning offsets from the bottom. A previous chain
    buried under another row cannot be decoded from the live cursor alone. -/
def decode (w : Width) : List Nat → List Position
  | [] => [(0, 0)]
  | q :: qs =>
    let tail := decode w qs
    locate w (tail.headD (0, 0)) q :: tail

def erase (xs : List Position) : List Nat := xs.dropLast.map Prod.fst

@[simp] theorem decode_length (w : Width) (xs : List Nat) :
    (decode w xs).length = xs.length + 1 := by
  induction xs
  all_goals simp_all [decode]

theorem erase_decode (w : Width) (xs : List Nat) : erase (decode w xs) = xs := by
  induction xs with
  | nil =>
    rfl
  | cons q qs ih =>
    have ne : decode w qs ≠ [] := by
      cases qs
      all_goals simp [decode]
    rw [decode]
    cases h : decode w qs with
    | nil =>
      contradiction
    | cons b tail =>
      rw [h] at ih
      simp [erase] at ih
      simp [erase, locate, ih]
      split
      all_goals rfl

theorem decode_drop (w : Width) (xs : List Nat) {n : Nat} (le : n ≤ xs.length) :
    decode w (xs.drop n) = (decode w xs).drop n := by
  induction xs generalizing n with
  | nil =>
    simp at le
    simp [le]
  | cons a xs ih =>
    cases n with
    | zero =>
      rfl
    | succ n =>
      simpa [decode] using ih (n := n) (by simpa using le)

abbrev cursor (w : Width) (xs : List Nat) := ((decode w xs).headD (0, 0)).2

private theorem cursor_le (w : Width) (xs : List Nat) (n : Nat) :
    cursor w xs ≤ n + cursor w (xs.drop n) := by
  induction xs generalizing n with
  | nil =>
    simp [cursor, decode]
  | cons a xs ih =>
    cases n with
    | zero =>
      simp
    | succ n =>
      have tail_bound := ih n
      simp only [List.drop_succ_cons]
      have step : cursor w (a :: xs) ≤ cursor w xs + 1 := by
        simp only [cursor, decode, List.headD_cons, locate]
        split
        all_goals simp
      omega

/-- The saturating subtraction in find_panic_unwind_target is used only
    at a row with an error action, after unwinding past any active chain. -/
theorem effective_zero {w : Width} {xs ys : List Nat} {n q : Nat}
    (fits : cursor w xs ≤ 65535) (cut : xs.drop n = q :: ys) (row : w q = 1) :
    cursor w xs - min n 65535 = 0 ∧ cursor w (xs.drop n) = 0 := by
  have cursor_bound := cursor_le w xs n
  have z : cursor w (xs.drop n) = 0 := by
    simp [cut, cursor, decode, locate, row]
  exact ⟨by omega, z⟩

/-- Restrict the predecessor graph and rerun the existing independent
    progress check. No property of the graph synthesizer is assumed. -/
def restrict (w : Width) (r : Ranking) : Ranking :=
  {r with pred := fun q => (r.pred q).filter fun b =>
    locate w b q.1 == q && q.2 < 65536}

def fits (r : Ranking) : List Position → Bool
  | [] => false
  | [q] => q == (0, 0)
  | q :: b :: tail => (r.pred q).contains b && fits r (b :: tail)

theorem fits_sound {r : Ranking} {xs : List Position} (ok : fits r xs = true) :
    Ranking.Valid r xs := by
  match xs with
  | [] =>
    contradiction
  | [q] =>
    have : q = (0, 0) := by
      simpa [fits] using ok
    exact this.symm ▸ Ranking.Valid.root
  | q :: b :: tail =>
    simp only [fits, Bool.and_eq_true, List.contains_iff_mem] at ok
    exact .push (fits_sound ok.2) ok.1

/-- A natural number key lets the original recovery combinators carry
    a DFS.Position unchanged. The radix is the range of Rust's u16. -/
def pack (q : Position) := q.1 * 65536 + q.2
def unpack (n : Nat) : Position := (n / 65536, n % 65536)

theorem roundtrip {q : Position} (h : q.2 < 65536) : unpack (pack q) = q := by
  rcases q with ⟨i, o⟩
  simp only [pack, unpack, Prod.mk.injEq] at *
  omega

variable {w : Width} {r : Ranking} {t : Table} {xs : List Position}

/-- Every valid stack, including a stack reached via a goto or folded
    append, can be reconstructed from the physical frame sequence. -/
theorem represented (ok : Ranking.Valid (restrict w r) xs) :
    decode w (erase xs) = xs ∧ (xs.map pack).map unpack = xs := by
  induction ok with
  | root =>
    exact ⟨rfl, rfl⟩
  | @push q b tail _ pred ih =>
    simp only [restrict, List.mem_filter, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq] at pred
    have e : erase (q :: b :: tail) = q.1 :: erase (b :: tail) := by
      simp [erase]
    exact ⟨by simp only [e, decode, ih.1, List.headD_cons, pred.2.1],
      by rw [List.map_cons, List.map_cons, roundtrip pred.2.2, ih.2]⟩

theorem after_step (ok : (restrict w r).checks t = true) {c : Config} {m : Move}
    (valid : Ranking.Valid (restrict w r) c.stack)
    (enabled : m ∈ order (moves t.machine c)) :
    let stack := (child t.machine c m).stack
    (transition t.machine c m).isSome = true ∧ decode w (erase stack) = stack ∧
      (stack.map pack).map unpack = stack := by
  have step := Ranking.step ok valid enabled
  exact ⟨step.1, represented step.2.1⟩

theorem valid_drop {n : Nat} (ok : Ranking.Valid r xs) (lt : n < xs.length) :
    Ranking.Valid r (xs.drop n) := by
  induction n generalizing xs with
  | zero =>
    exact ok
  | succ n ih =>
    cases ok with
    | root =>
      simp at lt
    | push prev _ =>
      exact ih prev (by simpa using lt)

theorem cursor_bound (ok : Ranking.Valid (restrict w r) xs) :
    (xs.headD (0, 0)).2 ≤ 65535 := by
  cases ok with
  | root =>
    decide
  | push _ pred =>
    simp only [restrict, List.mem_filter, Bool.and_eq_true, decide_eq_true_eq] at pred
    rw [List.headD_cons]
    omega

/-- A path follows parent links to the root. Each local vector grows in
    the opposite direction. Empty children are permitted after a split. -/
structure Segment where
  id : Nat
  states : List Nat
  offset : Nat
  pins : Nat
  deriving Lean.FromJson, DecidableEq, Repr

abbrev Path := List Segment

def raw (p : Path) := p.flatMap fun n => n.states.reverse

def offset : Path → Nat
  | [] => 0
  | n :: ns => if n.states.isEmpty then offset ns else n.offset

def atNode (id : Nat) (p : Path) : Path := p.dropWhile (·.id != id)

/-- Observations within one instant describe one node pool. A shared
    ID always has the same local vector and ancestry. Check its effective
    cursor even when a child currently hides it. -/
def coherent (w : Width) (paths : List Path) : Bool :=
  paths.all fun p => p.all fun n =>
    let here := atNode n.id p
    offset here == cursor w (raw here) && paths.all fun q =>
      let other := atNode n.id q
      other.isEmpty || other == here

theorem coherent_sound {w : Width} {paths : List Path} {p : Path} {n : Segment}
    (ok : coherent w paths = true)
    (path : p ∈ paths) (node : n ∈ p) :
    let here := atNode n.id p
    offset here = cursor w (raw here) ∧
      ∀ q ∈ paths, atNode n.id q ≠ [] → atNode n.id q = here := by
  have checked := List.all_eq_true.mp (List.all_eq_true.mp ok p path) n node
  simp only [Bool.and_eq_true, beq_iff_eq] at checked
  refine ⟨checked.1, ?_⟩
  intro q mem live
  simpa [live] using List.all_eq_true.mp checked.2 q mem

/-- Translate a retained local length into a pop count. A target must
    retain at least one physical frame in its own segment. -/
def retain (id keep : Nat) : Path → Option (Nat × List Nat)
  | [] => none
  | n :: ns =>
    if n.id == id then
      if 0 < keep && keep ≤ n.states.length then
        some (n.states.length - keep, (n.states.take keep).reverse ++ raw ns)
      else none
    else (retain id keep ns).map fun (k, ys) => (n.states.length + k, ys)

theorem retain_drop {id keep : Nat} {p : Path} {k : Nat} {ys : List Nat}
    (h : retain id keep p = some (k, ys)) :
    k < (raw p).length ∧ ys = (raw p).drop k := by
  induction p generalizing k with
  | nil =>
    contradiction
  | cons n ns ih =>
    rw [retain] at h
    have e : raw (n :: ns) = n.states.reverse ++ raw ns := by
      simp [raw]
    rw [e]
    split at h
    · split at h
      · rename_i bounds
        simp only [Bool.and_eq_true, decide_eq_true_eq] at bounds
        cases h
        rw [List.drop_append_of_le_length (by simp), List.drop_reverse]
        simp only [Nat.sub_sub_self bounds.2, List.length_append, List.length_reverse]
        exact ⟨by omega, trivial⟩
      · contradiction
    · obtain ⟨⟨j, z⟩, rest, eq⟩ := Option.map_eq_some_iff.mp h
      cases eq
      obtain ⟨lt, rfl⟩ := ih rest
      have dropped : (n.states.reverse ++ raw ns).drop n.states.length = raw ns := by
        simp
      rw [← List.drop_drop, dropped]
      simp [lt]

/-- At a shared split the old ID keeps the suffix, the old cursor and
    all of its pins. Only the inserted parent owns the retained prefix. -/
def reparent (id keep parent : Nat) : Path → Path
  | [] => []
  | n :: ns =>
    if n.id == id && keep < n.states.length then
      {n with states := n.states.drop keep} :: ⟨parent, n.states.take keep, 0, 0⟩ :: ns
    else n :: reparent id keep parent ns

/-- This covers an arbitrary checkpoint above the split, a checkpoint
    directly on it, and an unrelated path. Empty children inherit the
    first nonempty cursor. A nonempty suffix keeps its original cursor. -/
theorem split_shared (id keep parent : Nat) (p : Path) :
    let dest := reparent id keep parent p
    raw dest = raw p ∧ offset dest = offset p ∧ dest.head?.map Segment.id = p.head?.map Segment.id := by
  induction p with
  | nil =>
    exact ⟨rfl, rfl, rfl⟩
  | cons n ns ih =>
    dsimp only at ih ⊢
    simp only [reparent]
    split
    · rename_i split
      have lt : keep < n.states.length := by
        exact of_decide_eq_true (Bool.and_eq_true_iff.mp split).2
      have suffix : n.states.drop keep ≠ [] := by
        intro empty
        have len := congrArg List.length empty
        simp at len
        omega
      have live : n.states ≠ [] := by
        intro empty
        simp [empty] at lt
      refine ⟨?_, by simp [offset, suffix, live], rfl⟩
      simp only [raw, List.flatMap_cons]
      rw [← List.append_assoc, ← List.reverse_append, List.take_append_drop]
    · refine ⟨?_, by simp [offset, ih.2.1], rfl⟩
      simp only [raw, List.flatMap_cons] at *
      rw [ih.1]

end RustyLR.Recovery.Storage
