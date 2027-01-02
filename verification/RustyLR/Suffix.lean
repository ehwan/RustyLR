import RustyLR.Encoding

/-! A sufficient condition for at most one accepting path through expanded,
    resolved LR rows. Each reduction keeps its lookahead. One virtual start
    and exactly one final EOF belong to every complete input. -/
namespace RustyLR.Suffix
open RustyLR.Encoding

-- Index occurrences, even for two copies of the very same reduction.
abbrev Site := Nat × Nat
abbrev Pair := Site × Site
def eof : Symbol := (2, 0)

inductive Op where
  | shift (dst : Nat) (pop : Option Nat)
  | reduce (rule : Nat)
  deriving DecidableEq

-- A fold initializer pushes its target. An append reuses the list
-- frame after removing any separator frames, including the zero case.
-- The push flag controls semantic payload, independent of this stack.
def appendPop (fold : Words) : Option Nat :=
  match fold with
  | #[2, _, k] | #[3, _, k] => some k
  | _ => none

def shiftStack (dst : Nat) (pop : Option Nat) (stack : List Nat) : List Nat :=
  match pop with
  | none => dst :: stack
  | some k => stack.drop k

def actions (m : Source) (q : Nat) : List (Symbol × Op) :=
  let row := m.states[q]?.getD default
  row.shifts.toList.map (fun e => (e.term, .shift e.dst (appendPop e.fold))) ++
    row.reductions.toList.flatMap fun r => r.rules.toList.map fun i => (r.term, .reduce i)

def sites (m : Source) (q : Nat) : List Site :=
  (List.range (actions m q).length).map (q, ·)

-- Only sites enumerated above enter a concrete run.
def action (m : Source) (a : Site) := (actions m a.1)[a.2]?.getD (eof, Op.shift 0 none)
def token (m : Source) (a : Site) := (action m a).1
def op (m : Source) (a : Site) := (action m a).2
def rule (m : Source) (i : Nat) := m.rules[i]?.getD (0, 0)

def go (m : Source) (q nt : Nat) : Option Nat := do
  let row ← m.states[q]?
  return (← row.gotos.find? (·.nt == nt)).dst

def reduce (m : Source) (a : Site) (i : Nat) (xs : List Nat) : Option (Nat × List Nat) := do
  let (lhs, k) := rule m i
  let b :: ys := (a.1 :: xs).drop k | none
  return (← go m b lhs, b :: ys)

/-- Site a is the selected action on the held token. xs excludes its top
    row, w excludes the held token and path excludes this first action. -/
inductive Run (m : Source) : Site → List Nat → List Symbol → List Site → Prop
  | finish {a : Site} {xs : List Nat} {d : Nat} {f : Option Nat} :
      op m a = .shift d f → token m a = eof → Run m a xs [] []
  | shift {a : Site} {xs : List Nat} {d : Nat} {f : Option Nat} {ys : List Nat} {b : Site}
      {w : List Symbol} {bs : List Site} : op m a = .shift d f → token m a ≠ eof →
      shiftStack d f (a.1 :: xs) = d :: ys → b ∈ sites m d → Run m b ys w bs →
      Run m a xs (token m b :: w) (b :: bs)
  | pop {a : Site} {xs : List Nat} {i d : Nat} {ys : List Nat} {b : Site} {w : List Symbol}
      {bs : List Site} : op m a = .reduce i → reduce m a i xs = some (d, ys) →
      b ∈ sites m d → token m b = token m a → Run m b ys w bs →
      Run m a xs w (b :: bs)

def Accepts (m : Source) (start : Nat) (word : List Nat) (path : List Site) : Prop :=
  ∃ a rest, path = a :: rest ∧ a ∈ sites m 0 ∧ token m a = (3, start) ∧
    Run m a [] (word.map (0, ·) ++ [eof]) rest

def Unique (m : Source) : Prop :=
  ∀ {s w p q}, Accepts m s w p → Accepts m s w q → p = q

def follow (m : Source) (a : Site) (i base : Nat) : List Site :=
  match go m base (rule m i).1 with
  | none => []
  | some d => (sites m d).filter (token m · == token m a)

-- The finite automaton forgets the stack. A nonempty pop can expose any
-- row with a goto on the lhs. An empty production keeps the current row.
def next (m : Source) (a : Site) : List Site :=
  match op m a with
  | .shift d _ => sites m d
  | .reduce i =>
    let bases := if (rule m i).2 == 0 then [a.1] else List.range m.states.size
    bases.flatMap (follow m a i)

-- Every reachable pair of distinct occurrences in one cell is a seed.
def forks (m : Source) (live : List Site) : List Pair :=
  live.flatMap fun a => (sites m a.1).filterMap fun b =>
    if a.2 < b.2 && token m a == token m b then some (a, b) else none

-- Reduce on one side without consuming. Once both sides shift, follow
-- every common next token, even if both sides now use the same slot.
def successors (m : Source) (p : Pair) : List Pair :=
  let (a, b) := p
  match op m a, op m b with
  | .reduce _, _ => (next m a).map (·, b)
  | _, .reduce _ => (next m b).map (a, ·)
  | .shift d _, .shift e _ =>
    (sites m d).flatMap fun x => (sites m e).filterMap fun y =>
      if token m x == token m y then some (x, y) else none

def safe (m : Source) (p : Pair) : Bool :=
  match op m p.1, op m p.2 with
  | .shift _ _, .shift _ _ => token m p.1 != eof
  | _, _ => true

-- At the first split the stacks below the tops coincide. Equal nonempty
-- pops preserve this fact. An empty pop needs identical tops too.
-- A shift ends this reasoning. Never use it inside successors.
def sharedNext (m : Source) (p : Pair) : Option (List Pair) :=
  let (a, b) := p
  match op m a, op m b with
  | .reduce i, .reduce j =>
    if (rule m i).2 == (rule m j).2 && ((rule m i).2 != 0 || a.1 == b.1) then
      some ((List.range m.states.size).flatMap fun base =>
        (follow m a i base).flatMap fun x => (follow m b j base).map (x, ·))
    else none
  | _, _ => none

structure Certificate where
  live : List Site
  apart : List Pair
  shared : List Pair
  deriving Lean.FromJson, Lean.ToJson

def covered (c : Certificate) (p : Pair) : Bool :=
  c.apart.contains p || c.shared.contains p

def check (m : Source) (c : Certificate) : Bool :=
  (sites m 0).all c.live.contains &&
  (c.live.all fun a => (next m a).all c.live.contains) &&
  (forks m c.live).all (covered c) &&
  (c.shared.all fun p => (sharedNext m p).any (·.all (covered c))) &&
  (c.apart.all fun p => safe m p && (successors m p).all c.apart.contains)

variable {m : Source} {c : Certificate} {a b : Site} {i d : Nat} {xs ys : List Nat}

theorem landing (land : reduce m a i xs = some (d, ys)) :
    ∃ base tail, (a.1 :: xs).drop (rule m i).2 = base :: tail ∧
      ys = base :: tail ∧ go m base (rule m i).1 = some d := by
  unfold reduce at land
  cases hr : rule m i with
  | mk lhs k =>
    simp only [hr] at land
    cases hs : (a.1 :: xs).drop k with
    | nil =>
      simp [hs] at land
    | cons base tail =>
      cases hg : go m base lhs with
      | none =>
        simp [hs, hg] at land
      | some z =>
        simp [hs, hg] at land
        obtain ⟨rfl, rfl⟩ := land
        exact ⟨base, tail, rfl, rfl, hg⟩

theorem exposed (land : reduce m a i xs = some (d, ys))
    (mem : b ∈ sites m d) (held : token m b = token m a) :
    ∃ base tail, (a.1 :: xs).drop (rule m i).2 = base :: tail ∧
      ys = base :: tail ∧ base < m.states.size ∧ b ∈ follow m a i base := by
  obtain ⟨base, tail, drop, rfl, hg⟩ := landing land
  refine ⟨base, tail, drop, rfl, ?_, by simp [follow, hg, mem, held]⟩
  apply Decidable.byContradiction
  intro bad
  simp [go, Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at hg

theorem pop_next (h : op m a = .reduce i) (land : reduce m a i xs = some (d, ys))
    (mem : b ∈ sites m d) (held : token m b = token m a) : b ∈ next m a := by
  obtain ⟨base, _, drop, _, lt, sub⟩ := exposed land mem held
  simp only [next, h]
  refine List.mem_flatMap.mpr ⟨base, ?_, sub⟩
  split
  · rename_i zero
    simp [eq_of_beq zero] at drop
    simp [drop.1]
  · exact List.mem_range.mpr lt

private theorem included {α : Type} [BEq α] [LawfulBEq α] {l r : List α} {x : α}
    (all : l.all r.contains = true) (h : x ∈ l) : x ∈ r :=
  List.contains_iff_mem.mp (List.all_eq_true.mp all x h)

theorem closed (ok : check m c = true) (h : (a, b) ∈ c.apart) :
    safe m (a, b) = true ∧ ∀ p ∈ successors m (a, b), p ∈ c.apart := by
  have step := Bool.and_eq_true_iff.mp (List.all_eq_true.mp
    (Bool.and_eq_true_iff.mp ok).2 (a, b) h)
  exact ⟨step.1, fun _ => included step.2⟩

/-- A checked product invariant excludes joint acceptance for the entire
    suffix, from arbitrary (even unrelated) stacks. Only the proof induction
    uses path lengths. The verifier has no input-length or stack-depth bound. -/
theorem disjoint (ok : check m c = true) {w : List Symbol} {as bs : List Site}
    (h : (a, b) ∈ c.apart) (eq : token m a = token m b)
    (left : Run m a xs w as) (right : Run m b ys w bs) : False := by
  suffices ∀ n, as.length + bs.length < n → False from this _ (Nat.lt_succ_self (as.length + bs.length))
  intro n
  induction n generalizing a b xs ys w as bs with
  | zero =>
    omega
  | succ n ih =>
    intro len
    obtain ⟨good, step⟩ := closed ok h
    cases left with
    | @pop _ _ i d zs x _ rest opA land pos held tail =>
      have sub := pop_next opA land pos held
      apply ih (step (x, b) ?_) (held.trans eq) tail right
      · simp only [List.length_cons] at len
        omega
      · simp [successors, opA, sub]
    | finish opA endA =>
      cases right with
      | finish opB _ =>
        simp [safe, opA, opB, endA] at good
      | @pop _ _ i d zs y _ rest opB land pos held tail =>
        have sub := pop_next opB land pos held
        apply ih (xs := xs) (step (a, y) ?_) (eq.trans held.symm) (.finish opA endA) tail
        · simp only [List.length_cons] at len
          omega
        · simp [successors, opA, opB, sub]
    | @shift _ _ d f _ x ws rest opA more after posX tailX =>
      generalize input : token m x :: ws = word at right
      cases right with
      | finish =>
        contradiction
      | @pop _ _ i e zs y _ rest' opB land pos held tail =>
        subst word
        have sub := pop_next opB land pos held
        apply ih (step (a, y) ?_) (eq.trans held.symm) (.shift opA more after posX tailX) tail
        · simp only [List.length_cons] at len ⊢
          omega
        · simp [successors, opA, opB, sub]
      | @shift _ _ e _ _ y _ rest' opB _ _ posY tailY =>
        obtain ⟨ht, rfl⟩ := List.cons.inj input
        apply ih (step (x, y) ?_) ht tailX tailY
        · simp only [List.length_cons] at len
          omega
        · simp only [successors, opA, opB]
          exact List.mem_flatMap.mpr ⟨x, posX, List.mem_filterMap.mpr ⟨y, posY, by simp [ht]⟩⟩

theorem live_next (ok : check m c = true) (ha : a ∈ c.live)
    (h : b ∈ next m a) : b ∈ c.live := by
  simp only [check, Bool.and_eq_true] at ok
  exact included (List.all_eq_true.mp ok.1.1.1.2 a ha) h

private theorem shared_disjoint (ok : check m c = true) {w : List Symbol} {as bs : List Site}
    (h : covered c (a, b) = true) (eq : token m a = token m b)
    (left : Run m a xs w as) (right : Run m b xs w bs) : False := by
  suffices ∀ n, as.length < n → False from this as.length.succ (Nat.lt_succ_self as.length)
  intro n
  induction n generalizing a b xs w as bs with
  | zero =>
    omega
  | succ n ih =>
    intro len
    rcases Bool.or_eq_true_iff.mp h with free | same
    · exact disjoint ok (List.contains_iff_mem.mp free) eq left right
    simp only [check, Bool.and_eq_true] at ok
    have linked := List.all_eq_true.mp ok.1.2 (a, b) (List.contains_iff_mem.mp same)
    cases left with
    | finish opA | shift opA =>
      simp [sharedNext, opA] at linked
    | @pop _ _ i d _ x _ _ opA landX posX heldX tailX =>
      cases right with
      | finish opB | shift opB =>
        simp [sharedNext, opA, opB] at linked
      | @pop _ _ j e _ y _ _ opB landY posY heldY tailY =>
        simp only [sharedNext, opA, opB] at linked
        split at linked
        · rename_i guard
          simp only [Bool.and_eq_true, beq_iff_eq, Bool.or_eq_true, bne_iff_ne] at guard
          have drop : (a.1 :: xs).drop (rule m i).2 = (b.1 :: xs).drop (rule m j).2 := by
            rw [← guard.1]
            rcases guard.2 with nz | tops
            · cases width : (rule m i).2 with
              | zero =>
                contradiction
              | succ =>
                rfl
            · rw [tops]
          obtain ⟨base, _, dropX, rfl, valid, memX⟩ := exposed landX posX heldX
          obtain ⟨other, _, dropY, rfl, _, memY⟩ := exposed landY posY heldY
          cases dropX.symm.trans (drop.trans dropY)
          refine ih ?_ (heldX.trans (eq.trans heldY.symm)) tailX tailY (by simpa using len)
          exact List.all_eq_true.mp linked (x, y) (List.mem_flatMap.mpr ⟨base, List.mem_range.mpr valid,
            List.mem_flatMap.mpr ⟨x, memX, List.mem_map.mpr ⟨y, memY, rfl⟩⟩⟩)
        · contradiction

def Separated (m : Source) (p : Pair) : Prop :=
  ∀ {xs w as bs}, token m p.1 = token m p.2 →
    Run m p.1 xs w as → Run m p.2 xs w bs → False

private theorem fork_disjoint {live : List Site}
    (separate : ∀ p ∈ forks m live, Separated m p) {q : Nat} {w : List Symbol} {as bs : List Site}
    (ha : a ∈ live) (pa : a ∈ sites m q) (pb : b ∈ sites m q)
    (eq : token m a = token m b) (lt : a.2 < b.2)
    (left : Run m a xs w as) (right : Run m b xs w bs) : False := by
  have row : a.1 = q := by
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp pa
    rfl
  have fork : (a, b) ∈ forks m live := List.mem_flatMap.mpr ⟨a, ha,
    List.mem_filterMap.mpr ⟨b, by rwa [row], by simp [lt, eq]⟩⟩
  exact separate (a, b) fork eq left right

-- Before the first different slot, equal actions reconstruct the same
-- concrete stack. Never restart a comparison from two different histories.
theorem lockstep (R : Site → Site → List Site → List Site → Prop)
    (same : ∀ {a b q xs w as bs}, R a b as bs → a ∈ sites m q → b ∈ sites m q →
      token m a = token m b → Run m a xs w as → Run m b xs w bs → a = b)
    (step : ∀ {a x y as bs}, R a a (x :: as) (y :: bs) →
      x ∈ next m a → y ∈ next m a → R x y as bs)
    {a b : Site} {xs : List Nat} {q : Nat} {w : List Symbol} {as bs : List Site} (inv : R a b as bs)
    (pa : a ∈ sites m q) (pb : b ∈ sites m q)
    (eq : token m a = token m b) (left : Run m a xs w as) (right : Run m b xs w bs) :
    a :: as = b :: bs := by
  suffices ∀ n, as.length < n → a :: as = b :: bs from this as.length.succ (Nat.lt_succ_self as.length)
  intro n
  induction n generalizing a b xs q w as bs with
  | zero =>
    omega
  | succ n ih =>
    intro len
    have ident := same inv pa pb eq left right
    subst b
    cases left with
    | finish opA _ =>
      cases right with
      | finish =>
        rfl
      | pop opB =>
        simp [opA] at opB
    | @shift _ _ d f _ x ws rest opA _ afterX posX tailX =>
      generalize input : token m x :: ws = word at right
      cases right with
      | finish =>
        contradiction
      | pop opB =>
        simp [opA] at opB
      | @shift _ _ e g _ y _ _ opB _ afterY posY tailY =>
        obtain ⟨rfl, rfl⟩ := Op.shift.inj (opA.symm.trans opB)
        cases afterX.symm.trans afterY
        obtain ⟨ht, rfl⟩ := List.cons.inj input
        exact congrArg (a :: ·) (ih
          (step inv (by simpa [next, opA] using posX) (by simpa [next, opA] using posY))
          posX posY ht tailX tailY (by simpa using len))
    | pop opA landX posX heldX tailX =>
      cases right with
      | finish opB _ | shift opB =>
        simp [opA] at opB
      | pop opB landY posY heldY tailY =>
        cases Op.reduce.inj (opA.symm.trans opB)
        cases Option.some.inj (landX.symm.trans landY)
        exact congrArg (a :: ·) (ih
          (step inv (pop_next opA landX posX heldX) (pop_next opA landX posY heldY)) posX posY
          (heldX.trans heldY.symm) tailX tailY (by simpa using len))

-- Renaming states cannot hide distinct paths behind equal slot sequences.
theorem slots_injective {s : Nat} {w : List Nat} {p q : List Site} (l : Accepts m s w p)
    (r : Accepts m s w q)
    (h : p.map Prod.snd = q.map Prod.snd) : p = q := by
  obtain ⟨a, _, rfl, pa, ta, runA⟩ := l
  obtain ⟨b, _, rfl, pb, tb, runB⟩ := r
  refine lockstep (fun x y xs ys => (x :: xs).map Prod.snd = (y :: ys).map Prod.snd)
    ?_ ?_ h pa pb (ta.trans tb.symm) runA runB
  · intro x y _ _ _ _ _ eq px py _ _ _
    refine Prod.ext ?_ (List.cons.inj eq).1
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp px
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp py
    rfl
  · exact fun h _ _ => (List.cons.inj h).2

theorem unique_of_forks {live : List Site}
    (roots : (sites m 0).all live.contains = true)
    (step : (live.all fun a => (next m a).all live.contains) = true)
    (separate : ∀ p ∈ forks m live, Separated m p) : Unique m := by
  intro start word p r left right
  obtain ⟨a, _, rfl, pa, ta, runA⟩ := left
  obtain ⟨b, _, rfl, pb, tb, runB⟩ := right
  refine lockstep (fun x y _ _ => x ∈ live ∧ y ∈ live) ?_ ?_
    ⟨included roots pa, included roots pb⟩ pa pb (ta.trans tb.symm) runA runB
  · intro a b _ _ _ _ _ live pa pb eq left right
    obtain ⟨ha, hb⟩ := live
    rcases Nat.lt_trichotomy a.2 b.2 with lt | same | gt
    · exact (fork_disjoint separate ha pa pb eq lt left right).elim
    · refine Prod.ext ?_ same
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp pa
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp pb
      rfl
    · exact (fork_disjoint separate hb pb pa eq.symm gt right left).elim
  · exact fun h x y => ⟨included (List.all_eq_true.mp step _ h.1) x,
      included (List.all_eq_true.mp step _ h.2) y⟩

/-- The certificate covers all starts and complete inputs, including the
    empty word. No claim of existence, termination, or semantic equality. -/
theorem check_sound (ok : check m c = true) {start : Nat} {word : List Nat} {p r : List Site}
    (left : Accepts m start word p) (right : Accepts m start word r) : p = r := by
  have checked := ok
  simp only [check, Bool.and_eq_true] at checked
  refine unique_of_forks (live := c.live) checked.1.1.1.1 checked.1.1.1.2 ?_ left right
  rintro ⟨a, b⟩ mem _ _ _ _ eq l r
  exact shared_disjoint ok (List.all_eq_true.mp checked.1.1.2 (a, b) mem) eq l r

end RustyLR.Suffix
