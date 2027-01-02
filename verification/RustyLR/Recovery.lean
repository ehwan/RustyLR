import RustyLR.Lookahead

/-! Panic recovery in the same logical state IDs as Lookahead.Plan.
    Stacks are top first. A missing probe answer means incomplete exploration.
    Only a completed empty list means NoAction. -/
namespace RustyLR.Recovery

open Encoding Lookahead

abbrev Stack := List Nat
abbrev Route := List Nat × Stack  -- reductions, then the stack just before shifting
abbrev Probe := Symbol → Stack → Option (List Route)
abbrev errorToken : Symbol := (1, 0)
abbrev eof : Symbol := (2, 0)

def collect (f : α → Option (List β)) : List α → Option (List β)
  | [] => some []
  | x :: xs => do
    let left ← f x
    let right ← collect f xs
    return left ++ right

theorem complete {f : α → Option (List β)} {xs : List α} {ys : List β}
    (h : collect f xs = some ys) {x : α} (mem : x ∈ xs) : ∃ out, f x = some out := by
  induction xs generalizing ys with
  | nil =>
    contradiction
  | cons a as ih =>
    simp only [collect, bind, Option.bind_eq_some_iff] at h
    obtain ⟨out, head, more, tail, _⟩ := h
    rcases List.mem_cons.mp mem with rfl | later
    · exact ⟨out, head⟩
    · exact ih tail later

theorem collected {f : α → Option (List β)} {xs : List α} {ys : List β}
    (h : collect f xs = some ys) (y : β) :
    y ∈ ys ↔ ∃ x ∈ xs, ∃ zs, f x = some zs ∧ y ∈ zs := by
  induction xs generalizing ys with
  | nil =>
    simp [collect] at h
    simp [h]
  | cons x xs ih =>
    simp only [collect, bind, Option.bind] at h
    cases a : f x with
    | none =>
      simp [a] at h
    | some us =>
      cases b : collect f xs with
      | none =>
        simp [a, b] at h
      | some vs =>
        simp [a, b] at h
        subst ys
        simp [List.mem_append, ih b, a]

/-- Check actual predecessor edges, including the exposed caller of a goto. -/
def pop (m : Model) : Nat → Nat → Stack → Option (Nat × Stack)
  | 0, q, xs => some (q, xs)
  | _ + 1, _, [] => none
  | n + 1, q, p :: xs => if p ∈ m.pred q then pop m n p xs else none

theorem pop_iff {m : Model} {n q : Nat} {xs : Stack} {b : Nat} {ys : Stack} :
    pop m n q xs = some (b, ys) ↔ Pop m n q xs b ys := by
  constructor
  · induction n generalizing q xs with
    | zero =>
      simp [pop]
      rintro rfl rfl
      exact .zero ..
    | succ n ih =>
      cases xs with
      | nil =>
        simp [pop]
      | cons p xs =>
        simp only [pop]
        split
        · exact fun h => .step (by assumption) (ih h)
        · simp
  · intro h
    induction h with
    | zero =>
      rfl
    | step edge _ ih =>
      simp [pop, edge, ih]

def branch (m : Model) (next : Stack → Option (List Route))
    (q : Nat) (xs : Stack) (id : Nat) : Option (List Route) := do
  let (b, ys) ← pop m (m.meta id).2 q xs
  let z ← m.go b (m.meta id).1
  let tail ← next (z :: b :: ys)
  return tail.map fun (ids, s) => (id :: ids, s)

/-- Search every reduction at the same lookahead before consulting any action.
    Fuel exhaustion or a broken pop/goto invalidates the whole answer. -/
def plans (m : Model) (wide : Bool) : Nat → Probe
  | 0, _, _ | _, _, [] => none
  | fuel + 1, t, q :: xs => do
    let rs ← collect (branch m (plans m wide fuel t) q xs)
      (if wide then m.ids q t else m.old q t)
    let sh := if m.shift q t then [([], q :: xs)] else []
    return if (m.rows[q]?.getD default).preferences.contains t then sh ++ rs else rs ++ sh

theorem plans_iff {m : Model} {wide : Bool} {fuel : Nat} {t : Symbol} {q : Nat}
    {xs : List Nat} {routes : List Route}
    (done : plans m wide fuel t (q :: xs) = some routes) (ids atShift : List Nat) :
    (ids, atShift) ∈ routes ↔ Plan m wide t atShift q xs ids := by
  induction fuel generalizing q xs ids atShift routes with
  | zero =>
    simp [plans] at done
  | succ k ih =>
    simp only [plans, bind, Option.bind] at done
    cases h : collect (branch m (plans m wide k t) q xs)
        (if wide then m.ids q t else m.old q t) with
    | none =>
      simp [h] at done
    | some rs =>
      simp [h] at done
      subst routes
      have red : (ids, atShift) ∈ rs ↔
          ∃ id ∈ (if wide then m.ids q t else m.old q t), ∃ b ys z tail,
            Pop m (m.meta id).2 q xs b ys ∧ m.go b (m.meta id).1 = some z ∧
            Plan m wide t atShift z (b :: ys) tail ∧ id :: tail = ids := by
        rw [collected h]
        constructor
        · rintro ⟨id, mem, out, eq, hit⟩
          simp only [branch, Option.bind_eq_some_iff, bind, pure, Option.some.injEq] at eq
          obtain ⟨⟨b, ys⟩, p, z, g, more, rec, rfl⟩ := eq
          obtain ⟨⟨tail, s⟩, inside, e⟩ := List.mem_map.mp hit
          cases e
          exact ⟨id, mem, b, ys, z, tail, pop_iff.mp p, g, (ih rec tail _).mp inside, rfl⟩
        · rintro ⟨id, mem, b, ys, z, tail, p, g, pl, rfl⟩
          obtain ⟨out, eq⟩ := complete h mem
          refine ⟨id, mem, out, eq, ?_⟩
          simp [branch, pop_iff.mpr p, g, Option.bind_eq_some_iff] at eq
          obtain ⟨more, rec, rfl⟩ := eq
          exact List.mem_map.mpr ⟨(tail, atShift), (ih rec tail atShift).mpr pl, rfl⟩
      have characterization : Plan m wide t atShift q xs ids ↔
          (m.shift q t = true ∧ ids = [] ∧ atShift = q :: xs) ∨ (ids, atShift) ∈ rs := by
        rw [red]
        constructor
        · intro p
          cases p with
          | shift sh eq =>
            exact .inl ⟨sh, rfl, eq.symm⟩
          | reduce mem p g tail =>
            exact .inr ⟨_, mem, _, _, _, _, p, g, tail, rfl⟩
        · rintro (⟨sh, rfl, rfl⟩ | ⟨_, mem, _, _, _, _, p, g, tail, rfl⟩)
          · exact .shift sh rfl
          · exact .reduce mem p g tail
      rw [characterization]
      split
      all_goals cases hs : m.shift q t
      all_goals simp [or_comm]

def Fits (m : Model) (wide : Bool) (t : Symbol) (s : Stack) (r : Route) : Prop :=
  match s with
  | [] => False
  | q :: xs => Plan m wide t r.2 q xs r.1

def NoAction (m : Model) (wide : Bool) (t : Symbol) (s : Stack) : Prop :=
  ∀ r, ¬Fits m wide t s r

variable {m : Model} {wide : Bool} {fuel : Nat} {t : Symbol} {s : Stack}

theorem routes_iff {rs : List Route} (h : plans m wide fuel t s = some rs) (r : Route) :
    r ∈ rs ↔ Fits m wide t s r := by
  cases s with
  | nil =>
    cases fuel
    all_goals simp [plans] at h
  | cons =>
    exact plans_iff h r.fst r.snd

theorem empty_iff {ss : List Stack} {rs : List Route}
    (h : collect (plans m wide fuel t) ss = some rs) :
    rs = [] ↔ ∀ stack ∈ ss, NoAction m wide t stack := by
  constructor
  · rintro rfl stack mem r hit
    obtain ⟨out, eq⟩ := complete h mem
    exact List.not_mem_nil ((collected h r).mpr ⟨stack, mem, out, eq, (routes_iff eq r).mpr hit⟩)
  · intro blocked
    cases rs with
    | nil =>
      rfl
    | cons r rest =>
      obtain ⟨stack, mem, _, eq, hit⟩ := (collected h r).mp (by simp)
      exact (blocked stack mem r ((routes_iff eq r).mp hit)).elim

inductive Decision (α : Type) where
  | ordinary (routes : α)
  | panic (candidates : List Stack)

theorem Decision.test {c : Prop} [Decidable c] {ss xs : List Stack} {rs : α} :
    (if c then Decision.panic ss else .ordinary rs) = .panic xs ↔ c ∧ ss = xs := by
  split
  all_goals simp_all

def choose (p : Probe) (enabled : Bool) (t : Symbol) (ss : List Stack) :
    Option (Decision (List Route)) := do
  let rs ← collect (p t) ss
  return if enabled && t.1 == 0 && !ss.isEmpty && rs.isEmpty then .panic ss else .ordinary rs

theorem choose_iff {enabled : Bool} {ss : List Stack} {d : Decision (List Route)}
    {candidates : List Stack}
    (done : choose (plans m wide fuel) enabled t ss = some d) :
    d = .panic candidates ↔ ss = candidates ∧ enabled = true ∧ t.1 = 0 ∧
      ss ≠ [] ∧ ∀ stack ∈ ss, NoAction m wide t stack := by
  simp only [choose, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at done
  obtain ⟨rs, ok, rfl⟩ := done
  simp [← empty_iff ok, Decision.test, and_assoc, and_comm, and_left_comm]

/-- The first prefix with a complete plan on error, before executing any of
    its reductions. A rejected action there cannot authorize a deeper pop. -/
inductive Closest (m : Model) (wide : Bool) : Stack → Nat → Route → Prop
  | here {s : Stack} {r : Route} : Fits m wide errorToken s r → Closest m wide s 0 r
  | pop {q : Nat} {xs : List Nat} {n : Nat} {r : Route} : NoAction m wide errorToken (q :: xs) →
      Closest m wide xs n r → Closest m wide (q :: xs) (n + 1) r

def unwind (p : Probe) : Stack → Option (List (Nat × Route))
  | [] => some []
  | q :: xs => do
    let rs ← p errorToken (q :: xs)
    if rs.isEmpty then
      let lower ← unwind p xs
      return lower.map fun (n, r) => (n + 1, r)
    else return rs.map (0, ·)

theorem unwind_iff {out : List (Nat × Route)} (done : unwind (plans m wide fuel) s = some out)
    (n : Nat) (r : Route) :
    (n, r) ∈ out ↔ Closest m wide s n r := by
  induction s generalizing n out with
  | nil =>
    simp [unwind] at done
    simp [done]
    intro c
    cases c with
    | here h =>
      exact h
  | cons q xs ih =>
    cases top : plans m wide fuel errorToken (q :: xs) with
    | none =>
      simp [unwind, top] at done
    | some rs =>
      cases rs with
      | nil =>
        have miss : NoAction m wide errorToken (q :: xs) :=
          fun r p => List.not_mem_nil ((routes_iff top r).mpr p)
        simp [unwind, top, Option.bind_eq_some_iff] at done
        obtain ⟨lower, ok, rfl⟩ := done
        constructor
        · intro h
          obtain ⟨⟨j, a⟩, hit, eq⟩ := List.mem_map.mp h
          cases eq
          exact .pop miss ((ih ok j).mp hit)
        · intro c
          cases c with
          | here h =>
            exact (miss r h).elim
          | pop _ next =>
            exact List.mem_map.mpr ⟨(_, r), (ih ok _).mpr next, rfl⟩
      | cons a as =>
        simp [unwind, top, -List.map_cons] at done
        subst out
        constructor
        · intro h
          obtain ⟨_, hit, eq⟩ := List.mem_map.mp h
          cases eq
          exact .here ((routes_iff top r).mp hit)
        · intro c
          cases c with
          | here h =>
            exact List.mem_map.mpr ⟨r, (routes_iff top r).mpr h, rfl⟩
          | pop miss _ =>
            exact (miss a ((routes_iff top a).mp (by simp))).elim

inductive Move where
  | normal
  | retry (popped : Nat)
  | discard (popped : Nat)
  deriving DecidableEq, Repr

abbrev Outcome := Move × Stack
abbrev Execute := Symbol → Route → Option Stack

/-- A second syntax miss consumes this real token by discarding it. A
    rejected reduction consumes the branch, even if every retry rejects. -/
def retry (p : Probe) (act : Execute) (t : Symbol) (n : Nat) (s : Stack) :
    Option (List Outcome) := do
  let rs ← p t s
  if rs.isEmpty then return [(.discard n, s)]
  return (rs.filterMap (act t)).map (.retry n, ·)

theorem discard_iff {act : Execute} {n : Nat} {out : List Outcome}
    (done : retry (plans m wide fuel) act t n s = some out) :
    (.discard n, s) ∈ out ↔ NoAction m wide t s := by
  cases h : plans m wide fuel t s with
  | none =>
    simp [retry, h] at done
  | some rs =>
    have eq : NoAction m wide t s ↔ rs = [] := by
      simp [NoAction, ← routes_iff h, List.eq_nil_iff_forall_not_mem]
    cases rs
    all_goals simp [retry, h] at done
    all_goals simp [eq, ← done]

def recover (p : Probe) (act : Execute) (t : Symbol) (s : Stack) :
    Option (List Outcome) := do
  let paths ← unwind p s
  collect (fun (n, r) => match act errorToken r with
    | none => some []
    | some after => retry p act t n after) paths

/-- One application consumes at most one input position. Synthetic shifts
    and retries never re-enter the ordinary gate at that position. -/
def advance (p : Probe) (act : Execute) (enabled : Bool) (t : Symbol) (ss : List Stack) :
    Option (List Outcome) := do
  match ← choose p enabled t ss with
  | .ordinary rs => return (rs.filterMap (act t)).map (.normal, ·)
  | .panic candidates => collect (recover p act t) candidates

theorem eof_only (p : Probe) (act : Execute) (enabled : Bool) (ss : List Stack) :
    advance p act enabled eof ss = do
      let rs ← collect (p eof) ss
      return (rs.filterMap (act eof)).map (Move.normal, ·) := by
  cases h : collect (p eof) ss
  all_goals simp [advance, choose, h, eof]

theorem reject_all {act : Execute} {enabled : Bool} {ss : List Stack} {rs : List Route}
    (done : collect (plans m wide fuel t) ss = some rs)
    (viable : ∃ stack ∈ ss, ¬NoAction m wide t stack)
    (reject : ∀ r ∈ rs, act t r = none) :
    advance (plans m wide fuel) act enabled t ss = some [] := by
  obtain ⟨stack, mem, h⟩ := viable
  have live : rs ≠ [] := by
    intro empty
    exact h ((empty_iff done).mp empty stack mem)
  have noResults : rs.filterMap (act t) = [] := by
    exact List.filterMap_eq_nil_iff.mpr reject
  simp [advance, choose, done, live, noResults]

-- Different failed stacks can collapse to exactly the same continuation.
theorem duplicate {p : Probe} {act : Execute} {enabled : Bool} {a b : Stack} {out : List Outcome}
    (gate : choose p enabled t [a, b] = some (.panic [a, b]))
    (left : recover p act t a = some out) (right : recover p act t b = some out) :
    advance p act enabled t [a, b] = some (out ++ out) := by
  simp [advance, gate, collect, left, right]

/-- A wider row may spend more fuel. Compare only completed searches. -/
def Agree (a b : Option α) : Prop := ∀ x y, a = some x → b = some y → x = y

theorem Agree.refl (a : Option α) : Agree a a := fun _ _ h k => Option.some.inj (h.symm.trans k)

theorem Agree.bind {a b : Option α} {f g : α → Option β}
    (h : Agree a b) (k : ∀ x, Agree (f x) (g x)) : Agree (a >>= f) (b >>= g) := by
  intro x y hx hy
  obtain ⟨i, hi, hx⟩ := Option.bind_eq_some_iff.mp hx
  obtain ⟨j, hj, hy⟩ := Option.bind_eq_some_iff.mp hy
  cases h i j hi hj
  exact k i x y hx hy

theorem Agree.collect {f g : α → Option (List β)}
    (h : ∀ x, Agree (f x) (g x)) (xs : List α) :
    Agree (Recovery.collect f xs) (Recovery.collect g xs) := by
  induction xs with
  | nil =>
    exact .refl (Recovery.collect f [])
  | cons x xs ih =>
    exact (h x).bind fun _ => ih.bind fun _ => .refl _

def Compatible (p p' : Probe) := ∀ t s, Agree (p t s) (p' t s)

theorem compatible_plans
    (choices : ∀ t a q xs ids, Plan m false t a q xs ids → m.old q t = m.ids q t)
    (same : ∀ t a q xs ids, Plan m false t a q xs ids ↔ Plan m true t a q xs ids)
    (k k' : Nat) : Compatible (plans m false k) (plans m true k') := by
  induction k generalizing k' with
  | zero =>
    intro t s x y h
    simp [plans] at h
  | succ k ih =>
    cases k'
    · intro t s x y h h'
      simp [plans] at h'
    rename_i k'
    specialize ih k'
    intro t s
    cases s with
    | nil =>
      exact .refl (plans m false (k + 1) t [])
    | cons q xs =>
      by_cases live : ∃ a ids, Plan m false t a q xs ids
      · obtain ⟨a, ids, h⟩ := live
        simp only [plans, Bool.false_eq_true, ↓reduceIte, choices t a q xs ids h]
        refine Agree.bind ?_ (fun ?_ => .refl _)
        apply Agree.collect
        intro id
        unfold branch
        apply (Agree.refl (pop m (m.meta id).2 q xs)).bind
        intro base
        apply (Agree.refl (m.go base.1 (m.meta id).1)).bind
        intro dst
        exact (ih t (dst :: base.1 :: base.2)).bind fun _ => .refl _
      · intro x y hx hy
        have empty : x = [] := by
          apply List.eq_nil_iff_forall_not_mem.mpr
          rintro ⟨ids, a⟩ hit
          exact live ⟨a, ids, (plans_iff hx ids a).mp hit⟩
        rw [empty, eq_comm]
        apply List.eq_nil_iff_forall_not_mem.mpr
        rintro ⟨ids, a⟩ hit
        exact live ⟨a, ids, (same ..).mpr ((plans_iff hy ids a).mp hit)⟩

theorem Compatible.unwind {p p' : Probe} (h : Compatible p p') (s : Stack) :
    Agree (Recovery.unwind p s) (Recovery.unwind p' s) := by
  induction s with
  | nil =>
    exact .refl (Recovery.unwind p [])
  | cons q xs ih =>
    simp only [Recovery.unwind]
    apply (h errorToken (q :: xs)).bind
    intro rs
    split
    · exact ih.bind fun _ => .refl _
    · exact .refl _

theorem Compatible.choose {p p' : Probe} (h : Compatible p p') (enabled : Bool) (t : Symbol)
    (ss : List Stack) :
    Agree (Recovery.choose p enabled t ss) (Recovery.choose p' enabled t ss) :=
  (Agree.collect (h t) ss).bind fun _ => .refl _

theorem Compatible.advance {p p' : Probe} (h : Compatible p p') (act : Execute)
    (enabled : Bool) (t : Symbol) (ss : List Stack) :
    Agree (Recovery.advance p act enabled t ss) (Recovery.advance p' act enabled t ss) := by
  unfold Recovery.advance
  apply Agree.bind (h.choose enabled t ss)
  intro d
  cases d with
  | ordinary =>
    apply Agree.refl
  | panic =>
    apply Agree.collect
    intro s
    apply (h.unwind s).bind
    intro paths
    apply Agree.collect
    rintro ⟨n, r⟩
    dsimp only
    cases a : act errorToken r with
    | none =>
      apply Agree.refl
    | some after =>
      exact (h t after).bind fun _ => .refl _

/-- No fuel is needed to compare the predicates. A syntactic miss, including
    on retry, and the first viable error prefix depend only on finite plans. -/
theorem checked_policy {rules : Array (Nat × Nat)} {w : Tables.Witness}
    (ok : Lookahead.check rules w = .ok ()) :
    ∃ m, prepare rules w = .ok m ∧
      (∀ t s, NoAction m false t s ↔ NoAction m true t s) ∧
      (∀ s n r, Closest m false s n r ↔ Closest m true s n r) := by
  obtain ⟨m, prep, _, same, _, _⟩ := Lookahead.check_sound ok
  have fits : ∀ t s r, Fits m false t s r ↔ Fits m true t s r := by
    intro t s r
    cases s with
    | nil =>
      rfl
    | cons =>
      exact same ..
  have miss : ∀ t s, NoAction m false t s ↔ NoAction m true t s := by
    simp only [NoAction, fits, forall_const, iff_self]
  refine ⟨m, prep, miss, ?_⟩
  intro s n r
  constructor
  · intro h
    induction h with
    | here hit =>
      exact .here ((fits ..).mp hit)
    | pop h _ ih =>
      exact .pop ((miss ..).mp h) ih
  · intro h
    induction h with
    | here hit =>
      exact .here ((fits ..).mpr hit)
    | pop h _ ih =>
      exact .pop ((miss ..).mpr h) ih

/-- Apply the same logical stack update as Lookahead.afterShift. -/
private def push (e : Shift) (s : Stack) : Option Stack :=
  match e.append with
  | some extra =>
    let next := s.drop extra
    if next.head? == some e.dst then some next else none
  | none => some (e.dst :: s)

private theorem pushed {e : Shift} {s next : Stack} (h : push e s = some next) :
    afterShift e s next := by
  unfold push at h
  unfold afterShift
  cases a : e.append with
  | none =>
    simp [a] at h
    exact h.symm
  | some extra =>
    simp only [a] at h
    split at h
    · rename_i hit
      cases h
      exact ⟨rfl, eq_of_beq hit⟩
    · contradiction

abbrev Permit := Symbol → Route → Bool

/-- A pure action oracle can veto a route. It cannot choose a different
    stack. This model uses the logical rows before chain compression. -/
def execute (m : Model) (permit : Permit) (t : Symbol) (r : Route) : Option Stack := do
  guard (permit t r)
  let q :: xs := r.2 | none
  let e ← (m.rows[q]?.getD default).shifts.find? (·.term == t)
  push e (q :: xs)

theorem execute_run {r : Route} {permit : Permit} {after : Stack}
    (path : Fits m wide t s r) (done : execute m permit t r = some after) :
    Run m wide [(t, r.1)] s after := by
  cases s with
  | nil =>
    contradiction
  | cons q xs =>
    rcases r with ⟨ids, (_ | ⟨p, ys⟩)⟩
    · simp [execute] at done
    · simp only [execute, bind, Option.bind_eq_some_iff] at done
      obtain ⟨_, _, e, mem, shift⟩ := done
      have term := Array.find?_some mem
      exact ⟨p, ys, e, after, path, Array.mem_of_find?_eq_some mem,
        eq_of_beq term, pushed shift, rfl⟩

theorem Closest.fits {n : Nat} {r : Route} (h : Closest m wide s n r) :
    Fits m wide errorToken (s.drop n) r := by
  induction h with
  | here hit =>
    exact hit
  | pop _ _ ih =>
    exact ih

def Retried (m : Model) (wide : Bool) (permit : Permit) (t : Symbol)
    (n : Nat) (s : Stack) (o : Outcome) : Prop :=
  (o = (.discard n, s) ∧ NoAction m wide t s) ∨
  (o.1 = .retry n ∧ ∃ r, Fits m wide t s r ∧ execute m permit t r = some o.2 ∧
    Run m wide [(t, r.1)] s o.2)

theorem retry_iff {permit : Permit} {n : Nat} {out : List Outcome}
    (done : retry (plans m wide fuel) (execute m permit) t n s = some out) (o : Outcome) :
    o ∈ out ↔ Retried m wide permit t n s o := by
  cases h : plans m wide fuel t s with
  | none =>
    simp [retry, h] at done
  | some rs =>
    have eq : NoAction m wide t s ↔ rs = [] := by
      simp [NoAction, ← routes_iff h, List.eq_nil_iff_forall_not_mem]
    have live : (∃ r, Fits m wide t s r ∧ execute m permit t r = some o.2 ∧
        Run m wide [(t, r.1)] s o.2) ↔ o.2 ∈ rs.filterMap (execute m permit t) := by
      rw [List.mem_filterMap]
      constructor
      · rintro ⟨r, fit, act, _⟩
        exact ⟨r, (routes_iff h r).mpr fit, act⟩
      · rintro ⟨r, hit, act⟩
        have fit := (routes_iff h r).mp hit
        exact ⟨r, fit, act, execute_run fit act⟩
    unfold Retried
    rw [live, eq]
    rcases o with ⟨move, after⟩
    cases rs
    all_goals simp [retry, h] at done
    all_goals simp [← done, eq_comm, and_comm, and_assoc]

/-- Every recovered occurrence takes an actual LR error transition from the
    closest eligible prefix. It then shifts the original symbol or discards
    it on a syntax miss. The reverse implication includes all successful
    action alternatives at that prefix. -/
theorem recover_iff {permit : Permit} {out : List Outcome}
    (done : recover (plans m wide fuel) (execute m permit) t s = some out) (o : Outcome) :
    o ∈ out ↔ ∃ n r next, Closest m wide s n r ∧
      execute m permit errorToken r = some next ∧
      Run m wide [(errorToken, r.1)] (s.drop n) next ∧ Retried m wide permit t n next o := by
  cases h : unwind (plans m wide fuel) s with
  | none =>
    simp [recover, h] at done
  | some paths =>
    simp only [recover, h, bind, Option.bind] at done
    rw [collected done]
    constructor
    · rintro ⟨⟨n, r⟩, mem, ys, step, hit⟩
      have closest := (unwind_iff h n r).mp mem
      dsimp only at step
      cases err : execute m permit errorToken r with
      | none =>
        simp [err] at step
        subst ys
        contradiction
      | some next =>
        simp only [err] at step
        exact ⟨n, r, next, closest, err, execute_run closest.fits err, (retry_iff step o).mp hit⟩
    · rintro ⟨n, r, next, closest, err, _, again⟩
      have mem := (unwind_iff h n r).mpr closest
      obtain ⟨ys, step⟩ := complete done mem
      refine ⟨(n, r), mem, ys, step, ?_⟩
      simp only [err] at step
      exact (retry_iff step o).mpr again

end RustyLR.Recovery
