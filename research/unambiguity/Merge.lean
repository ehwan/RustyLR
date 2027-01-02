import Transport

/-! A certificate on the input of a lookahead merge can be more precise.
    Check a map of action occurrences on the pulled-back rows, including
    their predecessor graph. Use successful plans to exclude new cells. -/
namespace RustyLR.Suffix.Merge
open RustyLR Encoding

def old (s : Source) (l : Lookahead.Model) : Source :=
  {s with states := l.before, rules := l.rules}

def ext (s : Source) (l : Lookahead.Model) : Source :=
  {s with states := l.rows, rules := l.rules}

-- Keep the original occurrence when possible. If additions shifted a
-- reduction, search for a matching target. The coverage check below
-- requires a preimage for each live target occurrence, even duplicates.
def send (s : Source) (l : Lookahead.Model) (b : Site) : Site :=
  let xs := sites (ext s l) b.1
  let eq := fun a => decide (action (ext s l) a = action (old s l) b)
  if eq b then b else (xs.find? eq).getD b

def enabled (s : Source) (l : Lookahead.Model) (a : Site) : Bool :=
  match op (ext s l) a with
  | .shift .. => true
  | .reduce i => (l.old a.1 (token (ext s l) a)).contains i

def compatible (s : Source) (l : Lookahead.Model) (a : Site) : Bool :=
  (match op (ext s l) a with
   | .shift d _ => l.shift a.1 (token (ext s l) a) && (l.pred d).contains a.1
   | .reduce i => (l.ids a.1 (token (ext s l) a)).contains i) &&
  (!enabled s l a || (sites (old s l) a.1).any fun b =>
    send s l b == a && decide (action (old s l) b = action (ext s l) a))

def links (s : Source) (l : Lookahead.Model) : Bool :=
  (l.rows.map (·.gotos) == l.before.map (·.gotos)) &&
  (List.range l.rows.size).all fun q =>
    ((l.rows[q]?.getD default).gotos.toList.all fun e => (l.pred e.dst).contains q) &&
    (sites (ext s l) q).all (compatible s l)

variable {s : Source} {l : Lookahead.Model} {a : Site} {q p : Nat} {xs ys : List Nat}

private theorem local_ok (ok : links s l = true) (pos : a ∈ sites (ext s l) a.1) :
    compatible s l a = true := by
  have lt : a.1 < l.rows.size := by
    apply Decidable.byContradiction
    intro bad
    simp only [sites, actions, ext, Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at pos
    exact List.not_mem_nil pos
  have all := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 a.fst (List.mem_range.mpr lt)
  exact List.all_eq_true.mp (Bool.and_eq_true_iff.mp all).2 a pos

private theorem origin (h : compatible s l a = true) (live : enabled s l a = true) :
    ∃ b ∈ sites (old s l) a.1, b.1 = a.1 ∧ send s l b = a ∧
      token (old s l) b = token (ext s l) a ∧ op (old s l) b = op (ext s l) a := by
  have any := (Bool.and_eq_true_iff.mp h).2
  simp only [live, Bool.not_true, Bool.false_or, List.any_eq_true, Bool.and_eq_true,
    beq_iff_eq, decide_eq_true_eq] at any
  obtain ⟨b, pos, route, eq⟩ := any
  refine ⟨b, pos, ?_, route, congrArg Prod.fst eq, congrArg Prod.snd eq⟩
  obtain ⟨_, _, rfl⟩ := List.mem_map.mp pos
  rfl

private theorem gotos (ok : links s l = true) {i d : Nat} (g : l.go p i = some d) :
    go (old s l) p i = some d ∧ p ∈ l.pred d := by
  have same := congrArg (fun rows : Array (Array Goto) => rows[p]?)
    (eq_of_beq (Bool.and_eq_true_iff.mp ok).1)
  simp only [Array.getElem?_map] at same
  unfold Lookahead.Model.go at g
  cases h : l.rows[p]? with
  | none =>
    simp [h] at g
  | some r =>
    cases h' : l.before[p]? with
    | none =>
      simp [h, h'] at same
    | some r' =>
      simp [h, h'] at same
      cases found : r.gotos.find? (·.nt == i) with
      | none =>
        simp [h, found] at g
      | some e =>
        simp [h, found] at g
        subst d
        have lt := (Array.getElem?_eq_some_iff.mp h).choose
        have all := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 p (List.mem_range.mpr lt)
        have edges := (Bool.and_eq_true_iff.mp all).1
        simp only [h, Option.getD_some] at edges
        exact ⟨by simp [go, old, h', ← same, found], List.contains_iff_mem.mp
          (List.all_eq_true.mp edges e (by simpa using Array.mem_of_find?_eq_some found))⟩

private inductive Stack (l : Lookahead.Model) : Nat → List Nat → Prop
  | bottom (q : Nat) : Stack l q []
  | push {q : Nat} {xs : List Nat} {d : Nat} : q ∈ l.pred d → Stack l q xs → Stack l d (q :: xs)

private theorem dropping {k : Nat} (stack : Stack l q xs) (drop : (q :: xs).drop k = p :: ys) :
    Lookahead.Pop l k q xs p ys ∧ Stack l p ys := by
  induction k generalizing q xs with
  | zero =>
    cases drop
    exact ⟨.zero .., stack⟩
  | succ _ ih =>
    cases stack with
    | bottom =>
      simp at drop
    | push parent tail =>
      obtain ⟨pop, sub⟩ := ih tail drop
      exact ⟨.step parent pop, sub⟩

private theorem land {i d : Nat} (stack : Stack l a.1 xs)
    (step : reduce (ext s l) a i xs = some (d, ys)) :
    ∃ b tail, ys = b :: tail ∧ Stack l b tail ∧
      Lookahead.Pop l (l.meta i).2 a.1 xs b tail ∧ l.go b (l.meta i).1 = some d := by
  unfold reduce at step
  change (do
    let (lhs, k) := l.meta i
    let b :: tail := (a.1 :: xs).drop k | none
    return (← l.go b lhs, b :: tail)) = some (d, ys) at step
  cases mr : l.meta i with
  | mk nt k =>
    simp only [mr] at step
    cases hx : (a.1 :: xs).drop k with
    | nil =>
      simp [hx] at step
    | cons b tail =>
      cases hg : l.go b nt with
      | none =>
        simp [hx, hg] at step
      | some z =>
        simp [hx, hg] at step
        obtain ⟨rfl, rfl⟩ := step
        obtain ⟨pop, sub⟩ := dropping stack hx
        exact ⟨b, tail, rfl, sub, pop, hg⟩

private def FromOld (s : Source) (l : Lookahead.Model) (a : Site)
    (xs : List Nat) (w : List Symbol) (path : List Site) : Prop :=
  ∃ b bs, b ∈ sites (old s l) a.1 ∧ token (old s l) b = token (ext s l) a ∧
    Run (old s l) b xs w bs ∧ (b :: bs).map (send s l) = a :: path

def Kept (l : Lookahead.Model) : Prop :=
  ∀ t atShift q xs ids, Lookahead.Plan l true t atShift q xs ids →
    Lookahead.Plan l false t atShift q xs ids

-- Reconstruct the plan up to the next shift at every prefix of the
-- successful execution. A newly added reduction cannot start such a plan.
private theorem rewind {w : List Symbol} {path : List Site} (ok : links s l = true) (keep : Kept l)
    (pos : a ∈ sites (ext s l) a.1) (stack : Stack l a.1 xs)
    (success : Run (ext s l) a xs w path) :
    (∃ endAt ids, Lookahead.Plan l true (token (ext s l) a) endAt a.1 xs ids) ∧
      FromOld s l a xs w path := by
  induction success with
  | finish sh eof =>
    have local_check := local_ok ok pos
    obtain ⟨b, pb, _, route, t, o⟩ := origin local_check (by simp [enabled, sh])
    have ready := (Bool.and_eq_true_iff.mp local_check).1
    simp only [sh, Bool.and_eq_true] at ready
    exact ⟨⟨_, [], .shift ready.1 rfl⟩, b, [], pb, t, .finish (o.trans sh) (t.trans eof),
      by simp [route]⟩
  | @shift a xs d k ys x w bs sh ne step mem _ ih =>
    have local_check := local_ok ok pos
    obtain ⟨b, pb, base, route, t, o⟩ := origin local_check (by simp [enabled, sh])
    have ready := (Bool.and_eq_true_iff.mp local_check).1
    simp only [sh, Bool.and_eq_true, List.contains_iff_mem] at ready
    have tail : Stack l d ys := by
      cases k with
      | none =>
        cases List.cons.inj step |>.2
        exact .push ready.2 stack
      | some =>
        exact (dropping stack step).2
    have rowX : x.1 = d := by
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp mem
      rfl
    obtain ⟨_, y, p, py, ty, run, eq⟩ := ih (by rwa [rowX]) (by rwa [rowX])
    rw [rowX] at py
    refine ⟨⟨(a.fst :: xs), [], .shift ready.1 rfl⟩, b, y :: p, pb, t, ?_, ?_⟩
    · rw [← ty]
      exact .shift (o.trans sh) (by rwa [t]) (by rwa [base]) py run
    · rw [List.map_cons, eq, route]
  | @pop a xs i d ys x w bs red step mem held _ ih =>
    have local_check := local_ok ok pos
    have ready := (Bool.and_eq_true_iff.mp local_check).1
    simp only [red, List.contains_iff_mem] at ready
    obtain ⟨q, zs, rfl, sub, pop, g⟩ := land stack step
    obtain ⟨prior, edge⟩ := gotos ok g
    have rowX : x.1 = d := by
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp mem
      rfl
    obtain ⟨⟨dst, ids, plan⟩, y, p, py, ty, run, eq⟩ :=
      ih (by rwa [rowX]) (by
          rw [rowX]
          exact .push edge sub)
    rw [held, rowX] at plan
    rw [rowX] at py
    have full : Lookahead.Plan l true (token (ext s l) a) dst a.1 xs (i :: ids) :=
      .reduce ready pop g plan
    have eligible : enabled s l a = true := by
      cases keep (token (ext s l) a) dst a.fst xs (i :: ids) full with
      | reduce oldId =>
        simpa [enabled, red] using oldId
    obtain ⟨b, pb, base, route, t, o⟩ := origin local_check eligible
    have drop : (b.1 :: xs).drop (l.meta i).2 = q :: zs := by
      rw [base]
      exact drop_pop pop
    have oldLand : reduce (old s l) b i xs = some (d, q :: zs) := by
      change (b.1 :: xs).drop (rule (old s l) i).2 = q :: zs at drop
      change go (old s l) q (rule (old s l) i).1 = some d at prior
      simp only [reduce, drop, prior]
      rfl
    exact ⟨⟨dst, (i :: ids), full⟩, b, y :: p, pb, t, .pop (o.trans red) oldLand py
      (ty.trans (held.trans t.symm)) run, by rw [List.map_cons, eq, route]⟩


private theorem from_old (ok : links s l = true) (keep : Kept l) {start : Nat}
    {word : List Nat} {path : List Site}
    (h : Accepts (ext s l) start word path) :
    ∃ p, Accepts (old s l) start word p ∧ p.map (send s l) = path := by
  obtain ⟨a, path, rfl, pos, t, run⟩ := h
  have root : a.1 = 0 := by
    obtain ⟨_, _, rfl⟩ := List.mem_map.mp pos
    rfl
  obtain ⟨_, b, bs, pb, tb, prior, eq⟩ := rewind ok keep (by rwa [root]) (.bottom a.fst) run
  exact ⟨(b :: bs), ⟨b, bs, rfl, by rwa [← root], tb.trans t, prior⟩, eq⟩

theorem preserve (ok : links s l = true) (keep : Kept l)
    (unique : Unique (old s l)) : Unique (ext s l) := by
  intro start word p q left right
  obtain ⟨x, hx, rfl⟩ := from_old ok keep left
  obtain ⟨y, hy, rfl⟩ := from_old ok keep right
  rw [unique hx hy]

private def table (m : Source) : Tables.Table := m.states.map fun r =>
  ⟨(r.reductions, r.preferences), Tables.edges r⟩

-- The composed image is untrusted. Check it directly between the
-- extended rows and the final expanded table. This includes all offsets.
def connected (m : Source) (l : Lookahead.Model) (f : Tables.Image) : Bool :=
  let a := ext m l
  links m l && supported (old m l) &&
    decide (Transport.view m (table a) = a) &&
    decide (Transport.view m (table m) = m) &&
    Tables.checkRows (table a) (table m) f && Transport.rigid a f

theorem recover {f : Tables.Image} {start : Nat} {word : List Nat} {path : List Site}
    (keep : Kept l) (ok : connected s l f = true)
    (h : Accepts s start word path) :
    ∃ p, Accepts (old s l) start word p ∧ (p.map (send s l)).map (Transport.site f) = path := by
  simp only [connected, Bool.and_eq_true, decide_eq_true_eq] at ok
  obtain ⟨⟨⟨⟨⟨valid, _⟩, ea⟩, eb⟩, rows⟩, fix⟩ := ok
  obtain ⟨x, hx, rfl⟩ := Transport.lift (s := s) (start := start) (word := word) (path := path)
    rows (by rwa [ea]) (by rwa [eb])
  rw [ea] at hx
  obtain ⟨p, hp, rfl⟩ := from_old valid keep hx
  exact ⟨p, hp, rfl⟩

theorem connected_sound {f : Tables.Image} (keep : Kept l) (ok : connected s l f = true)
    (h : Unique (old s l)) : Unique s := by
  intro start word p q left right
  obtain ⟨x, hx, rfl⟩ := recover keep ok left
  obtain ⟨y, hy, rfl⟩ := recover keep ok right
  rw [h hx hy]

def checkLift (m : Source) (l : Lookahead.Model) (f : Tables.Image) (c : Certificate) : Bool :=
  connected m l f && replay (old m l) c

theorem lift_sound {f : Tables.Image} {c : Certificate} (keep : Kept l)
    (ok : checkLift s l f c = true) : Unique s := by
  obtain ⟨link, cert⟩ := Bool.and_eq_true_iff.mp ok
  exact connected_sound keep link (replay_sound cert)

def verify (m : Source) (w : Tables.Witness) (f : Tables.Image) (c : Certificate) : Bool :=
  match Lookahead.check m.rules w, Lookahead.prepare m.rules w with
  | .ok (), .ok l => checkLift m l f c
  | _, _ => false

theorem verify_sound {w : Tables.Witness} {f : Tables.Image} {c : Certificate}
    (ok : verify s w f c = true) : Unique s := by
  unfold verify at ok
  split at ok
  · rename_i l checked prepared
    obtain ⟨model, h, _, plans, _⟩ := Lookahead.check_sound checked
    cases Except.ok.inj (h.symm.trans prepared)
    exact lift_sound (fun _ _ _ _ _ => (plans ..).mpr) ok
  · contradiction

end RustyLR.Suffix.Merge
