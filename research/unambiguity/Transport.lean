import Expanded

/-! A many-to-one state image need not be injective on rows. It is
    injective on accepting histories from the same initial configuration.
    This direction requires no inverse for append-fold destinations. -/
namespace RustyLR.Suffix.Transport
open RustyLR Encoding Tables

def view (s : Source) (t : Table) : Source := {s with states := t.map unpack}
def addr (f : Image) (q : Nat) := (f[q]?.join).getD 0
def mapped (f : Image) (q : Nat) := (f[q]?.join).isSome = true
def site (f : Image) (a : Site) : Site := (addr f a.1, a.2)
def rename (f : Image) : Op → Op
  | .shift d k => .shift (addr f d) k
  | .reduce i => .reduce i

variable {s : Source} {u v : Table} {f : Image} {q i : Nat}

private theorem row (ok : checkRows u v f = true) (h : mapped f q) :
    ∃ r, u[q]? = some r ∧ v[addr f q]? = some (translate f r) ∧
      ∀ e ∈ r.edges, mapped f e.2 := by
  obtain ⟨j, hj⟩ := Option.isSome_iff_exists.mp h
  have lt : q < f.size := by
    apply Decidable.byContradiction
    intro bad
    simp [Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at hj
  have yes := Array.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 q (by simpa using lt)
  rw [Array.getElem_range] at yes
  unfold cell at yes
  rw [hj] at yes
  cases hr : u[q]? with
  | none =>
    simp [hr] at yes
  | some r =>
    simp only [hr, Bool.and_eq_true, decide_eq_true_eq] at yes
    refine ⟨r, rfl, by simpa [addr, hj] using yes.2, ?_⟩
    intro e he
    obtain ⟨j, b, rfl⟩ := Array.getElem_of_mem he
    exact Array.all_eq_true.mp yes.1 j b

private theorem shifts (r : Tables.Row) (f : Image) :
    (unpack (translate f r)).shifts =
      (unpack r).shifts.map (fun e => {e with dst := addr f e.dst}) := by
  simp only [unpack, translate, Array.filterMap_map, Array.map_filterMap]
  congr 1
  funext ⟨l, d⟩
  cases l
  all_goals rfl

private theorem gotos (r : Tables.Row) (f : Image) :
    (unpack (translate f r)).gotos =
      (unpack r).gotos.map (fun e => {e with dst := addr f e.dst}) := by
  simp only [unpack, translate, Array.filterMap_map, Array.map_filterMap]
  congr 1
  funext ⟨l, d⟩
  cases l
  all_goals rfl

private theorem acts (s : Source) (ok : checkRows u v f = true) (h : mapped f q) :
    actions (view s v) (addr f q) =
      (actions (view s u) q).map (fun (t, o) => (t, rename f o)) := by
  obtain ⟨r, hu, hv, _⟩ := row ok h
  simp only [actions, view, Array.getElem?_map, hu, hv, Option.map_some, Option.getD_some, shifts,
    Array.toList_map, List.map_append, List.map_map, List.map_flatMap]
  rfl

private theorem at_site {a : Site} (ok : checkRows u v f = true) (h : mapped f q)
    (pos : a ∈ sites (view s u) q) :
    site f a ∈ sites (view s v) (addr f q) ∧ a.1 = q ∧
    token (view s v) (site f a) = token (view s u) a ∧
    op (view s v) (site f a) = rename f (op (view s u) a) := by
  obtain ⟨i, hi, rfl⟩ := List.mem_map.mp pos
  have lt := List.mem_range.mp hi
  refine ⟨List.mem_map.mpr ⟨i, ?_, rfl⟩, rfl, ?_⟩
  · simpa only [acts s ok h, List.length_map] using hi
  · simp only [token, op, action, site, acts s ok h, List.getElem?_map,
      List.getElem?_eq_getElem lt, Option.map_some, Option.getD_some, and_self]

private theorem shift_target {a : Site} {d : Nat} {k : Option Nat}
    (ok : checkRows u v f = true) (h : mapped f a.1)
    (pos : a ∈ sites (view s u) a.1) (sh : op (view s u) a = .shift d k) : mapped f d := by
  obtain ⟨r, hu, _, all⟩ := row ok h
  have mem : (action (view s u) a) ∈ actions (view s u) a.1 := by
    obtain ⟨i, hi, eq⟩ := List.mem_map.mp pos
    have lt : a.2 < (actions (view s u) a.1).length := by
      rw [← show i = a.2 from congrArg Prod.snd eq]
      exact List.mem_range.mp hi
    simp only [action, List.getElem?_eq_getElem lt, Option.getD_some]
    exact List.getElem_mem lt
  rw [show action (view s u) a = (token (view s u) a, .shift d k) from Prod.ext rfl sh] at mem
  simp only [actions, view, Array.getElem?_map, hu, Option.map_some, Option.getD_some,
    List.mem_append, List.mem_map, List.mem_flatMap] at mem
  rcases mem with ⟨e, inEdge, eq⟩ | ⟨_, _, _, _, bad⟩
  · obtain ⟨⟨l, z⟩, edge, res⟩ := Array.mem_filterMap.mp
      (show e ∈ (unpack r).shifts by simpa using inEdge)
    cases l with
    | goto =>
      contradiction
    | shift =>
      cases Option.some.inj res
      simp only [Prod.mk.injEq, Op.shift.injEq] at eq
      rw [← eq.2.1]
      exact all _ edge
  · simp at bad

private theorem go_target {d : Nat} (ok : checkRows u v f = true) (h : mapped f q)
    (dst : go (view s u) q i = some d) :
    go (view s v) (addr f q) i = some (addr f d) ∧ mapped f d := by
  obtain ⟨r, hu, hv, all⟩ := row ok h
  simp [go, view, hu, hv, gotos, Array.find?_map, Function.comp_def] at dst ⊢
  cases found : (unpack r).gotos.find? (·.nt == i) with
  | none =>
    simp [found] at dst
  | some e =>
    simp [found] at dst
    subst d
    refine ⟨by simp, ?_⟩
    obtain ⟨⟨l, z⟩, edge, res⟩ := Array.mem_filterMap.mp (Array.mem_of_find?_eq_some found)
    cases l with
    | shift =>
      contradiction
    | goto =>
      cases Option.some.inj res
      exact all _ edge

private theorem moved {a : Site} {xs ys : List Nat} {d : Nat} {k : Option Nat}
    (valid : ∀ q ∈ a.1 :: xs, mapped f q) (target : mapped f d)
    (step : shiftStack d k (a.1 :: xs) = d :: ys) :
    shiftStack (addr f d) k ((site f a).1 :: xs.map (addr f)) =
        addr f d :: ys.map (addr f) ∧
    ∀ q ∈ d :: ys, mapped f q := by
  constructor
  · have mappedStep := congrArg (List.map (addr f)) step
    cases k
    all_goals simpa [site, shiftStack, List.map_drop] using mappedStep
  · rw [← step]
    cases k with
    | none =>
      exact List.forall_mem_cons.mpr ⟨target, valid⟩
    | some =>
      exact fun x mem => valid x (List.mem_of_mem_drop mem)

private theorem popped {a : Site} {xs ys : List Nat} {d : Nat}
    (ok : checkRows u v f = true) (valid : ∀ q ∈ a.1 :: xs, mapped f q)
    (land : reduce (view s u) a i xs = some (d, ys)) :
    reduce (view s v) (site f a) i (xs.map (addr f)) = some (addr f d, ys.map (addr f)) ∧
    ∀ q ∈ d :: ys, mapped f q := by
  simp only [reduce, rule, view] at land ⊢
  cases mr : s.rules[i]?.getD (0, 0) with
  | mk lhs n =>
    simp only [mr] at land ⊢
    cases pop : (a.1 :: xs).drop n with
    | nil =>
      simp [pop] at land
    | cons b tail =>
      have sub : ∀ q ∈ b :: tail, mapped f q := by
        rw [← pop]
        exact fun x mem => valid x (List.mem_of_mem_drop mem)
      cases hg : go (view s u) b lhs with
      | none =>
        unfold view at hg
        simp [pop, hg] at land
      | some e =>
        obtain ⟨goto, good⟩ := go_target ok (sub b (by simp)) hg
        unfold view at hg goto
        simp [pop, hg] at land
        obtain ⟨rfl, rfl⟩ := land
        refine ⟨?_, List.forall_mem_cons.mpr ⟨good, sub⟩⟩
        have eq := congrArg (List.map (addr f)) pop
        simp only [List.map_drop, List.map_cons] at eq
        simp [site, eq, goto]

private theorem run {a : Site} {xs : List Nat} {w : List Symbol} {path : List Site}
    (ok : checkRows u v f = true)
    (pos : a ∈ sites (view s u) a.1) (valid : ∀ q ∈ a.1 :: xs, mapped f q)
    (accepted : Run (view s u) a xs w path) :
    Run (view s v) (site f a) (xs.map (addr f)) w (path.map (site f)) := by
  induction accepted with
  | finish sh eof =>
    obtain ⟨_, _, held, act⟩ := at_site ok (valid _ List.mem_cons_self) pos
    rw [sh] at act
    exact .finish act (held.trans eof)
  | @shift a xs d k ys b w bs sh ne after mem more ih =>
    have top := valid a.fst List.mem_cons_self
    obtain ⟨_, _, held, act⟩ := at_site ok top pos
    have target := shift_target ok top pos sh
    obtain ⟨land, tail⟩ := moved valid target after
    obtain ⟨memb, rowb, term, _⟩ := at_site ok target mem
    rw [← term]
    refine .shift (act.trans (congrArg (rename f) sh)) ?_ land memb ?_
    · rwa [held]
    apply ih
    all_goals rwa [rowb]
  | @pop a xs i d ys b w bs red land mem tok more ih =>
    obtain ⟨_, _, held, act⟩ := at_site ok (valid a.fst List.mem_cons_self) pos
    obtain ⟨goto, tail⟩ := popped ok valid land
    obtain ⟨memb, rowb, term, _⟩ := at_site ok (tail d List.mem_cons_self) mem
    refine .pop (act.trans (congrArg (rename f) red)) goto memb (term.trans (tok.trans held.symm)) ?_
    apply ih
    all_goals rwa [rowb]

/-- Rooted success survives a checked row image. The input and production
    metadata are fixed across this step. Unreachable rows need no image. -/
theorem accepts {start : Nat} {word : List Nat} {path : List Site} (ok : checkRows u v f = true)
    (h : Accepts (view s u) start word path) :
    Accepts (view s v) start word (path.map (site f)) := by
  obtain ⟨a, p, rfl, mem, t, success⟩ := h
  have root : f[0]?.join = some 0 := by
    exact eq_of_beq (Bool.and_eq_true_iff.mp ok).1
  have zero : mapped f 0 := by
    simp [mapped, root]
  obtain ⟨pos, base, token, _⟩ := at_site ok zero mem
  rw [show addr f 0 = 0 by simp [addr, root]] at pos
  exact ⟨(site f a), _, rfl, pos, token.trans t, run ok (by rwa [base]) (by simp [base, zero]) success⟩

theorem reflects (s : Source) (ok : checkRows u v f = true) (h : Unique (view s v)) :
    Unique (view s u) := by
  intro start word p q l r
  have same := h (accepts ok l) (accepts ok r)
  apply slots_injective l r
  have eq := congrArg (List.map Prod.snd) same
  simp only [List.map_map] at eq
  exact eq

-- For the converse, an append tests equality with an existing stack
-- frame. The image must not turn an unequal frame into that target.
def rigid (m : Source) (f : Image) : Bool :=
  (List.range m.states.size).all fun q => (sites m q).all fun a =>
    match op m a with
    | .shift d (some _) => (List.range f.size).all fun b =>
        !(f[b]?.join).isSome || addr f b != addr f d || b == d
    | _ => true

private theorem preimage {b : Site} (ok : checkRows u v f = true) (h : mapped f q)
    (mem : b ∈ sites (view s v) (addr f q)) :
    ∃ a ∈ sites (view s u) q, site f a = b := by
  obtain ⟨i, hi, rfl⟩ := List.mem_map.mp mem
  exact ⟨(q, i), List.mem_map.mpr ⟨i, by simpa only [acts s ok h, List.length_map] using hi, rfl⟩, rfl⟩

private theorem unshift {a : Site} {xs zs : List Nat} {d : Nat} {k : Option Nat}
    (fix : rigid (view s u) f = true) (pos : a ∈ sites (view s u) a.1)
    (opA : op (view s u) a = .shift d k)
    (valid : ∀ q ∈ a.1 :: xs, mapped f q) (target : mapped f d)
    (after : shiftStack (addr f d) k ((site f a).1 :: xs.map (addr f)) = addr f d :: zs) :
    ∃ ys, shiftStack d k (a.1 :: xs) = d :: ys ∧ ys.map (addr f) = zs ∧
      ∀ q ∈ d :: ys, mapped f q := by
  cases k with
  | none =>
    exact ⟨a.1 :: xs, rfl, (List.cons.inj after).2, List.forall_mem_cons.mpr ⟨target, valid⟩⟩
  | some k =>
    have eq : ((a.1 :: xs).drop k).map (addr f) = addr f d :: zs := by
      rw [List.map_drop]
      exact after
    obtain ⟨b, ys, drop, be, tail⟩ := List.map_eq_cons_iff.mp eq
    have sub : ∀ q ∈ b :: ys, mapped f q := by
      rw [← drop]
      exact fun x h => valid x (List.mem_of_mem_drop h)
    have within : a.1 < (view s u).states.size := by
      apply Decidable.byContradiction
      intro bad
      simp only [sites, actions, Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at pos
      exact List.not_mem_nil pos
    have g := List.all_eq_true.mp (List.all_eq_true.mp fix a.fst (List.mem_range.mpr within)) a pos
    rw [opA] at g
    have mb := sub b List.mem_cons_self
    have lt : b < f.size := by
      apply Decidable.byContradiction
      intro bad
      simp [mapped, Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at mb
    have eqd := List.all_eq_true.mp g b (List.mem_range.mpr lt)
    unfold mapped at mb
    simp [mb, be] at eqd
    subst b
    exact ⟨ys, drop, tail, sub⟩

private theorem unpop {a : Site} {xs zs : List Nat} {z : Nat}
    (ok : checkRows u v f = true) (valid : ∀ q ∈ a.1 :: xs, mapped f q)
    (land : reduce (view s v) (site f a) i (xs.map (addr f)) = some (z, zs)) :
    ∃ d ys, reduce (view s u) a i xs = some (d, ys) ∧ addr f d = z ∧
      ys.map (addr f) = zs ∧ ∀ q ∈ d :: ys, mapped f q := by
  suffices ∃ d ys, reduce (view s u) a i xs = some (d, ys) by
    obtain ⟨d, ys, old⟩ := this
    obtain ⟨new, sub⟩ := popped ok valid old
    cases Option.some.inj (new.symm.trans land)
    exact ⟨d, ys, old, rfl, rfl, sub⟩
  change (do
    let (lhs, k) := rule (view s u) i
    let b :: ys := ((a.1 :: xs).map (addr f)).drop k | none
    return (← go (view s v) b lhs, b :: ys)) = some (z, zs) at land
  unfold reduce
  cases mr : rule (view s u) i with
  | mk lhs n =>
    simp only [mr, ← List.map_drop] at land
    cases pop : (a.1 :: xs).drop n with
    | nil =>
      simp [pop] at land
    | cons b tail =>
      have mb := valid b (List.mem_of_mem_drop (i := n) (by simp [pop]))
      obtain ⟨r, hu, hv, _⟩ := row ok mb
      simp [pop, go, view, hv, gotos, Array.find?_map, Function.comp_def] at land
      simp [go, view]
      cases h : (unpack r).gotos.find? (·.nt == lhs)
      all_goals simp_all

private theorem lift_run {a : Site} {xs : List Nat} {w : List Symbol} {path : List Site}
    (ok : checkRows u v f = true)
    (fix : rigid (view s u) f = true) (pos : a ∈ sites (view s u) a.1)
    (valid : ∀ q ∈ a.1 :: xs, mapped f q)
    (success : Run (view s v) (site f a) (xs.map (addr f)) w path) :
    ∃ p, Run (view s u) a xs w p ∧ p.map (site f) = path := by
  induction path generalizing a xs w
  all_goals
    have top := valid a.fst List.mem_cons_self
    obtain ⟨_member, _base, held, act⟩ := at_site ok top pos

  case nil =>
    cases success with
    | finish sh last =>
      rw [act] at sh
      cases opA : op (view s u) a with
      | reduce =>
        simp [opA, rename] at sh
      | shift =>
        exact ⟨[], .finish opA (held.symm.trans last), rfl⟩
  case cons b bs ih =>
    cases success with
    | shift sh ne step mem more =>
      rw [act] at sh
      cases opA : op (view s u) a with
      | reduce =>
        simp [opA, rename] at sh
      | shift d k =>
        rw [opA, rename] at sh
        obtain ⟨rfl, rfl⟩ := Op.shift.inj sh
        have target := shift_target ok top pos opA
        obtain ⟨ys, land, rfl, sub⟩ := unshift fix pos opA valid target step
        obtain ⟨b', pos', rfl⟩ := preimage ok target mem
        obtain ⟨_, rowb, t, _⟩ := at_site ok target pos'
        obtain ⟨p, tail, rfl⟩ := ih (by rwa [rowb]) (by rwa [rowb]) more
        rw [t]
        exact ⟨_, .shift opA (by rwa [← held]) land pos' tail, rfl⟩
    | pop red land mem tok more =>
      rw [act] at red
      cases opA : op (view s u) a with
      | shift =>
        simp [opA, rename] at red
      | reduce i =>
        rw [opA, rename] at red
        cases Op.reduce.inj red
        obtain ⟨d, ys, old, rfl, rfl, sub⟩ := unpop ok valid land
        have target := sub d List.mem_cons_self
        obtain ⟨b', pos', rfl⟩ := preimage ok target mem
        obtain ⟨_, rowb, t, _⟩ := at_site ok target pos'
        obtain ⟨p, tail, rfl⟩ := ih (by rwa [rowb]) (by rwa [rowb]) more
        exact ⟨_, .pop opA old pos' (t.symm.trans (tok.trans held)) tail, rfl⟩

theorem lift {start : Nat} {word : List Nat} {path : List Site} (ok : checkRows u v f = true)
    (fix : rigid (view s u) f = true)
    (h : Accepts (view s v) start word path) :
    ∃ p, Accepts (view s u) start word p ∧ p.map (site f) = path := by
  obtain ⟨a, p, rfl, mem, t, success⟩ := h
  have root : f[0]?.join = some 0 := by
    exact eq_of_beq (Bool.and_eq_true_iff.mp ok).1
  have zero : mapped f 0 := by
    simp [mapped, root]
  rw [← show addr f 0 = 0 by simp [addr, root]] at mem
  obtain ⟨a', pos, rfl⟩ := preimage ok zero mem
  obtain ⟨_, base, token, _⟩ := at_site ok zero pos
  obtain ⟨path, run, rfl⟩ := lift_run (xs := []) ok fix (by rwa [base]) (by simp [base, zero]) success
  exact ⟨_, ⟨a', path, rfl, pos, token.symm.trans t, run⟩, rfl⟩

theorem preserves (ok : checkRows u v f = true) (fix : rigid (view s u) f = true)
    (h : Unique (view s u)) : Unique (view s v) := by
  intro start word p q l r
  obtain ⟨p, hp, rfl⟩ := lift ok fix l
  obtain ⟨q, hq, rfl⟩ := lift ok fix r
  rw [h hp hq]

/-- Prune, Minimize and Compress use this exact check. The same result
    applies to the exact quotient of Merge's extended rows. -/
theorem pass (s : Source) {w : Witness} (ok : Tables.check w = .ok ()) :
    ∃ a b f, prepare w = .ok (a, b, f) ∧
      (∀ {start word p}, Accepts (view s a) start word p →
        Accepts (view s b) start word (p.map (site f))) ∧
      (Unique (view s b) → Unique (view s a)) ∧
      (rigid (view s a) f = true → Unique (view s a) → Unique (view s b)) := by
  unfold Tables.check at ok
  cases h : prepare w with
  | error e =>
    simp [h, bind, Except.bind] at ok
  | ok triple =>
    obtain ⟨a, b, f⟩ := triple
    have rows : checkRows a b f = true := by
      cases z : checkRows a b f with
      | true =>
        rfl
      | false =>
        simp [h, bind, Except.bind, z, throw] at ok
    exact ⟨a, b, f, rfl, fun h => accepts rows h, reflects s rows, fun fix unique => preserves rows fix unique⟩

end RustyLR.Suffix.Transport
