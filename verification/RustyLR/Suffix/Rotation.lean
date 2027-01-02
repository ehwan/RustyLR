import RustyLR.Suffix.Refinement

/-! A rotated loop saves an unbounded number of stack frames. At an
    exit, replay a silent last-item reduction and then discharge every
    earlier item on the very same held token. -/
namespace RustyLR.Suffix.Refinement
open Encoding

variable {p : Model} {a b : Site} {t : Symbol} {u d : Nat}
  {xs ys zs : List Nat} {word : List Symbol} {ms : List Nat}

-- xs omits the current top u. The held token t precedes word.
def Realizes (p : Model) (u : Nat) (xs : List Nat) (t : Symbol) (word : List Symbol)
    (ms : List Nat) : Prop :=
  ∃ a rest, a ∈ sites p.before u ∧ token p.before a = t ∧
    Run p.before a xs word rest ∧ p.project (a :: rest) = ms

private theorem decide_cons (m : Source) (b : Site) (rest : List Site) :
    decisions m (b :: rest) = (mark m b).toList ++ decisions m rest := by
  rw [decisions, List.filterMap_cons]
  cases mark m b
  all_goals rfl

private theorem project_cons (p : Model) (a : Site) (rest : List Site) :
    p.project (a :: rest) = (p.label a).toList ++ p.project rest := by
  rw [Model.project, List.filterMap_cons]
  cases p.label a
  all_goals rfl

private theorem pop_sound {base width raw : Nat} {choice : Option Nat}
    (skip : matchesPop p t raw width base u choice = true)
    (land : (raw :: xs).drop width = base :: zs)
    (after : Realizes p u (base :: zs) t word ms) :
    Realizes p raw xs t word (choice.toList ++ ms) := by
  obtain ⟨a, mem, matchA⟩ := List.any_eq_true.mp skip
  obtain ⟨ha, tok⟩ := List.mem_filter.mp mem
  have ta := beq_iff_eq.mp tok
  obtain ⟨quiet, allowed⟩ := Bool.and_eq_true_iff.mp matchA
  cases e : op p.before a with
  | shift =>
    simp [e] at allowed
  | reduce i =>
    simp only [e, Bool.and_eq_true, beq_iff_eq] at allowed
    have step : reduce p.before a i xs = some (u, base :: zs) := by
      simp only [reduce, row_of ha, allowed.1, land, allowed.2]
      rfl
    obtain ⟨y, rest, py, ty, run, marks⟩ := after
    refine ⟨a, y :: rest, ha, ta, .pop e step py (ty.trans ta.symm) run, ?_⟩
    rw [project_cons, beq_iff_eq.mp quiet, marks]

theorem silent_sound {base width raw : Nat}
    (skip : silent p t raw width base u = true)
    (land : (raw :: xs).drop width = base :: zs)
    (after : Realizes p u (base :: zs) t word ms) :
    Realizes p raw xs t word ms :=
  pop_sound (choice := none) skip land after

/-- Each concrete choice of an old class for the next token is
    independent of earlier choices, even for a repeated merged class. -/
inductive Related (p : Model) : List Symbol → List Symbol → Prop
  | nil : Related p [] []
  | cons {t v : Symbol} {x y : List Symbol} :
      t ∈ p.tokens v → Related p x y → Related p (t :: x) (v :: y)

theorem prepend {x y : List Site} (ok : compatible p a b = true)
    (eq : p.project x = decisions p.after y) :
    p.project (a :: x) = decisions p.after (b :: y) := by
  have same := beq_iff_eq.mp (Bool.and_eq_true_iff.mp ok).1
  rw [project_cons, decide_cons, same, eq]

theorem every_at {test : Site → Symbol → Bool} (ok : every p d test = true)
    (pos : b ∈ sites p.after d)
    (held : t ∈ p.tokens (token p.after b)) : test b t = true :=
  List.all_eq_true.mp (List.all_eq_true.mp ok b pos) t held

theorem real_token (held : t ∈ p.tokens (token p.after b))
    (ne : token p.after b ≠ eof) : t ≠ eof := by
  intro e
  rw [e] at held
  unfold Model.tokens at held
  split at held
  · obtain ⟨_, _, bad⟩ := List.mem_map.mp held
    simp [eof] at bad
  · exact ne (List.mem_singleton.mp held).symm

/-- A nested match can consume any number of optimized actions. On a
    successful run it returns at its own exit with the original caller
    still on both stacks. Only the remaining decisions are passed back. -/
def Enter.Sound (p : Model) (inner : Enter) (n : Nat) : Prop :=
  ∀ {q z : Frame} {raw d : Nat}, inner q raw d = some z →
  ∀ {b : Site} {t : Symbol} {word v : List Symbol} {path : List Site} {xs ys : List Nat},
    path.length < n →
    b ∈ sites p.after d → t ∈ p.tokens (token p.after b) → Related p word v →
    Run p.after b (q.2 :: ys) v path →
    (∀ {c t' us vs rest}, rest.length ≤ path.length → c ∈ sites p.after z.2 →
      t' ∈ p.tokens (token p.after c) → (findSite p z.1 c t').isSome = true →
      Related p us vs → Run p.after c (q.2 :: ys) vs rest →
      Realizes p z.1 (q.1 :: xs) t' us (decisions p.after (c :: rest))) →
    Realizes p raw (q.1 :: xs) t word (decisions p.after (b :: path))

variable {inner : Enter} {limit : Nat}

private theorem Enter.Sound.weaken {n : Nat} (h : Enter.Sound p inner n) (le : limit ≤ n) :
    Enter.Sound p inner limit := by
  intro q z raw d link b t word v path xs ys len pos held w run exit
  exact h link (Nat.lt_of_lt_of_le len le) pos held w run exit

variable {r : Loop} {base raw parent : Nat}

/-- The two possible entries to a pending stack are the last-item
    reduction and the recursive reduction after one more item. -/
private def Returns (p : Model) (r : Loop) (base raw d : Nat) (xs us : List Nat) : Prop :=
  ∀ {b : Site} {t : Symbol} {word ms}, b ∈ sites p.after d →
    t ∈ p.tokens (token p.after b) → (findSite p r.exit b t).isSome = true →
    Realizes p r.exit (base :: xs) t word ms →
    Realizes p raw us t word ms ∧
      Realizes p r.unwind (r.extra ++ raw :: us) t word ms

private theorem initial (ok : r.check p inner base raw d parent = true) :
    Returns p r base raw d xs (base :: xs) := by
  intro b t w ms pos held exit h
  have actions := every_at (Bool.and_eq_true_iff.mp ok).2 pos held
  simp only [exit, ite_true, Bool.and_eq_true] at actions
  exact ⟨silent_sound actions.1.1.1 rfl h,
    silent_sound actions.1.1.2 (by
        cases e : r.separator
        all_goals simp [Loop.extra, e]) h⟩

private theorem extend (ok : r.check p inner base raw d parent = true)
    (ret : Returns p r base raw d xs ys) :
    Returns p r base raw d xs (r.extra ++ raw :: ys) := by
  intro b t w ms pos held exit h
  have actions := every_at (Bool.and_eq_true_iff.mp ok).2 pos held
  simp only [exit, ite_true, Bool.and_eq_true] at actions
  have more := (ret pos held exit h).2
  cases e : r.separator
  all_goals simp only [Loop.extra, Loop.caller, e, Option.map_none,
    Option.map_some, Option.toList_none, Option.toList_some, Option.getD_none, Option.getD_some,
    List.nil_append, List.cons_append] at actions more ⊢
  all_goals exact ⟨silent_sound actions.1.2 rfl more, silent_sound actions.2 rfl more⟩

-- Decompose one loop shift on the optimized side. Replaying its old
-- counterpart changes the stored payload independently of the stack.
private theorem advance {dst : Nat} {k : Option Nat} {v : List Symbol} {path : List Site}
    (step : follows p b t u dst d k = true) (held : t ∈ p.tokens (token p.after b))
    (inputs : Related p word v) (success : Run p.after b ys v path) :
    ∃ y zs t' us vs rest, path = y :: rest ∧ y ∈ sites p.after d ∧
      t' ∈ p.tokens (token p.after y) ∧ Related p us vs ∧ Run p.after y zs vs rest ∧
      shiftStack d k (b.1 :: ys) = d :: zs ∧
      (∀ xs, Realizes p dst (u :: xs) t' us (decisions p.after (y :: rest)) →
        Realizes p u xs t word (decisions p.after (b :: path))) := by
  simp only [follows, Bool.and_eq_true, bne_iff_ne, decide_eq_true_eq, Option.any_eq_true] at step
  obtain ⟨⟨ne, opB⟩, a, found, opA⟩ := step
  obtain ⟨pos, ta⟩ := List.mem_filter.mp (List.mem_of_find?_eq_some found)
  have fit := List.find?_some found
  cases success with
  | finish _ last =>
    contradiction
  | pop red =>
    simp [opB] at red
  | @shift _ _ _ _ zs y vs rest sh _ land mem tail =>
    cases opB.symm.trans sh
    cases inputs with
    | @cons t' _ us _ next more =>
      refine ⟨y, zs, t', us, vs, rest, rfl, mem, next, more, tail, land, ?_⟩
      intro xs h
      obtain ⟨z, zs, pz, tz, hz, marks⟩ := h
      have tok := beq_iff_eq.mp ta
      refine ⟨a, z :: zs, pos, tok, ?_, prepend fit marks⟩
      rw [← tz]
      exact .shift opA (by
          rw [tok]
          exact real_token held ne)
        (by
            rw [row_of pos]
            rfl) pz hz

theorem handoff_sound {width : Nat} {v : List Symbol} {path : List Site}
    (ok : handoff p u width base d = true) (pos : b ∈ sites p.after u)
    (drop : (u :: ys).drop width = base :: zs) (h : Run p.after b ys v path) :
    ∃ c rest, path = c :: rest ∧ c ∈ sites p.after d ∧ token p.after c = token p.after b ∧
      Run p.after c (base :: zs) v rest ∧ decisions p.after (b :: path) = decisions p.after (c :: rest) := by
  obtain ⟨quiet, step⟩ := Bool.and_eq_true_iff.mp (List.all_eq_true.mp ok b pos)
  cases h with
  | finish sh _ | shift sh =>
    simp [sh] at step
  | @pop _ _ j new stack c v rest red land mem held tail =>
    simp only [red, Bool.and_eq_true, beq_iff_eq] at step
    have target : reduce p.after b j ys = some (d, base :: zs) := by
      simp only [reduce, row_of pos, step.1, drop, step.2]
      rfl
    cases Option.some.inj (land.symm.trans target)
    refine ⟨c, rest, rfl, mem, held, tail, ?_⟩
    rw [decisions, List.filterMap_cons, Option.isNone_iff_eq_none.mp quiet]
    rfl

private def Resume (p : Model) (raw d : Nat) (xs ys : List Nat) (limit : Nat) : Prop :=
  ∀ {b : Site} {t : Symbol} {word v : List Symbol} {path : List Site},
    path.length < limit → b ∈ sites p.after d → t ∈ p.tokens (token p.after b) →
    Related p word v → Run p.after b ys v path →
    Realizes p raw xs t word (decisions p.after (b :: path))

private theorem hop_sound {q : Frame} {v : Nat} {k : Option Nat}
    (edge : hop p q b t v k = some u) : follows p b t q.1 u v k = true := by
  obtain ⟨e, found, rfl⟩ := Option.map_eq_some_iff.mp edge
  have step := List.find?_some found
  exact step

theorem seek_sound {α : Type} {done : Nat → Option α} {goal : α} {fuel : Nat}
    (h : seek p d base raw done fuel = some goal)
    (pos : b ∈ sites p.after d) (held : t ∈ p.tokens (token p.after b))
    (after : ∀ u, done u = some goal → Realizes p u (base :: zs) t word ms) :
    Realizes p raw (base :: zs) t word ms := by
  induction fuel generalizing raw with
  | zero =>
    contradiction
  | succ fuel ih =>
    rw [seek] at h
    split at h
    · cases Option.some.inj h
      exact after raw (by assumption)
    · obtain ⟨e, f, more⟩ := Option.bind_eq_some_iff.mp h
      have skip := List.find?_some f
      exact silent_sound (every_at skip pos held) rfl (ih more)

-- Both a single-token bypass and a complete inner reduction leave a
-- list append above the saved caller. Pop it only on the optimized side.
private theorem returned {start : Frame} {extra : Nat} {v : List Symbol} {path : List Site}
    {x y : List Nat}
    (finish : handoff p u (extra + 2) base d = true)
    (pos : b ∈ sites p.after u) (held : t ∈ p.tokens (token p.after b))
    (w : Related p word v) (h : Run p.after b (start.2 :: y) v path)
    (stack : (start.2 :: y).drop extra = d :: base :: zs)
    (cont : Resume p raw d (start.1 :: x) (base :: zs) (path.length + 1)) :
    Realizes p raw (start.1 :: x) t word (decisions p.after (b :: path)) := by
  have last : (u :: start.2 :: y).drop (extra + 2) = base :: zs := by
    rw [List.drop_succ_cons, ← List.drop_drop, stack]
    rfl
  obtain ⟨c, cs, rfl, pc, tc, run, eq⟩ := handoff_sound finish pos last h
  have follow : t ∈ p.tokens (token p.after c) := by
    rwa [tc]
  rw [eq]
  exact cont (by
      simp
      omega) pc follow w run

-- A folded append is the same operation inside and outside a rotated
-- item. Never let it consume the item boundary or the root frame.
theorem append_sound {root q : Frame} {g : Graph} {x y : List Nat} {k raw : Nat}
    (s : Frames g root x y q xs ys)
    (land : (q.2 :: ys).drop k = d :: zs)
    (bound : ∀ i < k, root ∈ layer g q i → y = [])
    (all : (layer g q k).all (appendOK p g root raw d k) = true)
    (pos : b ∈ sites p.after d) (held : t ∈ p.tokens (token p.after b))
    (cont : ∀ {r us}, r ∈ g.map Prod.fst → Frames g root x y r us zs → r.2 = d →
      (findSite p r.1 b t).isSome = true → Realizes p r.1 us t word ms) :
    Realizes p raw (q.1 :: xs) t word ms := by
  obtain ⟨r, us, mem, eq, drop, sub⟩ := cut s land bound
  have cond := List.all_eq_true.mp all r mem
  simp [appendOK, eq] at cond
  cases sub with
  | bottom =>
    simp at cond
  | @add r z as bs edge prior =>
    have after := cont (List.mem_map.mpr ⟨_, edge, rfl⟩) (.add edge prior)
      eq (every_at cond.1.2 pos held)
    have skip := cond.2 z.1 z.2 (parent edge)
    refine silent_sound (every_at skip pos held) ?_ after
    rw [List.drop_succ_cons, ← List.drop_drop, drop]
    rfl

private theorem within {root q : Frame} {g : Graph} {y : List Nat} {k : Nat}
    (ok : (List.range k).all (fun l => !(layer g q l).contains root) = true) :
    ∀ j < k, root ∈ layer g q j → y = [] := by
  intro j lt mem
  have bad := List.all_eq_true.mp ok j (List.mem_range.mpr lt)
  simp [mem] at bad

private theorem inside {i : Item} {first q : Frame} {g : Graph} {v : List Symbol}
    {path : List Site} {x y : List Nat}
    (sound : Enter.Sound p inner limit)
    (distinct : g.all (fun e => e.1 != i.start) = true)
    (ok : closed g (i.need p inner first g) = true)
    (top : q ∈ g.map Prod.fst) (s : Frames g i.start x y q xs ys)
    (active : (findSite p q.1 b t).isSome = true)
    (pos : b ∈ sites p.after q.2) (held : t ∈ p.tokens (token p.after b))
    (w : Related p word v) (h : Run p.after b ys v path)
    (stack : (i.start.2 :: y).drop i.extra = i.dst :: i.base :: zs)
    (cont : Resume p i.raw i.dst (i.start.1 :: x) (i.base :: zs) (path.length + 1))
    (cap : path.length ≤ limit) :
    Realizes p q.1 xs t word (decisions p.after (b :: path)) := by
  suffices ∀ n, path.length < n →
      Realizes p q.1 xs t word (decisions p.after (b :: path)) from
    this path.length.succ (Nat.lt_succ_self path.length)
  intro n
  induction n generalizing b q t xs ys word v path with
  | zero =>
    omega
  | succ n ih =>
    intro len
    have ob : closed g (i.steps p inner g q b t) = true := by
      refine List.all_eq_true.mpr fun o mem => List.all_eq_true.mp ok o ?_
      exact List.mem_cons_of_mem (some (first, i.start)) (List.mem_flatMap.mpr ⟨q, List.mem_eraseDups.mpr top,
        List.mem_flatMap.mpr ⟨b, pos, List.mem_flatMap.mpr ⟨t, held, by simpa only [active, ite_true] using mem⟩⟩⟩)
    unfold Item.steps at ob
    split at ob
    · rename_i dst sh
      have one := List.all_eq_true.mp ob _ List.mem_cons_self
      obtain ⟨e, eq, edge⟩ := (Option.any_eq_true ..).mp one
      obtain ⟨raw, found, more⟩ := Option.bind_eq_some_iff.mp eq
      obtain ⟨z, enter, last⟩ := Option.bind_eq_some_iff.mp more
      change some (z, q) = some e at last
      cases Option.some.inj last
      obtain ⟨c, us, t', os, vs, rest, rfl, mem, next, tail, success, land, back⟩ :=
        advance (hop_sound found) held w h
      rw [row_of pos] at land
      cases (List.cons.inj land).2
      have present := List.contains_iff_mem.mp edge
      apply back
      apply sound enter (by
          simp at cap
          omega) mem next tail success
      intro b' t'' us' vs' rest' le pos' held' active' w' h'
      exact ih (q := z) (List.mem_map.mpr ⟨_, present, rfl⟩)
        (.add present s) active' pos' held' w' h' (fun lt => cont (by
            simp
            omega))
        (by
            simp at cap
            omega) (by
            simp at len
            omega)
    · rename_i j red
      dsimp only at ob
      split at ob
      · rename_i limit
        cases h with
        | finish sh _ | shift sh =>
          simp [red] at sh
        | @pop _ _ l dst ys' c v rest opB step mem tok tail =>
          cases Op.reduce.inj (red.symm.trans opB)
          obtain ⟨base, more, drop, rfl, target⟩ := landing step
          rw [row_of pos] at drop
          obtain ⟨r, us, member, rfl, land, sub⟩ := cut s drop (within limit)
          have here : closed g (i.pop p inner q b t j r) = true := List.all_eq_true.mpr fun o m =>
            List.all_eq_true.mp ob o (List.mem_flatMap.mpr ⟨r, member, m⟩)
          simp only [Item.pop, target] at here
          have follow : t ∈ p.tokens (token p.after c) := by
            rwa [tok]
          rw [decide_cons]
          cases sub with
          | bottom =>
            simp only [beq_self_eq_true, ite_true] at here
            split at here
            · rename_i both
              obtain ⟨skip, finish⟩ := Bool.and_eq_true_iff.mp both
              exact pop_sound skip land
                (returned finish mem follow w tail stack (fun lt => cont (by
                    simp
                    omega)))
            · contradiction
          | @add r z as bs edge prior =>
            have different := List.all_eq_true.mp distinct (r, z) edge
            simp only [bne_iff_ne] at different
            simp only [beq_eq_false_iff_ne.mpr different, Bool.false_eq_true, ite_false] at here
            have one := List.all_eq_true.mp here _ List.mem_cons_self
            obtain ⟨e, eq, okEdge⟩ := (Option.any_eq_true ..).mp one
            obtain ⟨u, found, next⟩ := Option.bind_eq_some_iff.mp eq
            obtain ⟨f, link, last⟩ := Option.bind_eq_some_iff.mp next
            change some (f, r) = some e at last
            cases Option.some.inj last
            have present := List.contains_iff_mem.mp okEdge
            have skip := List.find?_some found
            apply pop_sound skip land
            apply sound link (by
                simp at cap
                omega) mem follow w tail
            intro b' t' us' vs' rest' le pos' held' active' w' h'
            exact ih (q := f) (List.mem_map.mpr ⟨_, present, rfl⟩)
              (.add present (.add edge prior)) active' pos' held' w' h'
              (fun lt => cont (by
                  simp
                  omega)) (by
                  simp at cap
                  omega) (by
                  simp at len
                  omega)
      · contradiction
    · rename_i dst k sh
      split at ob
      case isFalse =>
        contradiction
      rename_i guard
      obtain ⟨limit, hopOK⟩ := Bool.and_eq_true_iff.mp guard
      obtain ⟨raw, found, all⟩ := (Option.any_eq_true ..).mp hopOK
      obtain ⟨c, us, t', os, vs, rest, rfl, mem, next, tail, success, land, back⟩ :=
        advance (hop_sound found) held w h
      rw [row_of pos] at land
      apply back
      apply append_sound s land (within limit) all mem next
      intro r old present prior eq enabled
      exact ih present prior enabled (by rwa [eq]) next tail success
        (fun lt => cont (by
            simp
            omega)) (by
            simp at cap
            omega) (by
            simp at len
            omega)

private theorem item_sound {start : Frame} {extra : Nat} {v : List Symbol} {path : List Site}
    (sound : Enter.Sound p inner limit)
    (ok : item p inner base raw d extra start b t = true)
    (pos : b ∈ sites p.after start.2) (held : t ∈ p.tokens (token p.after b))
    (w : Related p word v) (h : Run p.after b ys v path)
    (stack : (start.2 :: ys).drop extra = d :: base :: zs)
    (cont : Resume p raw d (start.1 :: xs) (base :: zs) path.length)
    (cap : path.length ≤ limit) :
    Realizes p start.1 xs t word (decisions p.after (b :: path)) := by
  rcases Bool.or_eq_true_iff.mp ok with fold | scan
  · obtain ⟨c, us, t', os, vs, rest, rfl, mem, next, tail, success, land, back⟩ := advance fold held w h
    rw [row_of pos] at land
    cases stack.symm.trans land
    exact back xs (cont (by simp) mem next tail success)
  · split at scan
    · obtain ⟨u, found, ok⟩ := (Option.any_eq_true ..).mp scan
      obtain ⟨c, us, t', os, vs, rest, rfl, mem, next, tail, success, land, back⟩ :=
        advance (hop_sound found) held w h
      rw [row_of pos] at land
      cases (List.cons.inj land).2
      apply back
      rcases Bool.or_eq_true_iff.mp ok with single | graph
      · obtain ⟨finish, skip⟩ := Bool.and_eq_true_iff.mp single
        exact silent_sound (every_at skip mem next) rfl
          (returned finish mem next tail success stack cont)
      · obtain ⟨f, link, valid⟩ := (Option.any_eq_true ..).mp graph
        obtain ⟨distinct, all⟩ := Bool.and_eq_true_iff.mp valid
        have root := List.contains_iff_mem.mp (List.all_eq_true.mp all _ List.mem_cons_self)
        apply sound link (by
            simp at cap
            omega) mem next tail success
        intro b' t'' us' vs' rest' le pos' held' active' w' h'
        exact inside sound distinct all (List.mem_map.mpr ⟨_, root, rfl⟩)
          (.add root .bottom) active' pos' held' w' h' stack (fun lt => cont (by
              simp
              omega))
          (by
              simp at cap
              omega)
    · contradiction

/-- The induction hypothesis for the remainder of the parse only has to
    be invoked at an exit. There is no bound on the number of iterations. -/
theorem rotated {v : List Symbol} {path : List Site} (sound : Enter.Sound p inner limit)
    (ok : r.check p inner base raw d parent = true)
    (pos : b ∈ sites p.after d) (held : t ∈ p.tokens (token p.after b))
    (w : Related p word v) (h : Run p.after b (parent :: ys) v path)
    (cap : path.length ≤ limit)
    (exit : ∀ {c t' us vs rest}, rest.length ≤ path.length → c ∈ sites p.after d →
      t' ∈ p.tokens (token p.after c) → (findSite p r.exit c t').isSome = true →
      Related p us vs → Run p.after c (parent :: ys) vs rest →
      Realizes p r.exit (base :: xs) t' us (decisions p.after (c :: rest))) :
    Realizes p raw (base :: xs) t word (decisions p.after (b :: path)) := by
  suffices ∀ n, path.length < n → ∀ us, Returns p r base raw d xs us →
      Realizes p raw us t word (decisions p.after (b :: path)) from
    this path.length.succ (Nat.lt_succ_self path.length) (base :: xs) (initial ok)
  intro n
  induction n using Nat.strongRecOn generalizing b t word v path with
  | ind n ih =>
    intro len stack ret
    have actions := every_at (Bool.and_eq_true_iff.mp ok).2 pos held
    split at actions
    · rename_i done
      exact (ret pos held done (exit (Nat.le_refl path.length) pos held done w h)).1
    · have more : Returns p r base raw d xs (r.extra ++ raw :: stack) := by
        exact extend ok ret
      have cont : Resume p raw d (r.extra ++ raw :: stack) (parent :: ys) path.length := by
        intro c t' us vs rest lt pc tc inputs tail
        exact ih (rest.length + 1) (by omega) pc tc inputs tail (by omega)
          (fun le => exit (by omega)) (Nat.lt_succ_self rest.length) (r.extra ++ raw :: stack) more
      cases sep : r.separator with
      | none =>
        simp only [sep] at actions
        simp only [Loop.extra, sep] at cont
        exact item_sound sound actions pos held w h rfl cont cap
      | some z =>
        simp only [sep] at actions
        obtain ⟨y, zs, t', us, vs, rest, rfl, mem, next, tail, run, land, back⟩ := advance actions held w h
        have mid := (Bool.and_eq_true_iff.mp ok).1
        simp only [sep, Option.all_some] at mid
        have go := every_at mid mem next
        rw [row_of pos] at land
        cases (List.cons.inj land).2
        apply back
        simp only [Loop.extra, sep, Option.map_some, Option.toList_some,
          List.cons_append, List.nil_append] at cont
        exact item_sound sound go mem next tail run rfl (fun lt => cont (by
            simp
            omega))
          (by
              simp at cap
              omega)

private theorem enterWith_sound {n : Nat} (sound : Enter.Sound p inner n) :
    Enter.Sound p (enterWith p inner) n := by
  intro q z raw d link b t word v path xs ys len pos held w h exit
  apply seek_sound link pos held
  intro u done
  split at done
  · rename_i enabled
    cases Option.some.inj done
    exact exit (Nat.le_refl path.length) pos held (every_at enabled pos held) w h
  · exact sound done len pos held w h exit

-- The only recursive assumption is about shorter successful paths.
-- Each nested entry in an item follows a concrete shift or reduction.
private theorem rotation_sound {nested : Enter → Enter}
    (descend : ∀ {known n}, Enter.Sound p known n → Enter.Sound p (nested known) n)
    {known : Enter} {n : Nat} (saved : Enter.Sound p known n) :
    Enter.Sound p (rotation p nested known) n := by
  induction n with
  | zero =>
    intro _ _ _ _ _ _ _ _ _ _ _ _ len
    omega
  | succ n ih =>
    intro q z raw d link b t word v path xs ys len pos held w h exit
    have prior : Enter.Sound p known n := by
      exact saved.weaken (Nat.le_succ n)
    have assumed : Enter.Sound p (remember known q raw d z) n := by
      intro q' z' u e eq
      unfold remember at eq
      split at eq
      · rename_i same
        simp only [Bool.and_eq_true, beq_iff_eq] at same
        obtain ⟨⟨rfl, rfl⟩, rfl⟩ := same
        cases Option.some.inj eq
        exact ih prior link
      · exact prior eq
    have sound : Enter.Sound p (nested (remember known q raw d z)) n := by
      exact descend assumed
    unfold rotation at link
    split at link
    · rename_i result seen
      cases Option.some.inj link
      exact saved seen len pos held w h exit
    · obtain ⟨⟨dst, r⟩, found, rfl⟩ := Option.map_eq_some_iff.mp link
      have guard := List.find?_some found
      obtain ⟨start, loop⟩ := Bool.and_eq_true_iff.mp guard
      rcases Bool.or_eq_true_iff.mp start with eq | init
      · have same : dst = d := by
          exact beq_iff_eq.mp eq
        subst dst
        exact rotated sound loop pos held w h (by omega) exit
      · obtain ⟨c, cs, rfl, pc, tc, tail, marks⟩ := handoff_sound init pos rfl h
        have t' : t ∈ p.tokens (token p.after c) := by
          rwa [tc]
        rw [marks]
        exact rotated sound loop pc t' w tail (by
            simp at len
            omega)
          (fun le => exit (Nat.le_trans le (by simp)))

theorem enterAt_sound (p : Model) (depth : Nat) {known : Enter} {n : Nat}
    (ok : Enter.Sound p known n) :
    Enter.Sound p (enterAt p depth known) n := by
  induction depth generalizing known n with
  | zero =>
    exact enterWith_sound ok
  | succ depth ih =>
    exact enterWith_sound (rotation_sound ih ok)

end RustyLR.Suffix.Refinement
