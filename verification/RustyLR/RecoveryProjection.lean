import RustyLR.RecoveryFrontier

/-! An ordered presentation of the recovery frontier. Concatenation
    retains empty groups, identical routes and their original indices. -/
namespace RustyLR.RecoveryPaths
open Recovery

inductive Batch (f : α → List β → Prop) : List α → List β → Prop where
  | nil : Batch f [] []
  | cons {x : α} {xs : List α} {ys rest : List β} :
      f x ys → Batch f xs rest → Batch f (x :: xs) (ys ++ rest)

theorem Batch.member {f : α → List β → Prop} {xs : List α} {ys : List β} {y : β}
    (h : Batch f xs ys) (mem : y ∈ ys) : ∃ x ∈ xs, ∃ group, f x group ∧ y ∈ group := by
  induction h with
  | nil =>
    contradiction
  | cons a _ ih =>
    rcases List.mem_append.mp mem with left | right
    · exact ⟨_, .head _, _, a, left⟩
    · obtain ⟨u, hu, rest⟩ := ih right
      exact ⟨u, .tail _ hu, rest⟩

private theorem batch {α β : Type} {p : α → List β → Prop}
    {f : α → Option (List β)} {xs : List α} {groups : List (List β)}
    (ok : xs.mapM f = some groups)
    (each : ∀ x ys, f x = some ys → p x ys) : Batch p xs groups.flatten := by
  induction xs generalizing groups with
  | nil =>
    cases ok
    exact .nil
  | cons x xs ih =>
    rw [List.mapM_cons] at ok
    simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at ok
    obtain ⟨ys, first, rest, more, rfl⟩ := ok
    exact .cons (each x ys first) (ih more)

inductive Shifts (e : Env) (t : Token) (x : Branch) (spans : List Extent)
    (m : Move) (fixup : Option Repair) : Nat → List Route → List Branch → Prop where
  | nil {j : Nat} : Shifts e t x spans m fixup j [] []
  | cons {j : Nat} {r : Route} {rs : List Route} {after : Stack} {places : List Extent}
      {ys : List Branch} :
      push e t.sym t.extent r spans = some (after, places) →
      Shifts e t x spans m fixup (j + 1) rs ys →
      Shifts e t x spans m fixup j (r :: rs)
        (⟨after, places, ⟨fixup, some j, r.1⟩ :: x.history, m⟩ :: ys)

theorem shifts_sound {e : Env} {t : Token} {x : Branch} {spans : List Extent} {m : Move}
    {fixup : Option Repair} {rs : List Route} {ys : List Branch}
    (ok : shifts e t x spans m fixup rs = some ys) : Shifts e t x spans m fixup 0 rs ys := by
  unfold shifts at ok
  generalize (0 : Nat) = j at ok ⊢
  induction rs generalizing ys j with
  | nil =>
    cases ok
    exact .nil
  | cons r rs ih =>
    rw [List.zipIdx_cons, List.mapM_cons] at ok
    simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at ok
    obtain ⟨_, ⟨⟨after, places⟩, hit, rfl⟩, tail, more, rfl⟩ := ok
    exact .cons hit (ih (j + 1) more)

theorem Shifts.project {e : Env} {t : Token} {x : Branch} {spans : List Extent} {m : Move}
    {fixup : Option Repair} {j : Nat} {rs : List Route} {ys : List Branch}
    (h : Shifts e t x spans m fixup j rs ys) :
    ys.map Branch.outcome = (rs.filterMap (e.execute t.sym)).map (m, ·) ∧
    ys.length = rs.length := by
  induction h with
  | nil =>
    exact ⟨rfl, rfl⟩
  | cons p _ ih =>
    simp [push_execute p, ih.1, ih.2, Branch.outcome]

def Ordinary (e : Env) (t : Token) (x : Branch) (ys : List Branch) : Prop :=
  ∃ rs, e.probe t.sym x.stack = some rs ∧ Shifts e t x x.spans .normal none 0 rs ys

theorem normal_sound {e : Env} {t : Token} {x : Branch} {ys : List Branch}
    (ok : normal e t x = some ys) : Ordinary e t x ys := by
  simp only [normal, bind, Option.bind_eq_some_iff] at ok
  obtain ⟨rs, p, all⟩ := ok
  exact ⟨rs, p, shifts_sound all⟩

theorem ordinary_projection {e : Env} {t : Token} {xs ys : List Branch}
    (h : Batch (Ordinary e t) xs ys) :
    ∃ rs, collect (e.probe t.sym) (xs.map Branch.stack) = some rs ∧
      ys.map Branch.outcome = (rs.filterMap (e.execute t.sym)).map (Move.normal, ·) ∧
      ys.length = rs.length := by
  induction h with
  | nil =>
    exact ⟨[], rfl, rfl, rfl⟩
  | cons head _ ih =>
    obtain ⟨first, hf, sh⟩ := head
    obtain ⟨rest, hr, eq, len⟩ := ih
    exact ⟨first ++ rest, by simp [collect, hf, hr],
      by simp [sh.project.1, eq], by simp [sh.project.2, len]⟩

inductive Restart (e : Env) (t : Token) (x : Branch) (n k : Nat) (r : Route)
    (loc : Extent) (stack : Stack) : List Extent → List Branch → Prop where
  | discard {first : Extent} {rest : List Extent} : e.probe t.sym stack = some [] →
      Restart e t x n k r loc stack (first :: rest)
        [⟨stack, join first t.extent :: rest,
          ⟨some ⟨n, k, r.1, join loc t.extent⟩, none, []⟩ :: x.history, .discard n⟩]
  | retry {places : List Extent} {u : Route} {us : List Route} {ys : List Branch} :
      e.probe t.sym stack = some (u :: us) →
      Shifts e t x places (.retry n) (some ⟨n, k, r.1, loc⟩) 0 (u :: us) ys →
      Restart e t x n k r loc stack places ys

def Resumed (e : Env) (t : Token) (x : Branch) (cut : (Nat × Route) × Nat)
    (ys : List Branch) : Prop :=
  let ((n, r), k) := cut
  ∃ prev stack places, (x.spans.drop n).head? = some prev ∧
    let loc := cover (x.spans.take n) prev.span.stop
    push e errorToken loc r (x.spans.drop n) = some (stack, places) ∧
      Restart e t x n k r loc stack places ys

def Repaired (e : Env) (t : Token) (x : Branch) (ys : List Branch) : Prop :=
  ∃ cuts, unwind e.probe x.stack = some cuts ∧ Batch (Resumed e t x) cuts.zipIdx ys

theorem resume_sound {e : Env} {t : Token} {x : Branch} {n : Nat} {r : Route} {k : Nat}
    {ys : List Branch} (ok : resume e t x n r k = some ys) :
    Resumed e t x ((n, r), k) ys := by
  simp only [resume, List.splitAt_eq, bind, Option.bind_eq_some_iff] at ok
  obtain ⟨prev, top, ⟨stack, places⟩, p, rs, probe, decision⟩ := ok
  refine ⟨prev, stack, places, top, p, ?_⟩
  cases rs with
  | nil =>
    cases places with
    | nil =>
      contradiction
    | cons first rest =>
      cases decision
      exact .discard probe
  | cons a as =>
    exact .retry probe (shifts_sound decision)

theorem repair_sound {e : Env} {t : Token} {x : Branch} {ys : List Branch}
    (ok : repair e t x = some ys) : Repaired e t x ys := by
  simp only [repair, bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at ok
  obtain ⟨cuts, scan, groups, mapped, rfl⟩ := ok
  exact ⟨cuts, scan, batch mapped fun _ _ hit => resume_sound hit⟩

private theorem Batch.project {α β γ : Type} {p : α → List Branch → Prop}
    {xs : List α} {ys : List Branch} (h : Batch p xs ys) (src : α → β)
    (f : β → Option (List γ)) (view : Branch → γ)
    (each : ∀ x group, p x group → f (src x) = some (group.map view)) :
    collect f (xs.map src) = some (ys.map view) := by
  induction h with
  | nil =>
    rfl
  | @cons x xs group rest head _ ih =>
    simp [collect, each x group head, ih]

theorem Restart.project {e : Env} {t : Token} {x : Branch} {n k : Nat} {r : Route}
    {loc : Extent} {stack : Stack} {places : List Extent} {ys : List Branch}
    (h : Restart e t x n k r loc stack places ys) :
    Recovery.retry e.probe e.execute t.sym n stack = some (ys.map Branch.outcome) := by
  cases h with
  | discard p =>
    simp [Recovery.retry, p, Branch.outcome]
  | retry p shifts =>
    simp [Recovery.retry, p, shifts.project.1]

private theorem strip (xs : List α) (j : Nat) : (xs.zipIdx j).map Prod.fst = xs := by
  induction xs generalizing j with
  | nil =>
    rfl
  | cons x xs ih =>
    simp [ih]

theorem repair_projection {e : Env} {t : Token} {x : Branch} {ys : List Branch}
    (h : Repaired e t x ys) :
    recover e.probe e.execute t.sym x.stack = some (ys.map Branch.outcome) := by
  obtain ⟨cuts, scan, groups⟩ := h
  simp only [recover, scan, bind, Option.bind_some]
  have projected := groups.project Prod.fst (fun (n, r) =>
    match e.execute errorToken r with
    | none => some []
    | some after => Recovery.retry e.probe e.execute t.sym n after) Branch.outcome
  rw [strip] at projected
  apply projected
  rintro ⟨⟨n, r⟩, k⟩ group ⟨_, _, _, _, p, did⟩
  simp only [push_execute p]
  exact did.project


/-- One group per parent, one group per error route within it, and one
    child per retry, in order. No success is inferred from a timeout. -/
inductive Frontier (e : Env) (t : Token) (xs : List Branch) : List Branch → Prop where
  | ordinary {rs : List Route} {ys : List Branch} :
      choose e.probe true t.sym (xs.map Branch.stack) = some (.ordinary rs) →
      Batch (Ordinary e t) xs ys → Frontier e t xs ys
  | panic {ys : List Branch} :
      choose e.probe true t.sym (xs.map Branch.stack) = some (.panic (xs.map Branch.stack)) →
      Batch (Repaired e t) xs ys → Frontier e t xs ys

private theorem empties {xs : List α} {ys : List β} (eq : xs.length = ys.length) :
    xs.isEmpty = ys.isEmpty := by
  cases xs
  all_goals cases ys
  all_goals simp_all

theorem frontier_sound {e : Env} {t : Token} {xs ys : List Branch}
    (ok : frontier e t xs = some ys) : Frontier e t xs ys := by
  simp only [frontier, bind, Option.bind_eq_some_iff, pure] at ok
  obtain ⟨groups, h, test⟩ := ok
  have ordinary := batch (p := Ordinary e t) h fun _ _ hit => normal_sound hit
  obtain ⟨rs, all, _, len⟩ := ordinary_projection ordinary
  have mappedEmpty : (xs.map Branch.stack).isEmpty = xs.isEmpty := by
    cases xs
    all_goals rfl
  split at test
  · rename_i dead
    simp only [Option.bind_eq_some_iff, Option.some.injEq] at test
    obtain ⟨fixed, mapped, rfl⟩ := test
    refine .panic ?_ (batch mapped fun _ _ hit => repair_sound hit)
    simp only [choose, all, bind, Option.bind_some, pure, Bool.true_and,
      mappedEmpty, ← empties len, ite_eq_left dead]
  · rename_i live
    cases test
    refine .ordinary (rs := rs) ?_ ordinary
    simp only [choose, all, bind, Option.bind_some, pure, Bool.true_and,
      mappedEmpty, ← empties len, ite_eq_right live]

theorem Frontier.project {e : Env} {t : Token} {xs ys : List Branch} (h : Frontier e t xs ys) :
    advance e.probe e.execute true t.sym (xs.map Branch.stack) =
      some (ys.map Branch.outcome) := by
  cases h with
  | ordinary gate groups =>
    obtain ⟨rs, probes, actual, _⟩ := ordinary_projection groups
    simp only [advance, gate, bind, Option.bind_some, pure]
    simp only [choose, probes, bind, Option.bind_some, pure, Option.some.injEq] at gate
    split at gate
    · contradiction
    cases gate
    rw [actual]
  | panic gate groups =>
    simp only [advance, gate, bind, Option.bind_some]
    exact groups.project Branch.stack _ Branch.outcome fun _ _ done => repair_projection done

end RustyLR.RecoveryPaths
