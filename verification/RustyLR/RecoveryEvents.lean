import RustyLR.RecoveryPaths

/-! Interpret the public recovery events in terms of the selected
    routes and moves. All proofs here are erased. The verifier needs no
    second run of a successful path to validate its metadata. -/
namespace RustyLR.RecoveryPaths
open Recovery

/-- The selected cut is the nearest viable prefix. Its ordinal is in
    the actual list for this branch. All original branches were blocked. -/
structure Inserted (e : Env) (t : Token) (xs : List Branch) (x : Branch)
    (n k : Nat) (r : Route) (loc : Extent) (stack : Stack) (places : List Extent) : Prop where
  ordinary : t.sym.1 = 0
  blocked : ∀ b ∈ xs, let c := Table.request (Table.terminal e.count t.sym) b.stack
    DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms
  selected : ∃ rs, e.probe errorToken (x.stack.drop n) = some rs ∧ rs[k]? = some r
  nearest : ∀ j < n, let c := Table.request e.count (x.stack.drop j)
    DFS.covered e.t e.depth c = true ∧ ¬ ∃ ms, DFS.Exec e.t c ms
  shift : ∃ lost kept prev, x.spans.splitAt n = (lost, kept) ∧ kept.head? = some prev ∧
    loc = cover lost prev.span.stop ∧ push e errorToken loc r kept = some (stack, places)

/-- Relate the serialized record to the shift that actually took place.
    Neither the pop count nor the reduction list is read from the record
    to decide which route to run. -/
inductive Step (e : Env) (t : Token) (xs : List Branch) (x : Branch) :
    Event → Branch → Prop where
  | normal {all rs : List Route} {j : Nat} {r : Route} {after : Stack} {places : List Extent} :
      choose e.probe true t.sym (xs.map Branch.stack) = some (.ordinary all) →
      e.probe t.sym x.stack = some rs → rs[j]? = some r →
      push e t.sym t.extent r x.spans = some (after, places) →
      Step e t xs x ⟨none, some j, r.1⟩
        ⟨after, places, ⟨none, some j, r.1⟩ :: x.history, .normal⟩
  | retry {n k : Nat} {r : Route} {loc : Extent} {stack : Stack} {places : List Extent}
      {rs : List Route} {j : Nat} {u : Route} {after : Stack} {spans : List Extent} :
      Inserted e t xs x n k r loc stack places →
      e.probe t.sym stack = some rs → rs[j]? = some u →
      push e t.sym t.extent u places = some (after, spans) →
      Step e t xs x ⟨some ⟨n, k, r.1, loc⟩, some j, u.1⟩
        ⟨after, spans, ⟨some ⟨n, k, r.1, loc⟩, some j, u.1⟩ :: x.history, .retry n⟩
  | discard {n k : Nat} {r : Route} {loc : Extent} {stack : Stack} {first : Extent}
      {rest : List Extent} :
      Inserted e t xs x n k r loc stack (first :: rest) →
      e.probe t.sym stack = some [] →
      Step e t xs x ⟨some ⟨n, k, r.1, join loc t.extent⟩, none, []⟩
        ⟨stack, join first t.extent :: rest,
          ⟨some ⟨n, k, r.1, join loc t.extent⟩, none, []⟩ :: x.history, .discard n⟩

theorem Step.history {e : Env} {t : Token} {xs : List Branch} {x : Branch} {ev : Event}
    {y : Branch} (h : Step e t xs x ev y) :
    y.history = ev :: x.history := by
  cases h
  all_goals rfl

private theorem Shifts.member {e : Env} {t : Token} {x : Branch} {spans : List Extent}
    {m : Move} {fixup : Option Repair} {i : Nat} {rs : List Route} {ys : List Branch}
    {y : Branch}
    (h : Shifts e t x spans m fixup i rs ys) (mem : y ∈ ys) :
    ∃ r j after places, (r, j) ∈ rs.zipIdx i ∧
      push e t.sym t.extent r spans = some (after, places) ∧
      y = ⟨after, places, ⟨fixup, some j, r.1⟩ :: x.history, m⟩ := by
  induction h with
  | nil =>
    contradiction
  | cons p _ ih =>
    rw [List.zipIdx_cons]
    rcases List.mem_cons.mp mem with rfl | tail
    · exact ⟨_, _, _, _, .head _, p, rfl⟩
    · obtain ⟨r, j, u, v, slot, more⟩ := ih tail
      exact ⟨r, j, u, v, .tail _ slot, more⟩

theorem next_event {e : Env} {t : Token} {xs ys : List Branch} {y : Branch}
    (ok : next e t xs = .ok ys) (mem : y ∈ ys) :
    ∃ x ∈ xs, ∃ ev, Step e t xs x ev y := by
  cases frontier_sound (next_sound ok).1 with
  | ordinary all groups =>
    obtain ⟨x, hx, _, ⟨rs, probe, did⟩, member⟩ := groups.member mem
    obtain ⟨r, j, _, _, atJ, p, rfl⟩ := did.member member
    exact ⟨x, hx, _, .normal all probe (List.mem_zipIdx_iff_getElem?.mp atJ) p⟩
  | panic reason groups =>
    obtain ⟨x, hx, _, ⟨cuts, scan, group⟩, member⟩ := groups.member mem
    obtain ⟨⟨⟨n, r⟩, k⟩, atK, _, ⟨prev, stack, places, top, p, did⟩, hit⟩ := group.member member
    have cut : cuts[k]? = some (n, r) := by
      exact List.mem_zipIdx_iff_getElem?.mp atK
    have inserted : Inserted e t xs x n k r (cover (x.spans.take n) prev.span.stop)
        stack places := by
      obtain ⟨real, _, _, blocked⟩ := gate reason
      have near := closest scan (List.mem_of_getElem? cut)
      exact ⟨real, fun b hb => blocked b.stack (List.mem_map_of_mem hb), cut_index scan cut,
        near.1, (List.take n x.spans), (List.drop n x.spans), prev, List.splitAt_eq, top, rfl, p⟩
    cases did with
    | discard none =>
      obtain rfl := List.mem_singleton.mp hit
      exact ⟨x, hx, _, .discard inserted none⟩
    | retry probe children =>
      obtain ⟨_, _, _, _, atJ, after, rfl⟩ := children.member hit
      exact ⟨x, hx, _, .retry inserted probe (List.mem_zipIdx_iff_getElem?.mp atJ) after⟩

/-- Each step describes the entire ordered output including parents
    that produced no children. In particular it also applies when every
    branch dies before the end of the input. -/
inductive OrderedRun (e : Env) : List Token → List Branch → List Branch → Prop where
  | nil {xs : List Branch} : OrderedRun e [] xs xs
  | cons {xs ys zs : List Branch} {t : Token} {ts : List Token} :
      Frontier e t xs ys → OrderedRun e ts ys zs → OrderedRun e (t :: ts) xs zs

theorem run_ordered {e : Env} {ts : List Token} {xs ys : List Branch}
    (ok : run e ts xs = .ok ys) : OrderedRun e ts xs ys := by
  induction ts generalizing xs with
  | nil =>
    cases ok
    exact .nil
  | cons t ts ih =>
    rw [run] at ok
    split at ok
    · contradiction
    rename_i first
    exact .cons (frontier_sound (next_sound first).1) (ih ok)

theorem Certified.ordered {s : Path.Session} {i : Path.Input} {loc : Locations} {depth : Nat}
    {v : Report} (proof : Certified s i loc depth v) :
    ∃ ts xs, tokens s i loc = .ok ts ∧ OrderedRun (env s depth) ts [initial] xs ∧
      v.paths = xs.map (fun x => x.history.reverse) := by
  obtain ⟨ts, xs, init, _, ran, rfl, _⟩ := proof.paths
  exact ⟨ts, xs, init, run_ordered ran, rfl⟩

/-- At each position retain the actual frontier, not just the surviving
    path. A competing branch can prevent insertion everywhere. -/
inductive Travel (e : Env) : List Token → List Branch → Branch → List Event → Branch → Prop where
  | done {xs : List Branch} {x : Branch} : x ∈ xs → Travel e [] xs x [] x
  | consume {xs ys : List Branch} {x y z : Branch} {t : Token} {ts : List Token} {ev : Event}
      {events : List Event} :
      x ∈ xs → next e t xs = .ok ys → Step e t xs x ev y →
      Travel e ts ys y events z → Travel e (t :: ts) xs x (ev :: events) z

theorem Travel.length {e : Env} {ts : List Token} {xs : List Branch} {x : Branch}
    {log : List Event} {z : Branch} (p : Travel e ts xs x log z) :
    log.length = ts.length := by
  induction p with
  | done =>
    rfl
  | consume _ _ _ _ ih =>
    simp [ih]

theorem run_events {e : Env} {ts : List Token} {xs ys : List Branch} {z : Branch}
    (ok : run e ts xs = .ok ys) (mem : z ∈ ys) :
    ∃ x ∈ xs, ∃ events, z.history.reverse = x.history.reverse ++ events ∧
      Travel e ts xs x events z := by
  induction ts generalizing xs with
  | nil =>
    cases ok
    exact ⟨z, mem, [], by simp, .done mem⟩
  | cons t ts ih =>
    rw [run] at ok
    split at ok
    · contradiction
    rename_i mid first
    obtain ⟨y, hy, events, hist, path⟩ := ih ok
    obtain ⟨x, hx, ev, step⟩ := next_event first hy
    exact ⟨x, hx, ev :: events, by simp [hist, step.history], .consume hx first step path⟩

/-- Every serialized list covers all positions including start and EOF.
    Each event selects a concrete indexed transition on a surviving branch. -/
theorem Certified.events {s : Path.Session} {i : Path.Input} {loc : Locations} {depth : Nat}
    {v : Report} (proof : Certified s i loc depth v) :
    v.version = 1 ∧ v.start = i.start ∧
    ∃ ts xs, tokens s i loc = .ok ts ∧ run (env s depth) ts [initial] = .ok xs ∧
      ∀ log ∈ v.paths, log.length = ts.length ∧
        ∃ z ∈ xs, Travel (env s depth) ts [initial] initial log z := by
  obtain ⟨ts, xs, init, _, ran, rfl, _⟩ := proof.paths
  refine ⟨rfl, rfl, ts, xs, init, ran, ?_⟩
  intro log mem
  obtain ⟨z, hz, rfl⟩ := List.mem_map.mp mem
  obtain ⟨x, hx, events, hist, path⟩ := run_events ran hz
  obtain rfl := List.mem_singleton.mp hx
  change z.history.reverse = events at hist
  rw [hist]
  exact ⟨path.length, z, hz, path⟩

end RustyLR.RecoveryPaths
