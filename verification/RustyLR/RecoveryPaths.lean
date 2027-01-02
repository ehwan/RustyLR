import RustyLR.RecoveryProjection

/-! Syntax recovery on the complete frontier. Projection to lazy replay
    follows by proof, so the verifier probes each parent only once. -/
namespace RustyLR.RecoveryPaths
open Lean Recovery

def next (e : Env) (token : Token) (xs : List Branch) : Except String (List Branch) :=
  match frontier e token xs with
  | none => .error "recovery probe limit or invalid transition"
  | some ys => .ok ys

def run (e : Env) : List Token → List Branch → Except String (List Branch)
  | [], xs => .ok xs
  | t :: ts, xs => match next e t xs with
    | .error why => .error why
    | .ok ys => run e ts ys

theorem next_sound {e : Env} {t : Token} {xs ys : List Branch} (ok : next e t xs = .ok ys) :
    frontier e t xs = some ys ∧
    advance e.probe e.execute true t.sym (xs.map Branch.stack) = some (ys.map Branch.outcome) := by
  unfold next at ok
  split at ok
  · contradiction
  rename_i built
  cases ok
  exact ⟨built, (frontier_sound built).project⟩

theorem run_sound {e : Env} {ts : List Token} {xs ys : List Branch} (ok : run e ts xs = .ok ys) :
    eager e.probe e.execute true (ts.map Token.sym) (xs.map Branch.outcome) =
      some (ys.map Branch.outcome) := by
  induction ts generalizing xs with
  | nil =>
    cases ok
    rfl
  | cons t ts ih =>
    rw [run] at ok
    split at ok
    · contradiction
    rename_i mid first
    have step := (next_sound first).2
    simp only [List.map_cons, eager, List.map_map]
    change advance e.probe e.execute true t.sym (xs.map Branch.stack) >>= _ = _
    rw [step]
    exact ih ok

structure Report where
  version : Nat
  start : Nat
  paths : List (List Event)
  deriving FromJson, ToJson, DecidableEq

def report (i : Path.Input) (xs : List Branch) : Report :=
  ⟨1, i.start, xs.map fun x => x.history.reverse⟩

def env (s : Path.Session) (depth : Nat) : Env :=
  ⟨s.table.machine, s.emission.payload.source.terminals, depth⟩

def output (s : Path.Session) (i : Path.Input) (loc : Locations) (depth : Nat) :
    Except String Report := do
  let _ ← Table.load s.emission.payload
  let ts ← tokens s i loc
  let e := env s depth
  if ts.map (fun t => Table.terminal e.count t.sym) = (i.root s.emission).input then
    return report i (← run e ts [initial])
  throw "wrong recovery input framing"

structure Certified (s : Path.Session) (i : Path.Input) (loc : Locations)
    (depth : Nat) (v : Report) : Prop where
  physical : ∃ r, Table.load s.emission.payload = .ok (s.table, r)
  paths : ∃ ts xs, tokens s i loc = .ok ts ∧
    ts.map (fun t => Table.terminal (env s depth).count t.sym) = (i.root s.emission).input ∧
    run (env s depth) ts [initial] = .ok xs ∧ v = report i xs ∧
    (replay (env s depth).probe (env s depth).execute true (ts.map Token.sym)
      (Pending.one initial.outcome)).drain = some (xs.map Branch.outcome)

theorem output_sound {records : Generator.Records} {i : Path.Input} {s : Path.Session}
    {loc : Locations} {depth : Nat} {v : Report} (loaded : Path.load records i = .ok s)
    (ok : output s i loc depth = .ok v) : Certified s i loc depth v := by
  unfold output at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i table checked
  obtain ⟨t, r⟩ := table
  obtain ⟨_, ⟨m, a, b, eq⟩, _⟩ := Table.load_sound checked
  obtain ⟨_, _, a', b', eq'⟩ := (Path.load_sound loaded).decoded
  rw [a] at a'
  cases a'
  rw [b] at b'
  cases b'
  have same : t = s.table := by
    exact eq.trans eq'.symm
  rw [same] at checked
  split at ok
  · contradiction
  rename_i ts request
  split at ok
  case isFalse =>
    contradiction
  rename_i framing
  split at ok
  · contradiction
  rename_i xs executed
  cases ok
  refine ⟨⟨r, checked⟩, ts, xs, request, framing, executed, rfl, ?_⟩
  rw [replay_eq]
  exact run_sound executed

def check (s : Path.Session) (i : Path.Input) (loc : Locations) (depth : Nat) (expected : Report) :
    Except String Unit :=
  match output s i loc depth with
  | .error e => .error e
  | .ok got => if got = expected then .ok () else .error "different recovery events, order or spans"

theorem check_sound {s : Path.Session} {i : Path.Input} {loc : Locations} {depth : Nat}
    {v : Report} (ok : check s i loc depth v = .ok ()) :
    output s i loc depth = .ok v := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  subst v
  assumption

end RustyLR.RecoveryPaths
