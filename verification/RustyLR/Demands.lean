import RustyLR.Completeness

/-! Synthesize a finite set of caller/lookahead demands. Its fixed point
    algorithm does not form part of the proof of chart completeness. -/
namespace RustyLR.Completeness
open DFS Language Handles

def column (g : Values.Snapshot) (s : Encoding.Source) (x : Nat) : Nat :=
  if x % 4 == 1 then classify g (x/4)
  else if x == 2 then s.terminals
  else if x == 3 then s.terminals + 1
  else s.terminals + 2 + (x - 6)/4

theorem column_spelled (g : Values.Snapshot) (s : Encoding.Source) (xs : List Nat) :
    (spelled xs).map (column g s) = ordinary g xs := by
  unfold spelled ordinary
  rw [List.map_map]
  apply List.map_congr_left
  intro x _
  simp [column, show (4 * x + 1)%4 = 1 by omega, show (4 * x + 1)/4 = x by omega]

private def firsts (code : Nat → Nat) (g : Grammar) : Chart := Id.run do
  let mut c : Chart := {code, first := Array.replicate g.size {}, callers := #[]}
  -- At height n a FIRST token has a simple path through at most n
  -- variables, once the nullable prefixes are known.
  for _ in [:2 * g.size + 1] do
    let next := g.map fun ps =>
      let fs := ps.map c.suffix
      First.mk ((fs.flatMap (·.terms)).eraseDups.mergeSort) (fs.any (·.empty))
    if next == c.first then break
    c := {c with first := next}
  return c

private structure Queue where
  known : Std.HashMap (Nat × Nat) (List Nat) := {}
  pending : List (Nat × Nat × List Nat) := []

private def Queue.add (p : Queue) (q i : Nat) (us : List Nat) : Queue :=
  let old := p.known.getD (q, i) []
  let new := us.eraseDups.filter (!old.contains ·)
  if new.isEmpty then p
  else ⟨p.known.insert (q, i) (new ++ old), (q, i, new) :: p.pending⟩

private def introduce (t : Machine) (c : Chart) (us : List Nat) (p : Queue)
    (fromRow : Nat) (rhs : Rhs) : Queue := Id.run do
  let mut q := fromRow
  let mut queue := p
  for x in rhs, idx in [:rhs.length] do
    match x with
    | .tokens (id :: _) =>
      let some d := shift t q (c.code id) | break
      q := d
    | .nt j =>
      let look := (c.suffix (rhs.drop (idx + 1))).extend us
      queue := queue.add q j look
      let some d := t.goto q j | break
      q := d
    | _ => break
  return queue

private def proposed (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) :
    Chart := Id.run do
  let t := control s raw.states
  let body := grammar g.ir
  let c := firsts (column g s) body
  let mut queue : Queue := {}
  for i in g.starts, j in [:g.starts.size] do
    if let some q := shift t 0 (s.terminals + 2 + j) then
      queue := queue.add q i [s.terminals + 1]
  let count := raw.states.foldl (fun n row => n + row.gotos.size) g.starts.size
  for _ in [:count * letters s] do
    let (q, i, us) :: rest := queue.pending | break
    queue := {queue with pending := rest}
    for p in rules body i do queue := introduce t c us queue q p
  let mut callers := Array.replicate body.size []
  for ((q, i), us) in queue.known do
    callers := callers.modify i ((q, us) :: ·)
  return {c with callers}

def synthesize (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw)
    (vs : List LR.Veto := []) : Chart :=
  {proposed g s raw with
    code := column g s
    vetoes := .ofList vs}

def check (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) (c : Chart) : Bool :=
  let t := control s raw.states
  complete t c (grammar g.ir) &&
    (List.range g.starts.size).all fun i =>
      match g.starts[i]? with
      | none => false
      | some start => entry t c (s.terminals + 1) (s.terminals + 2 + i) start

def Full (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) : Prop :=
  ∀ i start xs, g.starts[i]? = some start →
    Derives (grammar g.ir) start (spelled xs) →
    Succeeds (control s raw.states) (Handles.framed g s i xs)

def Covered (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) (vs : List LR.Veto) :
    Prop :=
  Plain (grammar g.ir) ∧
  ∀ i start xs tr, g.starts[i]? = some start →
    Postorder (grammar g.ir) [.nt start] (spelled xs) tr →
    Explained (control s raw.states) (.ofList vs) (Handles.framed g s i xs)
      (.shift :: (tr ++ [.shift]))

theorem Covered.full {g : Values.Snapshot} {s : Encoding.Source} {raw : Early.Raw}
    (h : Covered g s raw []) : Full g s raw := by
  intro i start xs slot deriv
  obtain ⟨tr, tree⟩ := (postorder_iff h.1 start (spelled xs)).mp deriv
  have exec := (h.2 i start xs tr slot tree).resolve_right (fun bad => bad.nonempty rfl)
  exact exec.succeeds

theorem check_sound {g : Values.Snapshot} {s : Encoding.Source} {raw : Early.Raw}
    {vs : List LR.Veto}
    (ok : check g s raw (synthesize g s raw vs) = true) : Covered g s raw vs := by
  obtain ⟨all, roots⟩ := Bool.and_eq_true_iff.mp ok
  refine ⟨plain all, ?_⟩
  intro i start xs tr slot deriv
  have root := List.all_eq_true.mp roots i (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp slot).choose)
  simp only [slot] at root
  have live := entry_sound all root deriv
  have code : (synthesize g s raw vs).code = column g s := by
    rfl
  rw [code, column_spelled] at live
  exact live

/-- The choice of LR policy and the chart share one reconstruction.
    Every veto used to close a demand belongs to that reconstruction. -/
def verify (g : Values.Snapshot) (s : Encoding.Source) (b : LR.Builder) :
    Except String (List LR.Veto) :=
  match LR.assess b with
  | .error err => .error err
  | .ok vs =>
    if check g s b.raw (synthesize g s b.raw vs) then .ok vs
    else .error "unexplained missing LR action"

def Valid (g : Values.Snapshot) (s : Encoding.Source) (b : LR.Builder) : Prop :=
  b.Valid ∧ (∃ vs, b.Sites vs ∧ Covered g s b.raw vs) ∧
    (b.raw.resolved.isEmpty = true → Full g s b.raw)

theorem verify_sound {g : Values.Snapshot} {s : Encoding.Source} {b : LR.Builder}
    {vs : List LR.Veto} (ok : verify g s b = .ok vs) :
    Valid g s b ∧ b.Sites vs ∧ Covered g s b.raw vs := by
  unfold verify at ok
  split at ok
  · contradiction
  rename_i cuts built
  split at ok
  case isFalse =>
    contradiction
  rename_i good
  obtain ⟨valid, sites⟩ := LR.assess_sound built
  cases ok
  have cover := check_sound good
  refine ⟨⟨valid, ⟨vs, sites, cover⟩, fun no => ?_⟩, sites, cover⟩
  rw [sites.2 no] at cover
  exact cover.full

end RustyLR.Completeness
