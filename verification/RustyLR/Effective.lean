import RustyLR.Unpaint

/-! Syntax recognition including declared conflict policy. Two automata
    can have unrelated states, rules, terminal classes and stack shapes.
    Compare their marked languages, then interpret the same tests on both
    sides at the original token identities. -/
namespace RustyLR.Marked
open Language DFS Completeness Handles

def Member (g : View) (i : Nat) (w : Word) : Prop :=
  ∃ L, (languages g)[i]? = some L ∧ ∃ u, L u ∧ erase u = w ∧ allows u [3]

namespace Model

variable {m : Model} {g : Grammar}

def start (m : Model) (first : Nat) (w : Word) : Config :=
  ⟨[(0, 0)], first :: ((w ++ [3]).map m.code), []⟩

theorem sound (ok : m.Valid g) {first i q d : Nat} {w : Word} {tr : Trace}
    (size : i < m.body.size) (row : q < m.rows)
    (beginStep : shift m.t 0 first = some q) (edge : m.t.goto q i = some d)
    (tree : Postorder m.body [.nt i] w tr)
    (exec : Exec m.t (m.start first w) (.shift :: (tr ++ [.shift]))) :
    ∃ u, Derives g (m.name q i) u ∧ erase u = w ∧ allows u [3] := by
  cases exec with
  | step _ next =>
    simp only [start, (shift_move beginStep).2] at next
    have domain : [Atom.nt i].all m.symbol = true := by
      simp [symbol, size]
    obtain ⟨k, p, u, _, _, path, seq, word, test, _⟩ :=
      paint (tail := [3]) (more := [.shift]) ok tree row domain (by simp) next
    simp [project, edge] at path
    obtain ⟨_, rfl⟩ := path
    refine ⟨u, ?_, word, test⟩
    change Reads (Derives g) (.nt (m.name q i)) u
    apply single.mp
    exact ⟨[Atom.nt (m.name q i)], by simp, seq⟩

theorem complete (ok : m.Valid g) {first i q d z : Nat} {w : List Nat} {u : Word}
    (size : i < m.body.size) (row : q < m.rows)
    (beginStep : shift m.t 0 first = some q) (edge : m.t.goto q i = some d)
    (endStep : shift m.t d (m.code 3) = some z)
    (input : m.Input (w ++ [3])) (deriv : Derives g (m.name q i) u)
    (word : erase u = w) (test : allows u [3]) :
    ∃ tr, Postorder m.body [.nt i] w tr ∧
      ¬Blocked m.t m.vs (m.start first w) (.shift :: (tr ++ [.shift])) := by
  subst w
  obtain ⟨tr, tree, clear⟩ := deriv m.Loaded (closed ok) (qs := [(0, 0)]) rfl row size edge
    (by simp) input test
  refine ⟨tr, tree, ?_⟩
  intro stopped
  have later := pass (shift_move beginStep).1 stopped
  rw [(shift_move beginStep).2] at later
  obtain ⟨h, last⟩ := clear [Move.shift] [Move.shift] later
  have dead := pass (shift_move endStep).1 last
  rw [(shift_move endStep).2] at dead
  cases dead

end Model

structure Instance where
  g : Values.Snapshot
  s : Encoding.Source
  raw : Early.Raw
  vetoes : List LR.Veto

namespace Instance

def accept (a : Instance) (i : Nat) (xs : List Nat) : Prop :=
  Succeeds (control a.s a.raw.states) (Handles.framed a.g a.s i xs)

/-- Number only existing caller edges. The verifier verifies all the
    equations at those edges, even if a proposed numbering is not injective. -/
def sites (a : Instance) : Array (Nat × Nat) :=
  (a.raw.states.mapIdx fun q r => r.gotos.map fun e => (q, e.nt)).flatten

def model (a : Instance) : Model := Id.run do
  let mut index : Std.HashMap (Nat × Nat) Nat := {}
  let sites := a.sites
  for key in sites, i in [:sites.size] do index := index.insert key i
  return ⟨grammar a.g.ir, control a.s a.raw.states, column a.g a.s,
    2 :: 3 :: (spelled (List.range a.g.ir.owners.size) ++
      (List.range a.g.starts.size).map Handles.Model.entry),
    .ofList a.vetoes, fun q i => index.getD (q, i) sites.size, a.raw.states.size⟩

def root (m : Model) (start first : Nat) : Option Nat := do
  guard (start < m.body.size)
  let q ← shift m.t 0 first
  guard (q < m.rows)
  let d ← m.t.goto q start
  let _ ← shift m.t d (m.code 3)
  return m.name q start

theorem root_sound {m : Model} {i first tag : Nat}
    (ok : root m i first = some tag) :
    ∃ q d z, i < m.body.size ∧ q < m.rows ∧ shift m.t 0 first = some q ∧
      m.t.goto q i = some d ∧ shift m.t d (m.code 3) = some z ∧ m.name q i = tag := by
  unfold root at ok
  simp [guard, Option.bind_eq_some_iff] at ok
  grind

def rootAt (a : Instance) (m : Model) (i : Nat) : Option Nat := do
  let start ← a.g.starts[i]?
  root m start (a.s.terminals + 2 + i)

def marked (a : Instance) (m : Model) : View :=
  let rs := catalog m.body
  ⟨a.sites.map (fun (q, i) => m.family rs q i),
    (List.range a.g.starts.size).map fun i => (a.rootAt m i).getD a.sites.size⟩

def verify (a : Instance) (v : View) : Bool :=
  let m := a.model
  m.check v.body && (List.range a.g.starts.size).all fun i =>
    (a.rootAt m i).isSome && a.rootAt m i == v.starts[i]?

def Realizes (a : Instance) (v : View) : Prop :=
  ∀ i xs, i < a.g.starts.size → ValidTokens a.g xs →
    (a.accept i xs ↔ Member v i (spelled xs))

private theorem initial (a : Instance) (i : Nat) (xs : List Nat) :
    a.model.start (a.s.terminals + 2 + i) (spelled xs) = Handles.framed a.g a.s i xs := by
  have eq : a.model.code = column a.g a.s := by
    exact rfl
  simp [Model.start, eq, column_spelled, Handles.framed]
  rfl

private theorem vocabulary {a : Instance} {xs : List Nat} (valid : ValidTokens a.g xs) :
    a.model.Input (spelled xs ++ [3]) := by
  intro x hx
  change x ∈ 2 :: 3 :: (spelled (List.range a.g.ir.owners.size) ++ _)
  rcases List.mem_append.mp hx with hit | hit
  · obtain ⟨k, hk, rfl⟩ := List.mem_map.mp hit
    exact List.mem_cons_of_mem 2 (List.mem_cons_of_mem 3 (List.mem_append_left _
      (List.mem_map.mpr ⟨k, List.mem_range.mpr (valid k hk), rfl⟩)))
  · simp [List.mem_singleton.mp hit]

theorem realizes {a : Instance} {v : View} (ok : a.verify v = true)
    (handles : Handles.Valid a.g a.s a.raw)
    (covered : Covered a.g a.s a.raw a.vetoes) : a.Realizes v := by
  intro i xs start valid
  obtain ⟨all, roots⟩ := Bool.and_eq_true_iff.mp ok
  obtain ⟨someRoot, tagged⟩ := Bool.and_eq_true_iff.mp
    (List.all_eq_true.mp roots i (List.mem_range.mpr start))
  have slot := Array.getElem?_eq_getElem start
  obtain ⟨tag, entry⟩ := Option.isSome_iff_exists.mp someRoot
  have tagEq := (eq_of_beq tagged).symm.trans entry
  simp only [rootAt, slot, bind, Option.bind] at entry
  obtain ⟨q, d, z, size, row, first, edge, last, rfl⟩ := root_sound entry
  have correct := Model.valid all
  simp only [Member, languages, List.getElem?_map, tagEq, Option.map_some, Option.some.injEq]
  constructor
  · intro live
    obtain ⟨log, exec⟩ := succeeds_iff.mp live
    obtain ⟨j, tr, chosen, tree, rfl⟩ := (handles i xs start valid).2 log exec
    rw [slot] at chosen
    cases chosen
    rw [← initial] at exec
    exact ⟨_, rfl, Model.sound correct size row first edge tree exec⟩
  · rintro ⟨_, rfl, u, deriv, word, test⟩
    obtain ⟨tr, tree, clear⟩ := Model.complete correct size row first edge last
      (vocabulary valid) deriv word test
    rw [initial] at clear
    exact ((covered.2 i a.g.starts[i] xs tr slot tree).resolve_right clear).succeeds

end Instance
end RustyLR.Marked
