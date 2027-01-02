import RustyLR.Path

/-! Recover the production postorder of a specific accepting occurrence.
    A table shortcut can hide only a forced reduction. Validate the two
    shortcut boundaries separately, including their complete fork menus. -/
namespace RustyLR.ParseTree
open Lean DFS Path Generator

def forced (menu : List Move) : Move → Bool
  | .reduce k => menu == [.reduce k]
  | .shift => false

/-- Consume logs in execution order, while Trim is defined on histories.
    Repeated forced moves can be matched greedily. A mismatch at a fork
    must fail even if some other parse has the same yield. -/
def aligns (a b : Machine) : Trace → Trace → Config → Config → Bool
  | [], ys, _, _ => ys.isEmpty
  | m :: ms, ys, c, d =>
    let left := order (moves a c)
    let right := order (moves b d)
    if ys.head? == some m && left == right && left.contains m then
      aligns a b ms ys.tail (child a c m) (child b d m)
    else if forced left m then aligns a b ms ys (child a c m) d
    else false

private theorem advance {a b : Machine} {input : List Nat} {x y : Trace} (h : Trim a b input x y)
    (ms ys : Trace)
    (ok : aligns a b ms ys (atHistory a input x) (atHistory b input y) = true) :
    Trim a b input (ms.reverse ++ x) (ys.reverse ++ y) := by
  induction ms generalizing x y ys with
  | nil =>
    simp [aligns] at ok
    subst ys
    exact h
  | cons m ms ih =>
    rw [aligns] at ok
    simp only at ok
    split at ok
    · rename_i same
      simp only [Bool.and_eq_true, beq_iff_eq, List.contains_iff_mem] at same
      cases ys with
      | nil =>
        simp at same
      | cons n ns =>
        have eq : n = m := by
          exact Option.some.inj same.1.1
        subst n
        simpa using ih (h.keep same.1.2 same.2) ns ok
    · split at ok
      case isFalse =>
        contradiction
      rename_i only
      cases m with
      | shift =>
        contradiction
      | reduce k =>
        simp only [forced, beq_iff_eq] at only
        simpa using ih (h.skip only) ys ok

theorem aligns_sound {a b : Machine} {ms ys : Trace} {input : List Nat}
    (ok : aligns a b ms ys ⟨[(0, 0)], input, []⟩ ⟨[(0, 0)], input, []⟩ = true) :
    Trim a b input ms.reverse ys.reverse := by
  simpa using advance (input := input) .nil ms ys ok

def raw (s : Session) := control s.emission.payload.source s.emission.builder.raw.states
def bypassed (s : Session) := control s.emission.payload.source s.emission.route.bypassed
def folded (s : Session) := control s.emission.payload.source s.emission.route.folded

structure Expansion where
  before : Trace
  after : Trace

def expand (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Expansion := do
  let root := i.root s.emission
  let after ← Path.check s i w fuel
  let before ← replay (raw s) fuel root w.slots
  let mid ← replay (bypassed s) fuel root w.slots
  let compact ← replay (folded s) fuel root w.slots
  if compact = after && aligns (raw s) (bypassed s) before mid root root &&
      aligns (bypassed s) (folded s) mid compact root root then
    return ⟨before, after⟩
  throw "cannot align this path through table shortcuts"

structure Valid (s : Session) (i : Input) (w : Witness) (e : Expansion) : Prop where
  decoded : Occurrence s.table.machine (i.root s.emission) w.slots e.after
  originalRows : Occurrence (raw s) (i.root s.emission) w.slots e.before
  compactRows : Occurrence (folded s) (i.root s.emission) w.slots e.after
  hidden : s.emission.route.hidden s.emission.payload.source s.emission.builder.raw.states
    (i.root s.emission).input e.before.reverse e.after.reverse
  tree : Recognition.TreeAt s.emission.grammar i.start (i.ids s.emission) e.before
  permitted : ∃ sites, s.emission.builder.Sites sites ∧
    ¬Completeness.Blocked (raw s) (.ofList sites) (i.root s.emission) e.before

private theorem atRoot {s : Session} {i : Input} {t : Machine} {fuel : Nat} {js : List Nat}
    {tr : Trace}
    (ok : replay t fuel (i.root s.emission) js = .ok tr) :
    Occurrence t (i.root s.emission) js tr := by
  obtain ⟨_, run, eq⟩ := replay_sound ok
  simp only [Input.root, List.reverse_nil, List.nil_append] at eq
  subst tr
  exact run

theorem expand_sound {records : Records} {i : Input} {s : Session} {w : Witness} {fuel : Nat}
    {e : Expansion} (loaded : load records i = .ok s)
    (ok : expand s i w fuel = .ok e) : Valid s i w e := by
  have loaded_session := load_sound loaded
  obtain ⟨_, parsed, _, _, _, _, _, _, _, _, _, _, recognition, _⟩ := validate_sound loaded_session.checked
  rw [loaded_session.parsed] at parsed
  cases parsed
  obtain ⟨_, _, sites, _, _, siteOK, all⟩ := recognition
  have allowed := loaded_session.allowed
  simp only [Input.allowed, Bool.and_eq_true, decide_eq_true_eq] at allowed
  have policy := (all i.start (i.ids s.emission) allowed.2 loaded_session.word).2.2.1
  rw [← loaded_session.root] at policy
  unfold expand at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i after actual
  split at ok
  · contradiction
  rename_i before first
  split at ok
  · contradiction
  rename_i mid _
  split at ok
  · contradiction
  rename_i last final
  split at ok
  · rename_i aligned
    simp only [Bool.and_eq_true, decide_eq_true_eq] at aligned
    obtain ⟨⟨rfl, left⟩, right⟩ := aligned
    cases ok
    have path := atRoot first
    obtain ⟨tree, permitted⟩ := (policy before).mp path.exec
    exact ⟨(Path.check_sound loaded actual).2.2.2.1, path, atRoot final,
      ⟨mid.reverse, aligns_sound left, aligns_sound right⟩, tree, sites, siteOK, permitted⟩
  · contradiction

/-- A production catalog index plus one represents a reduction. Zero reads
    the next original terminal identity. Virtual start and EOF are implicit. -/
structure Tree where
  version : Nat
  start : Nat
  terminals : List Nat
  postorder : List Nat
  deriving DecidableEq, FromJson, ToJson, Repr

def encode : Move → Nat
  | .shift => 0
  | .reduce k => k + 1

def decodeMove : Nat → Move
  | 0 => .shift
  | k + 1 => .reduce k

def Tree.log (v : Tree) : Trace := .shift :: (v.postorder.map decodeMove ++ [.shift])

def treeOf (s : Session) (i : Input) (e : Expansion) : Tree :=
  ⟨1, i.start, i.ids s.emission, e.before.tail.dropLast.map encode⟩

theorem roundtrip {s : Session} {i : Input} {w : Witness} {e : Expansion} (h : Valid s i w e) :
    (treeOf s i e).log = e.before := by
  obtain ⟨_, tr, _, _, form⟩ := h.tree
  have inverse : decodeMove ∘ encode = id := by
    funext m
    cases m
    all_goals rfl
  simp [treeOf, Tree.log, form, List.map_map, inverse]

def output (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Tree :=
  (expand s i w fuel).map (treeOf s i)

theorem output_sound {records : Records} {i : Input} {s : Session} {w : Witness} {fuel : Nat}
    {v : Tree} (loaded : load records i = .ok s)
    (ok : output s i w fuel = .ok v) :
    v.version = 1 ∧ v.start = i.start ∧ v.terminals = i.ids s.emission ∧
    ∃ tr, Valid s i w ⟨v.log, tr⟩ := by
  unfold output at ok
  cases run : expand s i w fuel with
  | error e =>
    simp [run, Except.map] at ok
  | ok e =>
    simp [run, Except.map] at ok
    subst v
    have expanded := expand_sound loaded run
    exact ⟨rfl, rfl, rfl, e.after, by
        rw [roundtrip expanded]
        exact expanded⟩

def check (s : Session) (i : Input) (w : Witness) (fuel : Nat) (expected : Tree) :
    Except String Unit :=
  match output s i w fuel with
  | .error e => .error e
  | .ok tree => if tree = expected then .ok () else .error "different production tree"

theorem check_sound {s : Session} {i : Input} {w : Witness} {fuel : Nat} {v : Tree}
    (ok : check s i w fuel v = .ok ()) :
    output s i w fuel = .ok v := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  subst v
  assumption

end RustyLR.ParseTree
