import RustyLR.ParseTree
import RustyLR.Enumeration
import RustyLR.Unwind

/-! Recover one derivation in the original typed grammar. Tie it both to
    this optimized occurrence and to the independently rebuilt, unmarked
    reference LR program with the original conflict declarations. -/
namespace RustyLR.SourceTree
open DFS Path ParseTree Generator

def follows (t : Machine) : Trace → Config → Bool
  | [], c => accepted c
  | m :: ms, c => (order (moves t c)).contains m && follows t ms (child t c m)

theorem follows_sound {t : Machine} {tr : Trace} {c : Config} (ok : follows t tr c = true) :
    Exec t c tr := by
  induction tr generalizing c with
  | nil =>
    exact .done ok
  | cons m ms ih =>
    simp only [follows, Bool.and_eq_true, List.contains_iff_mem] at ok
    exact .step ok.1 (ih ok.2)

structure Plan where
  base : Marked.Plan
  undo : List Unwind.Pass
  plain : List Unwind.Pass

def prepare (s : Session) (i : Input) : Except String Plan := do
  let a := s.emission.original
  let base ← Marked.reconstruct a s.emission.declared none
  Origins.verify a base.path
  return ⟨base, Unwind.schedule a i.start s.emission.transformations,
    Unwind.schedule a i.start base.path⟩

def Plan.machine (p : Plan) := control p.base.ref.s p.base.ref.raw.states

def Plan.root (p : Plan) (i : Input) (xs : List Nat) :=
  Handles.framed p.base.ref.g p.base.ref.s i.start xs

def frame (body : Trace) := .shift :: (body ++ [.shift])

def same (p : Plan) (xs : List Nat) (fuel : Nat) (body log : Trace) : Bool :=
  (Unwind.restore p.plain xs fuel log).toOption == some body

/-- Most grammars use the original postorder unchanged on the reference
    machine. Mandatory expansion can change production numbers even at
    optimization level none. In that case search for a matching derivation,
    then independently replay it. This search makes no ordering claim. -/
def propose (p : Plan) (i : Input) (xs : List Nat) (fuel : Nat) (body : Trace) :
    Except String Trace := do
  let c := p.root i xs
  if follows p.machine (frame body) c && same p xs fuel body (frame body) then return frame body
  let select := fun a : Enumeration.Answer =>
    if same p xs fuel body a.trace then some a.trace else none
  let logs ← Enumeration.scan p.machine select fuel (some 1) [⟨c, []⟩] []
  let [tr] := logs | throw "no matching source path after conflict resolution"
  return tr

def derive (s : Session) (i : Input) (p : Plan) (fuel : Nat) (before : Trace) :
    Except String Trace := do
  let xs := i.ids s.emission
  let body ← Unwind.restore p.undo xs fuel before
  unless PostorderCheck.check s.emission.original i.start xs body do
    throw "invalid original production tree"
  let trace ← propose p i xs fuel body
  if follows p.machine trace (p.root i xs) && same p xs fuel body trace then return body
  throw "source path does not agree with the restored tree"

def make (s : Session) (i : Input) (body : Trace) : Tree :=
  ⟨1, i.start, i.ids s.emission, body.map encode⟩

def output (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Tree := do
  let expanded ← expand s i w fuel
  let p ← prepare s i
  return make s i (← derive s i p fuel expanded.before)

structure Restored (s : Session) (i : Input) (p : Plan) (fuel : Nat)
    (before body : Trace) : Prop where
  restored : Unwind.restore p.undo (i.ids s.emission) fuel before = .ok body
  tree : Recognition.TreeAt s.emission.original i.start (i.ids s.emission) (frame body)
  policy : ∃ tr, Exec p.machine (p.root i (i.ids s.emission)) tr ∧
    Unwind.restore p.plain (i.ids s.emission) fuel tr = .ok body

theorem derive_sound {s : Session} {i : Input} {p : Plan} {fuel : Nat} {before body : Trace}
    (ok : derive s i p fuel before = .ok body) : Restored s i p fuel before body := by
  unfold derive at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i log undo
  split at ok
  case isFalse =>
    contradiction
  rename_i checked
  simp [pure, Except.pure] at ok
  split at ok
  · contradiction
  rename_i tr _
  split at ok
  case isFalse =>
    contradiction
  rename_i pass
  cases ok
  obtain ⟨steps, agrees⟩ := pass
  refine ⟨undo, PostorderCheck.sound (by simpa using checked), tr, follows_sound steps, ?_⟩
  unfold same at agrees
  simp only [beq_iff_eq] at agrees
  cases h : Unwind.restore p.plain (i.ids s.emission) fuel tr
  all_goals simp [h, Except.toOption] at agrees
  rw [agrees]

theorem reference_sound {s : Session} {i : Input} {p : Plan} (ok : prepare s i = .ok p) :
    Marked.reference s.emission.original s.emission.declared = .ok p.base.ref ∧
    p.undo = Unwind.schedule s.emission.original i.start s.emission.transformations ∧
    p.plain = Unwind.schedule s.emission.original i.start p.base.path ∧
    Origins.Valid s.emission.original p.base.path := by
  unfold prepare at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i r built
  split at ok
  · contradiction
  rename_i verified
  cases ok
  exact ⟨Marked.reference_sound built, rfl, rfl, Origins.verify_sound verified⟩

def Plan.Checked (p : Plan) : Prop :=
  (∀ pass ∈ p.undo, pass.toStage.check = true) ∧
  (∀ pass ∈ p.plain, pass.toStage.check = true)

theorem checked_maps {records : Records} {i : Input} {s : Session} {p : Plan}
    (loaded : load records i = .ok s)
    (prepared : prepare s i = .ok p) : p.Checked := by
  obtain ⟨_, undo, plain, proof⟩ := reference_sound prepared
  have cert := load_sound loaded
  have main := validate_origins cert.parsed cert.checked
  unfold Plan.Checked
  rw [undo, plain]
  exact ⟨Unwind.schedule_checked main i.start, Unwind.schedule_checked proof i.start⟩

theorem output_sound {records : Records} {i : Input} {s : Session} {w : Witness} {fuel : Nat}
    {v : Tree} (loaded : load records i = .ok s)
    (ok : output s i w fuel = .ok v) :
    ∃ e p body, ParseTree.Valid s i w e ∧ prepare s i = .ok p ∧
      p.Checked ∧ Restored s i p fuel e.before body ∧ v = make s i body ∧ v.log = frame body := by
  unfold output at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i e expanded
  split at ok
  · contradiction
  rename_i p prepared
  split at ok
  · contradiction
  rename_i body derived
  cases ok
  refine ⟨e, p, body, expand_sound loaded expanded, prepared, checked_maps loaded prepared,
    derive_sound derived, rfl, ?_⟩
  have inverse : decodeMove ∘ encode = id := by
    funext m
    cases m
    all_goals rfl
  simp [make, Tree.log, frame, List.map_map, inverse]

def check (s : Session) (i : Input) (w : Witness) (fuel : Nat) (expected : Tree) :
    Except String Unit :=
  match output s i w fuel with
  | .error e => .error e
  | .ok tree => if tree = expected then .ok () else .error "different original production tree"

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

end RustyLR.SourceTree
