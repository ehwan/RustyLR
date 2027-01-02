import RustyLR.SourceTree
import RustyLR.ActionSpec

/-! Certify a value, a rejection, or a prefix of semantic successes.
    The consumer supplies a specification independently of the producer. -/
namespace RustyLR.ActionResults
open Lean DFS Path ActionSpec

structure Domain where
  trees : SourceTree.Plan
  program : ActionSpec.Program

def prepare (s : Session) (i : Input) (spec : Spec) : Except String Domain := do
  let program ← ActionSpec.compile s i spec
  return ⟨← SourceTree.prepare s i, program⟩

theorem prepare_sound {s : Session} {i : Input} {spec : Spec} {d : Domain}
    (ok : prepare s i spec = .ok d) :
    ActionSpec.compile s i spec = .ok d.program ∧ SourceTree.prepare s i = .ok d.trees := by
  unfold prepare at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  split at ok
  · contradiction
  cases ok
  exact ⟨by assumption, by assumption⟩

def judge (s : Session) (i : Input) (d : Domain) (fuel : Nat) (w : Witness) :
    Except String (Option Frame) := do
  let e ← ParseTree.expand s i w fuel
  let body ← SourceTree.derive s i d.trees fuel e.before
  match run d.program body d.program.initial with
  | .error .rejected => return none
  | .error (.invalid why) => throw why
  | .ok value => return some value

def Outcome (p : ActionSpec.Program) (body : Trace) : Option Frame → Prop
  | some x => ∃ pos, Steps p p.initial body ⟨[x], [], pos⟩
  | none => ∃ pre id post d, body = pre ++ .reduce id :: post ∧
      Steps p p.initial pre d ∧ reduce p d id = .error .rejected

theorem judge_sound {records : Generator.Records} {i : Input} {s : Session} {d : Domain}
    {fuel : Nat} {w : Witness} {x : Option Frame} (loaded : load records i = .ok s)
    (ok : judge s i d fuel w = .ok x) :
    ∃ e body, ParseTree.Valid s i w e ∧ SourceTree.Restored s i d.trees fuel e.before body ∧
      Outcome d.program body x := by
  unfold judge at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i e path
  split at ok
  · contradiction
  rename_i body tree
  refine ⟨e, body, ParseTree.expand_sound loaded path, SourceTree.derive_sound tree, ?_⟩
  split at ok
  all_goals try contradiction
  · cases ok
    exact run_rejected (by assumption)
  · cases ok
    exact run_ok (by assumption)

def check (s : Session) (i : Input) (d : Domain) (fuel : Nat) (w : Witness)
    (expected : Option Frame) : Except String Unit :=
  match judge s i d fuel w with
  | .error e => .error e
  | .ok x => if x = expected then .ok () else .error "different value, span or rejection"

theorem check_sound {s : Session} {i : Input} {d : Domain} {fuel : Nat} {w : Witness}
    {x : Option Frame} (ok : check s i d fuel w x = .ok ()) :
    judge s i d fuel w = .ok x := by
  unfold check at ok
  split at ok
  · contradiction
  split at ok
  case isFalse =>
    contradiction
  subst x
  assumption

structure Claim where
  path : Witness
  result : Frame
  deriving FromJson, ToJson, DecidableEq, Repr

inductive Checked where
  | answer (claim : Claim)
  | invalid (why : String)
  deriving DecidableEq

/-- A malformed action, exhausted budget or failed restoration is an error
    item. It cannot be filtered away like a checked semantic rejection. -/
def select (s : Session) (i : Input) (d : Domain) (fuel : Nat)
    (a : Enumeration.Answer) : Option Checked :=
  let path := a.witness i
  match judge s i d fuel path with
  | .error e => some (.invalid e)
  | .ok none => none
  | .ok (some value) => some (.answer ⟨path, value⟩)

theorem skip_iff {s : Session} {i : Input} {d : Domain} {fuel : Nat} {a : Enumeration.Answer} :
    select s i d fuel a = none ↔ judge s i d fuel (a.witness i) = .ok none := by
  unfold select
  simp only
  split
  all_goals simp_all

theorem selected {s : Session} {i : Input} {d : Domain} {fuel : Nat} {a : Enumeration.Answer}
    {claim : Claim} (ok : select s i d fuel a = some (.answer claim)) :
    claim.path = a.witness i ∧ judge s i d fuel claim.path = .ok (some claim.result) := by
  unfold select at ok
  simp only at ok
  split at ok
  all_goals simp at ok
  subst claim
  exact ⟨rfl, by assumption⟩

def unwrap : Checked → Except String Claim
  | .invalid e => .error e
  | .answer c => .ok c

def collect (s : Session) (i : Input) (d : Domain) (fuel : Nat) (limit : Option Nat) :
    Except String (List Claim) := do
  let xs ← Enumeration.enumerate s i fuel limit (select s i d fuel)
  xs.mapM unwrap

private theorem unwrap_sound {xs : List Checked} {ys : List Claim}
    (ok : List.mapM unwrap xs = .ok ys) :
    xs = ys.map Checked.answer := by
  induction xs generalizing ys with
  | nil =>
    cases ok
    rfl
  | cons x xs ih =>
    rw [List.mapM_cons] at ok
    cases x with
    | invalid =>
      contradiction
    | answer c =>
      cases h : xs.mapM unwrap with
      | error =>
        simp [unwrap, h, bind, Except.bind] at ok
      | ok cs =>
        simp [unwrap, h, bind, Except.bind, pure, Except.pure] at ok
        subst ys
        simp [ih h]

theorem collect_sound {records : Generator.Records} {i : Input} {s : Session} {d : Domain}
    {fuel : Nat} {limit : Option Nat} {ys : List Claim} (loaded : load records i = .ok s)
    (ok : collect s i d fuel limit = .ok ys) :
    ∃ n, covered s.table.machine n (i.root s.emission) = true ∧
      Enumeration.want limit ((Enumeration.reference s.table.machine n (Enumeration.start s i)).filterMap
        (select s i d fuel)) = ys.map Checked.answer := by
  unfold collect at ok
  simp only [bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i xs search
  obtain ⟨n, bound, eq⟩ := Enumeration.enumerate_sound loaded search
  exact ⟨n, bound, eq.symm.trans (unwrap_sound ok)⟩

def compare (s : Session) (i : Input) (d : Domain) (fuel : Nat)
    (req : Enumeration.Request) (expected : List Claim) : Except String Unit :=
  match collect s i d fuel (req.probe expected.length) with
  | .error e => .error e
  | .ok got => if req.matches got expected then .ok () else .error "different semantic results or order"

theorem compare_sound {records : Generator.Records} {i : Input} {s : Session} {d : Domain}
    {fuel : Nat} {req : Enumeration.Request} {expected : List Claim}
    (loaded : load records i = .ok s)
    (ok : compare s i d fuel req expected = .ok ()) :
    ∃ n got, covered s.table.machine n (i.root s.emission) = true ∧
      Enumeration.want req.limit ((Enumeration.reference s.table.machine n (Enumeration.start s i)).filterMap
        (select s i d fuel)) = got.map Checked.answer ∧ req.matches got expected := by
  unfold compare at ok
  split at ok
  · contradiction
  rename_i got search
  split at ok
  case isFalse =>
    contradiction
  obtain ⟨n, bound, eq⟩ := collect_sound loaded search
  rename_i matched
  exact ⟨n, got, bound, req.confirmed Checked.answer eq matched, matched⟩

end RustyLR.ActionResults
