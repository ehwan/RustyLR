import RustyLR.Frontend
import RustyLR.OrderedComparison
import RustyLR.MergeContract
import RustyLR.Uniqueness

/-! One generation request. Every optional proof refers to the submitted
    target. The action check reuses its validation instead of independently
    running the full table verifier again. -/
namespace RustyLR.Generation
open Generator

def paths (base : Records) (target : Option Records) (unique equivalent : Bool) :
    Except String Unit :=
  if unique then
    match Suffix.verify base target none true with
    | .error e => .error e
    | .ok _ => if equivalent then OrderedGraph.verify base (target.getD base) true else .ok ()
  else if equivalent then OrderedGraph.verify base (target.getD base) true
  else validate (target.getD base)

structure Properties (base : Records) (target : Option Records) (unique equivalent : Bool) : Prop where
  valid : validate (target.getD base) = .ok ()
  one : unique = true → ∃ w, Suffix.verify base target none true = .ok w
  ordered : equivalent = true → OrderedGraph.verify base (target.getD base) true = .ok ()

theorem paths_sound {base : Records} {target : Option Records} {unique equivalent : Bool}
    (ok : paths base target unique equivalent = .ok ()) :
    Properties base target unique equivalent := by
  unfold paths at ok
  split at ok
  · split at ok
    · contradiction
    rename_i w proof
    refine ⟨?_, fun _ => ⟨w, proof⟩, fun h => by simpa [h] using ok⟩
    cases target with
    | none =>
      obtain ⟨_, cert, _⟩ := Suffix.verify_sound proof
      exact cert.checked
    | some other =>
      obtain ⟨_, _, pair⟩ := Suffix.verify_sound proof
      exact pair.optimized.checked
  split at ok
  · obtain ⟨_, _, pair, _⟩ := OrderedGraph.verify_sound ok
    exact ⟨pair.right.checked, fun _ => by contradiction, fun _ => ok⟩
  exact ⟨ok, fun _ => by contradiction, fun _ => by contradiction⟩

def live : Option Frontend.Report → Except String Unit
  | none => .ok ()
  | some r => do Frontend.verify (← Frontend.current) r

def actions (records : Records) : Option String → Except String Unit
  | none => .ok ()
  | some text => do
    let a ← validatedPayload records
    MergeContract.checkJson a (← Lean.Json.parse text)

def verify (report : Option Frontend.Report) (base : Records) (target : Option Records)
    (unique equivalent : Bool) (contract : Option String) : Except String Unit :=
  match live report with
  | .error e => .error s!"generation rejected: {e}"
  | .ok () =>
    match paths base target unique equivalent with
    | .error e => .error (if unique || equivalent then s!"Unknown — {e}" else s!"generation rejected: {e}")
    | .ok () =>
      match actions (target.getD base) contract with
      | .error e => .error s!"action contract rejected: {e}"
      | .ok () => .ok ()

theorem verify_sound {report : Option Frontend.Report} {base : Records}
    {target : Option Records} {unique equivalent : Bool} {contract : Option String}
    (ok : verify report base target unique equivalent contract = .ok ()) :
    Properties base target unique equivalent ∧
    (∀ r, report = some r → ∃ m, Frontend.current = .ok m ∧ m.check r = true) ∧
    (∀ text, contract = some text → ∃ json,
      Lean.Json.parse text = .ok json ∧ MergeContract.verifyJson (target.getD base) json = .ok ()) := by
  -- Success rules out the error branch at each of the three checks.
  unfold verify at ok
  split at ok
  · contradiction
  rename_i frontend
  split at ok
  · contradiction
  rename_i checked
  split at ok
  · contradiction
  rename_i policy

  have result := paths_sound checked
  refine ⟨result, ?_, ?_⟩

  -- A supplied report must agree with the loaded frontend model.
  · rintro r rfl
    simp only [live, bind, Except.bind] at frontend
    split at frontend
    · contradiction
    rename_i m loaded
    refine ⟨m, loaded, ?_⟩
    unfold Frontend.verify at frontend
    split at frontend
    · contradiction
    split at frontend
    · assumption
    · contradiction

  -- Reuse the payload validation from the path check to establish
  -- the contract for the target, or for the base when there is no target.
  · rintro text rfl
    simp only [actions, bind, Except.bind] at policy
    split at policy
    · contradiction
    rename_i a parsed
    split at policy
    · contradiction
    rename_i json found
    have valid := result.valid
    simp only [validate, parsed] at valid
    refine ⟨json, found, ?_⟩
    simp [MergeContract.verifyJson, parsed, valid, policy, bind, Except.bind]

end RustyLR.Generation
