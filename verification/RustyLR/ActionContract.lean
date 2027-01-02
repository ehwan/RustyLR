import RustyLR.ActionTypes

/-! Validate a specification against the original grammar, once for all
    inputs, including all alternatives of a conflict and unused rules. -/
namespace RustyLR.ActionContract
open Lean ActionSpec Language

structure Contract where
  version : Nat
  terminals : Array Kind
  nonterminals : Array Kind
  allowReject : Bool
  rules : List Rule
  deriving FromJson, ToJson

def Contract.nt (c : Contract) (i : Nat) : Kind := c.nonterminals[i]?.getD .any

/-- Literal inputs always shift an integer. A custom token selects its
    pattern's payload sort, including the final fallback. -/
def Contract.token (c : Contract) (code : Nat) := c.terminals[code / 4]?.getD .integer

def Contract.common (c : Contract) (ids : List Nat) : Kind :=
  let k := c.token (ids.headD 0)
  if ids.all (fun a => c.token a == k) then k else .any

theorem common_sound {c : Contract} {ids : List Nat} {a : Nat} {v : Value} (mem : a ∈ ids)
    (h : Has (c.token a) v) :
    Has (c.common ids) v := by
  unfold Contract.common
  dsimp only
  split
  · rename_i same
    exact (beq_iff_eq.mp (List.all_eq_true.mp same a mem)) ▸ h
  · exact .inl rfl

def Contract.kind (c : Contract) : Atom → Kind
  | .nt i => c.nt i
  | .tokens ids => c.common ids
  | .any => .any

/-- The synthetic dispatch production starts with a virtual start code.
    A user tree contains only real token codes, so never needs that action. -/
def virtual : Rhs → Bool
  | .tokens [a] :: _ => a ≥ 6 && a % 4 == 2
  | _ => false

theorem realRule {g : Grammar} {rhs : Rhs} {w : Word} {tr : DFS.Trace} (h : Postorder g rhs w tr)
    (real : ∀ a ∈ w, a % 4 = 1) : virtual rhs = false := by
  cases h with
  | nil | node =>
    rfl
  | @token a ids _ _ _ mem _ =>
    have ordinary := real a (by simp)
    cases ids with
    | nil =>
      simp at mem
    | cons i rest =>
      cases rest with
      | cons =>
        rfl
      | nil =>
        simp at mem
        subst i
        simp [virtual, ordinary]

/-- The grammar projection never creates the unrestricted atom used by
    language inclusion proofs. Every original derivation has a postorder. -/
theorem plain (g : GrammarEvidence.Snapshot) : Plain (grammar g) := by
  intro i rhs mem
  have rule_at := mem
  unfold rules grammar at rule_at
  simp only [Array.getElem?_map] at rule_at
  cases eq : g.nts[i]?
  all_goals simp [eq] at rule_at
  obtain ⟨p, _, rfl⟩ := rule_at
  intro bad
  obtain ⟨x, _, eq⟩ := List.mem_map.mp bad
  unfold atom at eq
  split at eq
  · contradiction
  split at eq
  all_goals contradiction

def arity (a : Generator.Emission) : Nat :=
  let ns := a.original.ir.nts
  if ns.back?.any (·.name == "Augmented") then ns.size - 1 else ns.size

def terminalCount (a : Generator.Emission) :=
  if Classifier.literal a.grammar then 0 else a.declared.otherToken + 1

def slot (c : Contract) (actions : Actions) : ((Nat × Rhs) × Nat) → Bool
  | ((lhs, rhs), id) =>
    match actions[id]?.join with
    | none => virtual rhs
    | some (n, e) =>
      n == rhs.length && fits (rhs.map c.kind) c.allowReject (c.nt lhs) e

def prepare (a : Generator.Emission) (c : Contract) : Except String Actions := do
  let g := grammar a.original.ir
  unless c.version == 1 do throw "wrong action contract version"
  unless c.nonterminals.size == arity a do
    throw s!"expected {arity a} original nonterminal sorts"
  unless c.terminals.size == terminalCount a do
    throw s!"expected {terminalCount a} custom terminal sorts including the fallback"
  let actions ← compileRules g c.rules
  if let some (_, id) := (catalog g).toList.zipIdx.find? (fun row => !slot c actions row) then
    if actions[id]?.join.isNone then throw s!"missing action for production {id}"
    throw s!"ill-typed or forbidden action for production {id}"
  return actions

def WellTyped (g : Grammar) (c : Contract) (actions : Actions) : Prop :=
  ∀ {id : Nat} {lhs rhs}, (catalog g)[id]? = some (lhs, rhs) → virtual rhs = false →
    ∃ e, actions[id]?.join = some (rhs.length, e) ∧
      fits (rhs.map c.kind) c.allowReject (c.nt lhs) e = true

structure Ready (a : Generator.Emission) (c : Contract) (actions : Actions) : Prop where
  version : c.version = 1
  shape : c.nonterminals.size = arity a
  terminals : c.terminals.size = terminalCount a
  original : Plain (grammar a.original.ir)
  compiled : compileRules (grammar a.original.ir) c.rules = .ok actions
  types : WellTyped (grammar a.original.ir) c actions

theorem prepare_sound {a : Generator.Emission} {c : Contract} {actions : Actions}
    (ok : prepare a c = .ok actions) : Ready a c actions := by
  simp only [prepare, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i version
  split at ok
  case isFalse =>
    contradiction
  rename_i shape
  split at ok
  case isFalse =>
    contradiction
  rename_i literals
  split at ok
  · contradiction
  rename_i as compiled
  split at ok
  · split at ok
    all_goals contradiction
  rename_i unknown
  cases ok
  refine ⟨by simpa using version, by simpa using shape, by simpa using literals, plain a.original.ir, compiled, ?_⟩
  intro id lhs rhs found visible
  have member : ((lhs, rhs), id) ∈ (catalog (grammar a.original.ir)).toList.zipIdx :=
    List.mem_zipIdx_iff_getElem?.mpr (by simpa using found)
  have none : (catalog (grammar a.original.ir)).toList.zipIdx.find?
      (fun row => !slot c actions row) = none := by
    cases eq : (catalog (grammar a.original.ir)).toList.zipIdx.find?
        (fun row => !slot c actions row) with
    | none =>
      rfl
    | some x =>
      exact (unknown x.1 x.2 eq).elim
  have entry : slot c actions ((lhs, rhs), id) = true := by
    simpa using List.find?_eq_none.mp none ((lhs, rhs), id) member
  simp only [slot] at entry
  split at entry
  · simp [visible] at entry
  rename_i n e saved
  simp only [Bool.and_eq_true, beq_iff_eq] at entry
  exact ⟨e, by rw [← entry.1, saved], entry.2⟩

def ordinary (a : Generator.Emission) : Bool := a.original.ir.nts.all (·.merge.isNone)

def verify (records : Generator.Records) (c : Contract) : Except String Unit := do
  let a ← Generator.validatedPayload records
  a.check
  unless ordinary a do throw "expected a contract with merge operators"
  let _ ← prepare a c
  return ()

theorem verify_sound {records : Generator.Records} {c : Contract} (ok : verify records c = .ok ()) :
    Generator.validate records = .ok () ∧
    ∃ a actions, Generator.validatedPayload records = .ok a ∧ Ready a c actions := by
  simp only [verify, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  · contradiction
  rename_i a parsed
  split at ok
  · contradiction
  rename_i x checked
  cases x
  split at ok
  case isFalse =>
    contradiction
  split at ok
  · contradiction
  rename_i actions ready
  exact ⟨by simp [Generator.validate, parsed, checked], a, actions, parsed, prepare_sound ready⟩

end RustyLR.ActionContract
