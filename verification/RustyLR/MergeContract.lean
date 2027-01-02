import RustyLR.ActionTotality
import RustyLR.MergeResults

/-! Static closure of every declared pure merge operator on its own
    nonterminal sort. Operands are already successful contributions. -/
namespace RustyLR.MergeContract
open Lean ActionSpec ActionContract Merging

structure Contract where
  actions : ActionContract.Contract
  merges : List Rule
  deriving FromJson, ToJson

def onSort (k : Kind) (op : Expr) := fits [k, k] false k op

def valid (a : Generator.Emission) (c : Contract) (ops : Operators) :=
  (List.range a.original.ir.nts.size).all fun n =>
    !markedIn a n || ops[n]?.join.any (onSort (c.actions.nt n))

def lint (a : Generator.Emission) (c : Contract) : Except String Unit := do
  let _ ← ActionContract.prepare a c.actions
  let ops ← compileOperators a c.merges
  unless valid a c ops do throw "merge operator must preserve its nonterminal sort"

def Closed (a : Generator.Emission) (c : Contract) (ops : Operators) : Prop :=
  ∀ n, markedIn a n = true → ∃ e, ops[n]?.join = some e ∧ onSort (c.actions.nt n) e = true

structure Ready (a : Generator.Emission) (c : Contract) : Prop where
  actions : ∃ xs, ActionContract.Ready a c.actions xs
  operators : ∃ ops, compileOperators a c.merges = .ok ops ∧ Closed a c ops

theorem lint_sound {a : Generator.Emission} {c : Contract} (ok : lint a c = .ok ()) :
    Ready a c := by
  simp only [lint, bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i actions checked
  split at ok
  · contradiction
  rename_i ops compiled
  split at ok
  case isFalse =>
    contradiction
  rename_i passed
  refine ⟨⟨actions, prepare_sound checked⟩, ops, compiled, ?_⟩
  intro n mark
  have lt : n < a.original.ir.nts.size := by
    apply Classical.byContradiction
    intro bad
    simp [markedIn, Array.getElem?_eq_none (Nat.le_of_not_gt bad)] at mark
  have good := List.all_eq_true.mp passed n (List.mem_range.mpr lt)
  cases found : ops[n]?.join with
  | none =>
    simp [mark, found] at good
  | some e =>
    exact ⟨e, rfl, by simpa [mark, found] using good⟩

def verify (records : Generator.Records) (c : Contract) : Except String Unit := do
  let a ← Generator.validatedPayload records
  a.check
  lint a c

theorem verify_sound {records : Generator.Records} {c : Contract} (ok : verify records c = .ok ()) :
    Generator.validate records = .ok () ∧
    ∃ a, Generator.validatedPayload records = .ok a ∧ Ready a c := by
  simp only [verify, bind, Except.bind] at ok
  split at ok
  · contradiction
  rename_i a parsed
  split at ok
  · contradiction
  rename_i x checked
  cases x
  exact ⟨by simp [Generator.validate, parsed, checked], a, parsed, lint_sound ok⟩

theorem join_total {a : Generator.Emission} {c : Contract} {nt : Nat} {p : Plan} {x y : Frame}
    (closed : Closed a c p.operators)
    (mark : markedIn a nt = true) (left : Has (c.actions.nt nt) x.value)
    (right : Has (c.actions.nt nt) y.value) :
    ∃ z : Frame, join p (some nt) x y = .ok z ∧ Has (c.actions.nt nt) z.value := by
  obtain ⟨e, found, ok⟩ := closed nt mark
  have empty : Typed [] [] := by
    exact ⟨rfl, by simp⟩
  have typed := (empty.cons (v := y) right).cons (v := x) left
  have safe := eval_sound (a := ⟨#[x, y], x.span, p.actions.eof⟩) ok typed
  unfold Merging.join
  simp only [found]
  cases h : eval ⟨#[x, y], x.span, p.actions.eof⟩ e with
  | ok v =>
    rw [h] at safe
    exact ⟨{x with value := v}, rfl, safe⟩
  | error err =>
    rw [h] at safe
    cases err
    all_goals simp [Safe] at safe

theorem accumulate_total {a : Generator.Emission} {c : Contract} {nt : Nat} {p : Plan}
    (closed : Closed a c p.operators)
    (mark : markedIn a nt = true) (x : Frame) (xs : List Frame)
    (head : Has (c.actions.nt nt) x.value)
    (typed : ∀ v ∈ xs, Has (c.actions.nt nt) v.value) :
    ∃ ys, accumulate p (some nt) x xs = .ok ys ∧
      ∀ v ∈ ys, Has (c.actions.nt nt) v.value := by
  induction xs generalizing x with
  | nil =>
    exact ⟨[x], rfl, by simpa using head⟩
  | cons y rest ih =>
    obtain ⟨right, more⟩ := List.forall_mem_cons.mp typed
    obtain ⟨z, ok, has⟩ := join_total closed mark head right
    obtain ⟨ys, next, all⟩ := ih z has more
    exact ⟨x :: ys, by simp [accumulate, ok, next, bind, Except.bind, pure, Except.pure],
      List.forall_mem_cons.mpr ⟨head, all⟩⟩

theorem fold_total {a : Generator.Emission} {c : Contract} {nt : Nat} {p : Plan}
    (closed : Closed a c p.operators)
    (mark : markedIn a nt = true) {xs : List Frame}
    (typed : ∀ v ∈ xs, Has (c.actions.nt nt) v.value) :
    ∃ ys, fold p (some nt) xs = .ok ys ∧ Fold p (some nt) xs ys ∧
      ∀ v ∈ ys, Has (c.actions.nt nt) v.value := by
  cases xs with
  | nil =>
    exact ⟨[], rfl, .empty, by simp⟩
  | cons x xs =>
    obtain ⟨first, rest⟩ := List.forall_mem_cons.mp typed
    obtain ⟨ys, ok, all⟩ := accumulate_total closed mark x xs first rest
    exact ⟨ys, ok, fold_sound ok, all⟩

structure Instance where
  contract : Contract
  spans : List Span
  eof : Nat
  payloads : List Value
  deriving FromJson, ToJson

def Instance.arguments (b : Instance) : ActionContract.Instance :=
  ⟨b.contract.actions, b.spans, b.eof, b.payloads⟩

def Instance.policy (b : Instance) : Policy := ⟨b.arguments.spec, b.contract.merges⟩

def bindInput (s : Path.Session) (i : Path.Input) (b : Instance) : Except String Policy := do
  lint s.emission b.contract
  let p ← Merging.prepare s i b.policy
  unless acceptsInput b.contract.actions (Handles.spelled (i.ids s.emission))
      p.actions.initial.remaining do throw "token payload does not satisfy its action contract"
  return b.policy

theorem bindInput_sound {s : Path.Session} {i : Path.Input} {b : Instance} {policy : Policy}
    (ok : bindInput s i b = .ok policy) :
    policy = b.policy ∧ lint s.emission b.contract = .ok () ∧
    ∃ p, Merging.prepare s i policy = .ok p ∧ Closed s.emission b.contract p.operators ∧
      WellTyped (Language.grammar s.emission.original.ir) b.contract.actions p.actions.actions ∧
      Inputs b.contract.actions (Handles.spelled (i.ids s.emission)) p.actions.initial.remaining := by
  simp only [bindInput, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  · contradiction
  rename_i unitValue checked
  cases unitValue
  split at ok
  · contradiction
  rename_i plan prepared
  split at ok
  case isFalse =>
    contradiction
  rename_i input
  cases ok
  refine ⟨rfl, checked, plan, prepared, ?_⟩
  obtain ⟨⟨_, ready⟩, ops, operators, closed⟩ := lint_sound checked
  simp only [Merging.prepare, Instance.policy, operators, bind, Except.bind, pure, Except.pure] at prepared
  split at prepared
  · contradiction
  rename_i program built
  cases prepared
  exact ⟨closed, (compiled (b := b.arguments) ready built).1,
    acceptsInput_sound (by simpa using input)⟩

def readPolicy (s : Path.Session) (i : Path.Input) (json : Json) : Except String Policy := do
  if (json.getObjVal? "contract").isOk then bindInput s i (← Generator.decode json)
  else Generator.decode json

/-- Select the contract format explicitly. Unknown or superfluous fields
    still fail the strict typed decoder in either case. -/
def checkJson (a : Generator.Emission) (json : Json) : Except String Unit := do
  if (json.getObjVal? "merges").isOk then lint a (← Generator.decode json)
  else
    unless ordinary a do throw "expected a contract with merge operators"
    let _ ← ActionContract.prepare a (← Generator.decode json)
    return ()

def verifyJson (records : Generator.Records) (json : Json) : Except String Unit := do
  let a ← Generator.validatedPayload records
  a.check
  checkJson a json

/-- The in-process check and standalone replay have exactly the same
    contract obligations once generation has been verified. -/
theorem checkJson_sound {records : Generator.Records} {a : Generator.Emission} {json : Json}
    (parsed : Generator.validatedPayload records = .ok a)
    (valid : Generator.validate records = .ok ()) (ok : checkJson a json = .ok ()) :
    (∃ c : Contract, Generator.decode json = .ok c ∧ verify records c = .ok ()) ∨
    (∃ c : ActionContract.Contract, Generator.decode json = .ok c ∧ ActionContract.verify records c = .ok ()) := by
  simp only [Generator.validate, parsed] at valid
  simp only [checkJson, bind, Except.bind] at ok
  split at ok
  · split at ok
    · contradiction
    rename_i c found
    exact .inl ⟨c, found, by simp [verify, parsed, valid, ok, bind, Except.bind]⟩
  · split at ok
    case isFalse =>
      contradiction
    rename_i unmarked
    split at ok
    · contradiction
    rename_i c found
    split at ok
    · contradiction
    rename_i actions ready
    exact .inr ⟨c, found, by simp [ActionContract.verify, parsed, valid, unmarked, ready,
      bind, Except.bind, pure, Except.pure]⟩

end RustyLR.MergeContract
