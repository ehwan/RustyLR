import RustyLR.ActionContract
import RustyLR.ActionResults

/-! A checked contract is safe on every original derivation. No search
    through the LR table, token corpus or bound on tree depth is needed. -/
namespace RustyLR.ActionContract
open ActionSpec Language DFS

/-- Relate a frame to the original token identity, before class merging. -/
inductive Inputs (c : Contract) : Word → List Frame → Prop
  | nil : Inputs c [] []
  | cons {a : Nat} {w : Word} {x : Frame} {xs : List Frame} :
      a % 4 = 1 → Has (c.token a) x.value → Inputs c w xs →
      Inputs c (a :: w) (x :: xs)

theorem Inputs.real {c : Contract} {w : Word} {xs : List Frame} (ok : Inputs c w xs) :
    ∀ a ∈ w, a % 4 = 1 := by
  induction ok with
  | nil =>
    simp
  | cons h _ _ ih =>
    exact List.forall_mem_cons.mpr ⟨h, ih⟩

theorem Inputs.split {c : Contract} {u w : Word} {xs : List Frame} (ok : Inputs c (u ++ w) xs) :
    ∃ front back, xs = front ++ back ∧ Inputs c u front ∧ Inputs c w back := by
  induction u generalizing xs with
  | nil =>
    exact ⟨[], xs, rfl, .nil, ok⟩
  | cons a u ih =>
    cases ok with
    | @cons _ _ x rest real h after =>
      obtain ⟨front, back, rfl, before, next⟩ := ih after
      exact ⟨x :: front, back, rfl, .cons real h before, next⟩

def acceptsInput (c : Contract) : Word → List Frame → Bool
  | [], [] => true
  | a :: w, x :: xs =>
    a % 4 == 1 && accepts (c.token a) (kindOf x.value) && acceptsInput c w xs
  | _, _ => false

theorem acceptsInput_sound {c : Contract} {w : Word} {xs : List Frame}
    (ok : acceptsInput c w xs = true) : Inputs c w xs := by
  induction w generalizing xs with
  | nil =>
    cases xs
    · exact .nil
    · contradiction
  | cons a w ih =>
    cases xs with
    | nil =>
      contradiction
    | cons x xs =>
      simp only [acceptsInput, Bool.and_eq_true, beq_iff_eq] at ok
      exact .cons ok.1.1 (weaken ok.1.2 (.inr rfl)) (ih ok.2)

theorem reduction {g : Grammar} {c : Contract} {p : ActionSpec.Program} {lhs : Nat}
    {rhs : Rhs} {id : Nat} (types : WellTyped g c p.actions)
    (found : (catalog g)[id]? = some (lhs, rhs)) {children : List Frame}
    (visible : virtual rhs = false) (typed : Typed (rhs.map c.kind) children)
    (prev : Nat) (stack tail : List Frame) (rest : Trace) (Q : Eval Frame → Prop)
    (reject : c.allowReject = true → Q (.error .rejected))
    (cont : ∀ x : Frame, Has (c.nt lhs) x.value → Q (run p rest ⟨x :: stack, tail, prev⟩)) :
    Q (run p (.reduce id :: rest) ⟨children.reverse ++ stack, tail, prev⟩) := by
  obtain ⟨e, act, ok⟩ := types found visible
  have length : children.reverse.length = rhs.length := by
    simp [typed.size]
  let args := argsFor p.eof prev children
  have inputs : Typed (rhs.map c.kind) args.1.children.toList := by
    simpa [args, argsFor] using typed
  have safe := eval_sound ok inputs

  simp only [run, step, reduce, act, List.splitAt_eq, List.take_left' length, List.drop_left' length,
    List.reverse_reverse, length, beq_self_eq_true, bind, Except.bind, pure, Except.pure]
  cases ev : eval (argsFor p.eof prev children).1 e with
  | ok v =>
    rw [ev] at safe
    exact cont ⟨v, args.1.span, args.2⟩ safe
  | error err =>
    rw [ev] at safe
    cases err with
    | invalid =>
      exact False.elim safe
    | rejected =>
      exact reject safe

/-- Evaluate a forest in front of an arbitrary continuation. The forest
    consumes its own tokens and leaves one typed frame per symbol, in stack
    order. A rejection terminates the whole continuation. -/
theorem forest {g : Grammar} {c : Contract} {p : ActionSpec.Program} {xs : Rhs} {w : Word}
    {tr : Trace} (types : WellTyped g c p.actions)
    (tree : Postorder g xs w tr) (Q : Eval Frame → Prop)
    (reject : c.allowReject = true → Q (.error .rejected))
    (tokens tail stack : List Frame) (prev : Nat) (rest : Trace)
    (inputs : Inputs c w tokens)
    (cont : ∀ frames pos, Typed (xs.map c.kind) frames →
      Q (run p rest ⟨frames.reverse ++ stack, tail, pos⟩)) :
    Q (run p (tr ++ rest) ⟨stack, tokens ++ tail, prev⟩) := by
  induction tree generalizing tokens tail stack prev rest with
  | nil =>
    cases inputs
    exact cont [] prev ⟨rfl, by simp⟩
  | @token a ids xs w tr read _ ih =>
    cases inputs with
    | @cons _ _ x restTokens _ has after =>
      apply ih restTokens tail (x :: stack) x.span.stop rest after
      intro frames pos h
      have first : Has (c.kind (.tokens ids)) x.value := by
        exact common_sound read has
      simpa [List.reverse_cons, List.append_assoc] using cont (x :: frames) pos (h.cons first)
  | @node lhs rhs id xs u w body tr prod first _ kids siblings =>
    obtain ⟨front, back, rfl, before, after⟩ := inputs.split
    rw [List.append_assoc, List.append_assoc]
    apply kids front (back ++ tail) stack prev (.reduce id :: (tr ++ rest)) before
    intro children pos typed
    apply reduction types prod (realRule first before.real) typed pos stack (back ++ tail) (tr ++ rest) Q reject
    intro x has
    apply siblings back tail (x :: stack) pos rest after
    intro frames final h
    simpa [List.reverse_cons, List.append_assoc] using cont (x :: frames) final (h.cons has)

/-- All alternatives, including indistinguishable duplicate productions,
    share this theorem. The result holds for arbitrary token positions. -/
theorem allTrees {g : Grammar} {c : Contract} {p : ActionSpec.Program} {start : Nat}
    {w : Word} {body : Trace} (types : WellTyped g c p.actions)
    (tree : Postorder g [.nt start] w body) (tokens : List Frame)
    (inputs : Inputs c w tokens) :
    Safe c.allowReject (fun x : Frame => Has (c.nt start) x.value)
      (run p body ⟨[], tokens, 0⟩) := by
  have done := forest types tree (Safe c.allowReject (fun x : Frame => Has (c.nt start) x.value))
    (fun h => h) tokens [] [] 0 [] inputs
  simp only [List.append_nil] at done
  apply done
  intro frames pos typed
  obtain ⟨v, hit, has⟩ := typed.child 0 (c.nt start) rfl
  have len : frames.length = 1 := by
    simpa using typed.size
  cases frames with
  | nil =>
    contradiction
  | cons x xs =>
    simp at len hit
    subst x xs
    exact has

/-- The contract supplies all actions. Runtime data cannot override an
    expression while retaining the static result. -/
structure Instance where
  contract : Contract
  spans : List Span
  eof : Nat
  payloads : List Value
  deriving Lean.FromJson, Lean.ToJson

def Instance.spec (b : Instance) : Spec :=
  ⟨b.contract.version, b.contract.rules, b.spans, b.eof, b.payloads⟩

def bindInput (s : Path.Session) (i : Path.Input) (b : Instance) :
    Except String ActionResults.Domain := do
  unless ordinary s.emission do throw "expected a contract with merge operators"
  let _ ← prepare s.emission b.contract
  let d ← ActionResults.prepare s i b.spec
  unless acceptsInput b.contract (Handles.spelled (i.ids s.emission)) d.program.initial.remaining do
    throw "token payload does not satisfy its action contract"
  return d

theorem compiled {s : Path.Session} {i : Path.Input} {b : Instance} {p : ActionSpec.Program}
    {actions : Actions}
    (ready : Ready s.emission b.contract actions)
    (ok : ActionSpec.compile s i b.spec = .ok p) :
    WellTyped (grammar s.emission.original.ir) b.contract p.actions ∧
    p.initial.stack = [] ∧ p.initial.previous = 0 := by
  simp only [ActionSpec.compile, Instance.spec, ready.compiled, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  case isFalse =>
    contradiction
  split at ok
  case isFalse =>
    contradiction
  split at ok
  case isFalse =>
    contradiction
  split at ok
  · contradiction
  cases ok
  exact ⟨ready.types, rfl, rfl⟩

theorem bindInput_sound {s : Path.Session} {i : Path.Input} {b : Instance}
    {d : ActionResults.Domain} (ok : bindInput s i b = .ok d) :
    ActionResults.prepare s i b.spec = .ok d ∧
    WellTyped (grammar s.emission.original.ir) b.contract d.program.actions ∧
    d.program.initial.stack = [] ∧ d.program.initial.previous = 0 ∧
    Inputs b.contract (Handles.spelled (i.ids s.emission)) d.program.initial.remaining := by
  simp only [bindInput, bind, Except.bind, pure, Except.pure] at ok
  split at ok
  case isFalse =>
    contradiction
  split at ok
  · contradiction
  rename_i actions ready
  split at ok
  · contradiction
  rename_i dom prepared
  split at ok
  case isFalse =>
    contradiction
  rename_i typed
  cases ok
  obtain ⟨types, stack, prev⟩ := compiled (b := b) (prepare_sound ready)
    (ActionResults.prepare_sound prepared).1
  exact ⟨prepared, types, stack, prev, acceptsInput_sound (by simpa using typed)⟩

/-- Once a path has been restored, no missing action, operand or sort
    error can occur in the checked specification. A rejection is possible
    only under an explicit policy. -/
theorem judge_total {s : Path.Session} {i : Path.Input} {b : Instance}
    {d : ActionResults.Domain} {fuel : Nat} {w : Path.Witness} {e : ParseTree.Expansion}
    {body : Trace} (domain : bindInput s i b = .ok d)
    (path : ParseTree.expand s i w fuel = .ok e)
    (restored : SourceTree.derive s i d.trees fuel e.before = .ok body) :
    ∃ start, s.emission.original.starts[i.start]? = some start ∧
      ((∃ x, ActionResults.judge s i d fuel w = .ok (some x) ∧ Has (b.contract.nt start) x.value) ∨
       (ActionResults.judge s i d fuel w = .ok none ∧ b.contract.allowReject = true)) := by
  obtain ⟨_, types, stack, prev, values⟩ := bindInput_sound domain
  obtain ⟨start, tr, entry, post, eq⟩ := (SourceTree.derive_sound restored).tree
  have sameTree : body = tr := by
    exact List.append_cancel_right (List.cons.inj eq).2
  subst tr
  refine ⟨start, entry, ?_⟩
  have safe := allTrees (p := d.program) types post d.program.initial.remaining values
  rw [← stack, ← prev] at safe
  simp only [ActionResults.judge, path, restored, bind, Except.bind, pure, Except.pure]
  cases h : run d.program body d.program.initial with
  | ok x =>
    rw [h] at safe
    exact .inl ⟨x, rfl, safe⟩
  | error err =>
    rw [h] at safe
    cases err with
    | invalid =>
      exact False.elim safe
    | rejected =>
      exact .inr ⟨rfl, safe⟩

/-- Successful binding validates the very same standalone contract. -/
theorem binding {records : Generator.Records} {s : Path.Session} {i : Path.Input}
    {b : Instance} {d : ActionResults.Domain} (loaded : Path.load records i = .ok s)
    (ok : bindInput s i b = .ok d) : verify records b.contract = .ok () := by
  have valid := Path.load_sound loaded
  have checked := valid.checked
  simp only [Generator.validate, valid.parsed] at checked
  simp only [bindInput, bind, Except.bind] at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i plain
  split at ok
  · contradiction
  rename_i acts ready
  simp [verify, valid.parsed, checked, plain, ready, bind, Except.bind, pure, Except.pure]

/-- A successfully restored syntactic answer can disappear from a value
    list only under the explicit rejection policy. -/
theorem select_total {s : Path.Session} {i : Path.Input} {b : Instance}
    {d : ActionResults.Domain} {fuel : Nat} {e : ParseTree.Expansion} {body : Trace}
    {a : Enumeration.Answer}
    (domain : bindInput s i b = .ok d)
    (path : ParseTree.expand s i (a.witness i) fuel = .ok e)
    (restored : SourceTree.derive s i d.trees fuel e.before = .ok body) :
    (∃ claim, ActionResults.select s i d fuel a = some (.answer claim)) ∨
      (ActionResults.select s i d fuel a = none ∧ b.contract.allowReject = true) := by
  obtain ⟨_, _, (⟨x, ok, _⟩ | ⟨ok, policy⟩)⟩ := judge_total domain path restored
  · exact .inl ⟨⟨a.witness i, x⟩, by simp [ActionResults.select, ok]⟩
  · exact .inr ⟨ActionResults.skip_iff.mpr ok, policy⟩

end RustyLR.ActionContract
