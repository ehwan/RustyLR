import RustyLR.Path

/-! Consumer-chosen, total value semantics over original production
    occurrences. The verifier has no access to Rust callbacks. -/
namespace RustyLR.ActionSpec
open Lean DFS Path

inductive Value where
  | unit
  | integer (n : Int)
  | node (tag : String) (left right : Value)
  deriving FromJson, ToJson, DecidableEq, Repr

structure Span where
  start : Nat
  stop : Nat
  deriving FromJson, ToJson, DecidableEq, Repr

structure Frame where
  value : Value
  span : Span
  /-- Shifted zero-width tokens participate. Empty subtrees do not. -/
  occupied : Bool
  deriving FromJson, ToJson, DecidableEq, Repr

inductive Expr where
  | lit (n : Int)
  | unit
  | child (index : Nat)
  | start
  | stop
  | childStart (index : Nat)
  | childStop (index : Nat)
  | eof
  | node (tag : String) (left right : Expr)
  | add (left right : Expr)
  | sub (left right : Expr)
  | mul (left right : Expr)
  | ifEq (left right yes no : Expr)
  | reject
  deriving FromJson, ToJson, Repr

structure Rule where
  id : Nat
  expr : Expr
  deriving FromJson, ToJson, Repr

structure Spec where
  version : Nat
  rules : List Rule
  spans : List Span
  eof : Nat
  payloads : List Value
  deriving FromJson, ToJson, Repr

inductive Fault where
  | invalid (message : String)
  | rejected
  deriving DecidableEq, Repr

abbrev Eval := Except Fault

structure Args where
  children : Array Frame
  span : Span
  eof : Nat

def Args.get (args : Args) (i : Nat) : Eval Frame :=
  match args.children[i]? with
  | some x => .ok x
  | none => .error (.invalid "invalid child index")

def number : Value → Eval Int
  | .integer n => .ok n
  | _ => .error (.invalid "expected an integer")

/-- Structural recursion, exact mathematical integers and lazy branches.
    Only an explicit reject can prune a syntactic success. -/
def eval (a : Args) : Expr → Eval Value
  | .lit n => .ok (.integer n)
  | .unit => .ok .unit
  | .child i => do return (← a.get i).value
  | .start => .ok (.integer a.span.start)
  | .stop => .ok (.integer a.span.stop)
  | .childStart i => do return .integer (← a.get i).span.start
  | .childStop i => do return .integer (← a.get i).span.stop
  | .eof => .ok (.integer a.eof)
  | .node tag l r => do return .node tag (← eval a l) (← eval a r)
  | .add l r => do return .integer ((← number (← eval a l)) + (← number (← eval a r)))
  | .sub l r => do return .integer ((← number (← eval a l)) - (← number (← eval a r)))
  | .mul l r => do return .integer ((← number (← eval a l)) * (← number (← eval a r)))
  | .ifEq l r yes no => do
    if (← eval a l) = (← eval a r) then eval a yes else eval a no
  | .reject => .error .rejected

def Expr.valid (arity : Nat) : Expr → Bool
  | .child i | .childStart i | .childStop i => i < arity
  | .node _ a b | .add a b | .sub a b | .mul a b => valid arity a && valid arity b
  | .ifEq a b y n => valid arity a && valid arity b && valid arity y && valid arity n
  | _ => true

structure State where
  stack : List Frame
  remaining : List Frame
  previous : Nat
  deriving DecidableEq, Repr

structure Program where
  actions : Array (Option (Nat × Expr))
  eof : Nat
  initial : State

abbrev Actions := Array (Option (Nat × Expr))

/-- The static contract and the per-input evaluator use the same action slots. -/
def compileRules (g : Language.Grammar) (rules : List Rule) : Except String Actions := do
  let rs := Language.catalog g
  let mut actions := Array.replicate rs.size none
  for r in rules do
    let some (_, rhs) := rs[r.id]? | throw "unknown original production"
    unless r.expr.valid rhs.length do throw "unknown production child"
    if actions[r.id]?.join.isSome then throw "duplicate action definition"
    actions := actions.set! r.id (some (rhs.length, r.expr))
  return actions

def payloads (i : Input) (spec : Spec) :=
  if i.kind == "patterns" then spec.payloads
  else i.tokens.map fun n => Value.integer (Int.ofNat n)

def checkSpans (spec : Spec) : Except String Unit := do
  let mut previous := 0
  for span in spec.spans do
    unless previous ≤ span.start && span.start ≤ span.stop do throw "invalid token span"
    previous := span.stop
  unless previous ≤ spec.eof do throw "EOF precedes the end of a token"

def compile (s : Session) (i : Input) (spec : Spec) : Except String Program := do
  unless spec.version == 1 do throw "wrong action specification version"
  unless i.kind == "patterns" || spec.payloads.isEmpty do throw "payloads require custom tokens"
  let values := payloads i spec
  unless values.length == i.tokens.length && spec.spans.length == i.tokens.length do
    throw "expected one value and span per token"
  checkSpans spec
  let input := values.zipWith (fun value span => Frame.mk value span true) spec.spans
  let actions ← compileRules (Language.grammar s.emission.original.ir) spec.rules
  return ⟨actions, spec.eof, ⟨[], input, 0⟩⟩

def argsFor (eof previous : Nat) (children : List Frame) : Args × Bool :=
  let live := children.filter (·.occupied)
  let span := match live.head?, live.getLast? with
    | some a, some b => Span.mk a.span.start b.span.stop
    | _, _ => ⟨previous, previous⟩
  (⟨children.toArray, span, eof⟩, !live.isEmpty)

def reduce (p : Program) (s : State) (id : Nat) : Eval State := do
  let some (n, action) := p.actions[id]?.join | throw (.invalid s!"missing action for production {id}")
  let (kids, rest) := s.stack.splitAt n
  unless kids.length == n do throw (.invalid "missing operands")
  let (args, occupied) := argsFor p.eof s.previous kids.reverse
  let result ← eval args action
  return {s with stack := ⟨result, args.span, occupied⟩ :: rest}

def step (p : Program) (s : State) : Move → Eval State
  | .reduce id => reduce p s id
  | .shift =>
    match s.remaining with
    | [] => .error (.invalid "shift past end of input")
    | x :: xs => .ok ⟨x :: s.stack, xs, x.span.stop⟩

def run (p : Program) : Trace → State → Eval Frame
  | [], s =>
    match s.stack, s.remaining with
    | [x], [] => .ok x
    | _, _ => .error (.invalid "incomplete result stack or input")
  | m :: ms, s =>
    match step p s m with
    | .error e => .error e
    | .ok d => run p ms d

inductive Steps (p : Program) : State → Trace → State → Prop
  | nil {s : State} : Steps p s [] s
  | cons {s : State} {m : Move} {d : State} {ms : Trace} {u : State} :
      step p s m = .ok d → Steps p d ms u → Steps p s (m :: ms) u

/-- A value check must consume every token, perform every reduction in
    postorder and finish with exactly one frame. -/
theorem run_ok {p : Program} {tr : Trace} {s : State} {x : Frame} (ok : run p tr s = .ok x) :
    ∃ pos, Steps p s tr ⟨[x], [], pos⟩ := by
  induction tr generalizing s with
  | nil =>
    cases s with
    | mk stack remaining pos =>
      rw [run] at ok
      split at ok
      all_goals try contradiction
      rename_i left right
      simp only at left right
      subst stack remaining
      cases ok
      exact ⟨pos, .nil⟩
  | cons m tr ih =>
    rw [run] at ok
    split at ok
    · contradiction
    rename_i d edge
    obtain ⟨pos, h⟩ := ih ok
    exact ⟨pos, .cons edge h⟩

/-- The only semantic skip has a successful prefix ending immediately
    before a rejecting reduction. A malformed program is never a skip. -/
theorem run_rejected {p : Program} {tr : Trace} {s : State} (ok : run p tr s = .error .rejected) :
    ∃ pre id post d, tr = pre ++ .reduce id :: post ∧
      Steps p s pre d ∧ reduce p d id = .error .rejected := by
  induction tr generalizing s with
  | nil =>
    rw [run] at ok
    split at ok
    all_goals simp at ok
  | cons m tr ih =>
    rw [run] at ok
    split at ok
    · rename_i e edge
      cases ok
      cases m with
      | shift =>
        cases h : s.remaining
        all_goals simp [step, h] at edge
      | reduce id =>
        exact ⟨[], id, tr, s, rfl, .nil, edge⟩
    · rename_i d edge
      obtain ⟨pre, id, post, last, rfl, steps, reject⟩ := ih ok
      exact ⟨m :: pre, id, post, last, rfl, .cons edge steps, reject⟩

end RustyLR.ActionSpec
