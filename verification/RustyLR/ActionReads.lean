import RustyLR.Grammar

/-! Which children may an action read?

Project the named and positional reads onto value slots. For simple
expressions and local bindings disjoint from grammar names, recover the
reads independently from the serialized Rust tokens. Positions never demand
a semantic value. Generated actions carry operand indices in their constructors. -/

namespace RustyLR.ActionReads

open GrammarEvidence

private def raw (name : String) : String :=
  (name.dropPrefix "r#").toString

def usesValue (p : Production) (reads : String → Bool) (i : Nat) : Bool :=
  reads s!"__rustylr_data_{i}" || (p.rhs[i]?.bind Item.binding).any reads

def slots (p : Production) (reads : String → Bool) : List Nat :=
  (List.range p.rhs.size).filter (usesValue p reads)

def bindings (p : Production) : List String :=
  "__rustylr_location0" :: (List.range p.rhs.size).flatMap fun i =>
    s!"__rustylr_data_{i}" :: s!"__rustylr_location_{i}" ::
      match p.rhs[i]?.bind Item.binding with
      | none => []
      | some n => [n, "__rustylr_location_" ++ raw n]

structure Observations where
  names : List String := []
  required : Bool := false
  deriving Inhabited

def Observations.reads (obs : Observations) (name : String) : Bool :=
  obs.names.contains (raw name)

-- TokenStream separates words with spaces. Split grouping punctuation
-- as well. Leave all other punctuation intact so that e.g. a range or a
-- qualified path cannot masquerade as field selection or a variable.
private def words (body : String) : List String :=
  let spaced := ["(", ")", "[", "]", ","].foldl
    (fun s c => s.replace c (" " ++ c ++ " ")) body
  (spaced.splitOn " ").filter (!·.isEmpty)

private def reserved (word : String) : Bool :=
  ["_", "let", "if", "else", "match", "while", "for", "loop", "in",
   "as", "return", "break", "continue", "yield", "move", "async", "await",
   "const", "fn", "impl", "unsafe", "static", "ref", "mut"].contains word

-- Prefixes preceding the first Rust string are outside its contents.
-- Do not search inside a literal for a question mark or a keyword.
-- This lower bound remains useful when names are hidden by binders or a
-- macro. Ignore the never type and the ! of != when checking macro calls.
def mustRun (action : String) : Bool := Id.run do
  let _ :: head :: _ := action.splitOn "\"" | return false
  let tokens := words ((head.dropPrefix "{").dropSuffix "}").toString
  let mut previous := ""
  for word in tokens do
    if ["?", "return", "break", "continue", "loop", "match", "if", "while", "yield"].contains word then
      return true
    if word == "!" && previous != "as" &&
        previous.toList.getLast?.any (fun c => c.isAlphanum || c == '_') then
      return true
    previous := word
  return false

private def record (result : Observations) (pending : Option String) : Observations :=
  match pending with
  | none => result
  | some name =>
    let special := name == "__rustylr_location0" || name == "allocator"
    { names := name :: result.names, required := result.required || special }

private def expression (prior : Observations) (tokens : List String) : Option Observations := do
  -- Long chains can force the Rust visitor to retain all identifiers.
  guard (tokens.length ≤ 128)
  let mut result := prior
  let mut pending := none
  let mut field := false
  let mut operand := false
  for word in tokens do
    -- A path segment followed by :: is not a local, even when the first
    -- segment has the same spelling as a binding. Delay recording it.
    if word == "::" then
      pending := none
      field := true
      operand := false
      continue
    result := record result pending
    pending := none
    if word == "as" then
      guard operand
      field := true
      operand := false
    else if word == "." then
      guard operand
      field := true
      operand := false
      result := {result with required := true}
    else if ["(", "[", ")", "]", ","].contains word then
      guard (!field)
      -- Opening after an operand is a call or an index operation.
      if operand && (word == "(" || word == "[") then
        result := {result with required := true}
      operand := word == ")" || word == "]"
    else if ["?", "+", "-", "*", "/", "%"].contains word then
      guard (!field)
      result := {result with required := true}
      operand := word == "?"
    else
      if (word.length == 3 && word.startsWith "'" && word.endsWith "'") ||
          (word.length == 4 && word.startsWith "b'" && word.endsWith "'") then
        guard (!field)
        operand := true
        continue
      let name := raw word
      guard (!name.isEmpty && name.toList.all (fun c => c.isAlphanum || c == '_'))
      guard (!reserved word)
      if !field && !name.toList.head?.any Char.isDigit && word != "true" && word != "false" then
        pending := some name
      operand := true
      field := false
  guard (!field)
  return record result pending

-- A simple let does not affect any grammar read when its name is fresh.
-- A spelling collision needs Rust hygiene information absent from v4.
private def observeText (bound : List String) (action : String) : Option Observations := do
  let [_, body, _] := action.splitOn "\"" | none
  guard (body.startsWith "{" && body.endsWith "}")
  let parts := ((body.drop 1).dropEnd 1).toString.splitOn ";"
  let mut result : Observations := {}
  for part in parts.dropLast do
    let "let" :: name :: "=" :: value := words part | none
    let id := raw name
    guard (!reserved name && !id.isEmpty && id.toList.all (fun c => c.isAlphanum || c == '_'))
    guard (id != "allocator" && !bound.any (fun candidate => raw candidate == id))
    result ← expression result value
  expression result (words (← parts.getLast?))

/-- Recover reads for an unescaped fragment of the v4 action record.
    Unknown syntax leaves the free-name analysis to Rust. A successful
    scan does not establish totality. -/
def observe (p : Production) : Option Observations :=
  observeText (bindings p) p.action

#guard (observeText [] "custom:(Some(0), \"{ Expr :: Add (x , y) }\", false)").any
  (fun obs => obs.reads "x" && obs.reads "y" && !obs.reads "Expr" && !obs.reads "Add")
#guard (observeText [] "custom:(None, \"{ (r#word , xs . len () as u64) }\", false)").any
  (fun obs => obs.reads "word" && obs.reads "xs" && !obs.reads "len" && !obs.reads "u64")
#guard (observeText ["xs"] "custom:(None, \"{ let n = xs . len () ; n }\", false)").any
  (fun obs => obs.reads "xs" && obs.required)
#guard (observeText ["r#x"] "custom:(None, \"{ let x = 0 ; x }\", true)").isNone
#guard mustRun "custom:(None, \"{ let y = check (x) ? ; y }\", false)"
#guard mustRun "custom:(None, \"{ user_macro ! (x) }\", false)"
#guard !mustRun "custom:(None, \"{ \\\"? return if !\\\" }\", true)"

private def agrees (p : Production) (obs : Observations) : Bool :=
  p.inputs.toList == slots p obs.reads &&
    (bindings p).all (fun n => p.reads.contains n == obs.reads n) &&
    (!obs.required || p.required)

-- The trailing bit is permission to skip the action. Check that it is
-- the inverse of the required flag, including for opaque bodies.
def custom (p : Production) : Bool :=
  p.inputs.toList == slots p p.reads.contains &&
    p.reads.all (bindings p).contains &&
    (!mustRun p.action || p.required) &&
    p.action.endsWith (if p.required then "\", false)" else "\", true)") &&
    (observe p).all (agrees p)

private def generated (p : Production) : Bool :=
  let inputs := p.inputs.toList
  if p.required || !p.reads.isEmpty then false
  else if ["None", "VecEmpty", "OptionNone"].contains p.action then inputs.isEmpty
  else if ["VecCollect", "VecConcat"].contains p.action then inputs == List.range p.rhs.size
  -- A generated tuple takes at least two values in source order.
  -- A user tuple that rearranges or repeats a value is a custom action.
  else if p.action.startsWith "Tuple(" then
    inputs.length ≥ 2 && (inputs.zip inputs.tail).all (fun (i, j) => i < j) &&
      p.action == s!"Tuple({inputs})"
  else match inputs with
    | [i] => [s!"Identity({i})", s!"VecInit({i})", s!"OptionSome({i})"].contains p.action
    | [i, j] => i != j &&
        p.action == ("VecPush { vec_idx: " ++ toString i ++ ", elem_idx: " ++ toString j ++ " }")
    | _ => false

def check (p : Production) : Bool :=
  p.inputs.all (· < p.rhs.size) &&
    if p.action.startsWith "custom:" then custom p else generated p

section

variable {p : Production} (checked : check p = true) (user : p.action.startsWith "custom:" = true)

include checked user

-- Unpack the executable check once. Only the last fact relies on the
-- restricted token scan, so the other two also apply to opaque actions.
private theorem custom_facts :
    p.inputs.toList = slots p p.reads.contains ∧
    (mustRun p.action = true → p.required = true) ∧
    (observe p).all (agrees p) = true := by
  simp only [check, user, ite_true, custom, Bool.and_eq_true, beq_iff_eq, and_assoc] at checked
  obtain ⟨_, inputs_eq, _, execution, _, observed⟩ := checked
  refine ⟨inputs_eq, ?_, observed⟩
  intro evidence
  simpa [evidence] using execution

/-- The reported read set determines the exact list of consumed values,
    even when the action body is opaque. -/
theorem input_iff (i : Nat) :
    i ∈ p.inputs ↔ i < p.rhs.size ∧ usesValue p p.reads.contains i = true := by
  obtain ⟨inputs_eq, _⟩ := custom_facts checked user
  rw [Array.mem_def, inputs_eq]
  simp [slots]

theorem required_of_mustRun (evidence : mustRun p.action = true) : p.required = true := by
  obtain ⟨_, execution, _⟩ := custom_facts checked user
  exact execution evidence

variable {obs : Observations} (seen : observe p = some obs)

include seen

private theorem observed_facts :
    p.inputs.toList = slots p obs.reads ∧
    (bindings p).all (fun n => p.reads.contains n == obs.reads n) = true ∧
    (obs.required = true → p.required = true) := by
  obtain ⟨_, _, observed⟩ := custom_facts checked user
  simp only [seen, Option.all_some, agrees, Bool.and_eq_true, beq_iff_eq, and_assoc] at observed
  obtain ⟨inputs_eq, names, execution⟩ := observed
  refine ⟨inputs_eq, names, ?_⟩
  intro required
  simpa [required] using execution

/-- For a recognized action the slot characterization needs no premise
    about the names reported by the Rust visitor. -/
theorem observed_inputs (i : Nat) :
    i ∈ p.inputs ↔ i < p.rhs.size ∧ usesValue p obs.reads i = true := by
  obtain ⟨inputs_eq, _⟩ := observed_facts checked user seen
  rw [Array.mem_def, inputs_eq]
  simp [slots]

theorem observed_reads {name : String} (bound : name ∈ bindings p) :
    name ∈ p.reads ↔ obs.reads name = true := by
  obtain ⟨_, names, _⟩ := observed_facts checked user seen
  have read_eq := List.all_eq_true.mp names name bound
  simpa using congrArg (· = true) (beq_iff_eq.mp read_eq)

theorem required_of_observed (required : obs.required = true) : p.required = true := by
  obtain ⟨_, _, execution⟩ := observed_facts checked user seen
  exact execution required

end

def Valid (g : Snapshot) : Prop :=
  ∀ n ∈ g.nts, ∀ p ∈ n.rules, check p = true

def verify (g : Snapshot) : Except String Unit :=
  if g.nts.all (fun n => n.rules.all check) then .ok ()
  else .error "inconsistent action reads, input slots or execution requirement"

theorem verify_sound {g : Snapshot} (ok : verify g = .ok ()) : Valid g := by
  unfold verify at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i all_checked
  simpa only [Valid, Array.all_eq_true_iff_forall_mem] using all_checked

end RustyLR.ActionReads
