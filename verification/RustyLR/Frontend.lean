import RustyLR.FrontendModel
import RustyLR.FrontendData
import RustyLR.Queries
import RustyLR.ParseTree

/-! Grammar files are concrete inputs to the generator's own parser.
    Check each lexer query and observed shift while generating Rust. No
    instrumentation or runtime dependency is needed by the user's parser. -/
namespace RustyLR.Frontend
open Lean DFS Queries

structure Row where
  token : Nat
  column : Nat
  state : Position
  candidate : Option Nat
  probe : Option (Nat × Bool)
  deriving FromJson, ToJson

structure Report where
  version : Nat
  model : String
  initial : Position
  rows : List Row
  recovered : Bool
  deriving FromJson, ToJson

def Report.input (r : Report) : RustyLR.Path.Input :=
  ⟨0, "patterns", r.rows.map (·.token)⟩

-- Only a blocked cell can justify a negative probe. A conflict or a
-- resource limit is inconclusive and rejects the entire report.
def shift (t : Machine) (a : Nat) : Nat → Stack → Option (Option Stack)
  | 0, _ => none
  | fuel + 1, s =>
    match choices t s a with
    | [] => some none
    | [.shift] => some (some (Queries.next t s a .shift))
    | [.reduce i] => shift t a fuel (Queries.next t s a (.reduce i))
    | _ => none

theorem shift_iff {t : Machine} {a n : Nat} {s : Stack} {result : Option Stack}
    (ok : shift t a n s = some result) (u : Stack) :
    result = some u ↔ Takes t s a u := by
  induction n generalizing s with
  | zero =>
    contradiction
  | succ n ih =>
    rw [shift] at ok
    split at ok
    all_goals try contradiction
    · rename_i blocked
      cases ok
      constructor
      · intro e
        contradiction
      · intro p
        cases p
        all_goals simp_all
    · rename_i ready
      cases ok
      constructor
      · rintro ⟨⟩
        exact .shift (by simp [ready])
      · intro p
        cases p with
        | shift =>
          rfl
        | reduce step _ =>
          simp [ready] at step
    · rename_i i forced
      rw [ih ok]
      constructor
      · exact fun p => .reduce (by simp [forced]) p
      · intro p
        cases p with
        | shift step =>
          simp [forced] at step
        | reduce step tail =>
          simp [forced] at step
          subst_vars
          exact tail

def classify (c : Classifier.Evidence) (token : Nat) : Nat :=
  Classifier.custom c (· == token)

-- Per-lookahead budget. It is never used as evidence of a negative answer.
private def limit := 1000000

def probe (t : Machine) (c : Classifier.Evidence) (other : Nat) (s : Stack) :
    Option (Nat × Bool) → Bool
  | none => true
  | some (k, answer) =>
    k ≤ other && (shift t (classify c k) limit s).any (fun r => r.isSome == answer)

def Reliable (t : Machine) (c : Classifier.Evidence) (other : Nat) (s : Stack)
    (p : Option (Nat × Bool)) : Prop :=
  ∀ k b, p = some (k, b) → k ≤ other ∧ (b = true ↔ ∃ u, Takes t s (classify c k) u)

theorem probe_sound {t : Machine} {c : Classifier.Evidence} {other : Nat} {s : Stack}
    {p : Option (Nat × Bool)} (ok : probe t c other s p = true) :
    Reliable t c other s p := by
  rintro k b rfl
  simp only [probe, Bool.and_eq_true, decide_eq_true_eq] at ok
  refine ⟨ok.1, ?_⟩
  have yes := ok.2
  cases h : shift t (classify c k) limit s
  all_goals simp [h] at yes
  subst b
  simp only [← shift_iff h, Option.isSome_iff_exists]

def top (s : Stack) (q : Position) := s.head? == some q

-- Original pattern numbers in parser.rustylr, before the terminal
-- quotient. GrammarInput's declaration-order test pins this vocabulary.
-- An unsplit bracket group has no pattern and uses the fallback (44).
def fallback : Nat → Option Nat
  | 21 => some 24   -- ParenGroup → LParen
  | 23 => some 22   -- Bounds → BraceGroup
  | 44 => some 26   -- BracketGroup → LBracket
  | k => if 28 ≤ k && k < 44 then some 0 else none  -- keyword → Ident

def Row.decision (r : Row) : Bool :=
  match r.candidate, r.probe with
  | none, none =>
    -- Ident and BraceGroup also arise directly. Opening delimiters,
    -- compound parentheses, bounds and keywords always require a query.
    r.token ≤ 20 || [22, 25, 27, 44].contains r.token
  | some k, some (q, b) =>
    q == k && (fallback k).any fun alt => r.token == (if b then k else alt)
  | _, _ => false

def Row.consistent (r : Row) (c : Classifier.Evidence) : Bool :=
  r.column == classify c r.token && r.decision

def walk (t : Machine) (c : Classifier.Evidence) (other eof : Nat) :
    List Row → Stack → Bool
  | [], s => match shift t eof limit s with
    | some (some _) => true
    | _ => false
  | r :: rs, s =>
    r.token ≤ other && r.consistent c && probe t c other s r.probe &&
      match shift t (classify c r.token) limit s with
      | some (some u) => top u r.state && walk t c other eof rs u
      | _ => false

inductive Observed (t : Machine) (c : Classifier.Evidence) (other eof : Nat) :
    List Row → Stack → Prop
  | endOfInput {s u : Stack} : Takes t s eof u → Observed t c other eof [] s
  | step {s u : Stack} {r : Row} {rs : List Row} :
      r.token ≤ other → r.consistent c = true → Reliable t c other s r.probe →
      Takes t s (classify c r.token) u → u.head? = some r.state →
      Observed t c other eof rs u → Observed t c other eof (r :: rs) s

theorem walk_sound {t : Machine} {c : Classifier.Evidence} {other eof : Nat} {rs : List Row}
    {s : Stack} (ok : walk t c other eof rs s = true) :
    Observed t c other eof rs s := by
  induction rs generalizing s with
  | nil =>
    rw [walk] at ok
    split at ok
    all_goals try contradiction
    rename_i u h
    exact .endOfInput ((shift_iff h u).mp rfl)
  | cons r rs ih =>
    rw [walk] at ok
    split at ok
    all_goals simp only [Bool.and_eq_true, decide_eq_true_eq] at ok
    · rename_i u h
      exact .step ok.1.1.1 ok.1.1.2 (probe_sound ok.1.2) ((shift_iff h u).mp rfl)
        (eq_of_beq ok.2.1) (ih ok.2.2)
    · exact False.elim (by simp at ok)

theorem Observed.reads {t : Machine} {c : Classifier.Evidence} {other eof : Nat}
    {rs : List Row} {s : Stack} (ok : Observed t c other eof rs s) :
    ∃ u, Reads t s (rs.map (fun r => classify c r.token) ++ [eof]) u := by
  induction ok with
  | endOfInput p =>
    exact ⟨_, .cons p (.nil _)⟩
  | step _ _ _ p _ _ ih =>
    obtain ⟨u, h⟩ := ih
    exact ⟨u, .cons p h⟩

def Model.check (m : Model) (r : Report) : Bool :=
  let t := m.table.indexed
  (r.version == 1 && !r.recovered) && r.model == m.stamp &&
    match shift t (m.terminals + 2) limit [(0, 0)] with
    | some (some s) => top s r.initial && walk t m.classifier m.other (m.terminals + 1) r.rows s
    | _ => false

def Certified (s : RustyLR.Path.Session) (r : Report) : Prop :=
  r.version = 1 ∧ r.recovered = false ∧
    ∃ u, Takes s.table.machine [(0, 0)] (s.emission.payload.source.terminals + 2) u ∧
      u.head? = some r.initial ∧
      Observed s.table.machine s.emission.classifier s.emission.declared.otherToken
        (s.emission.payload.source.terminals + 1) r.rows u

theorem report_sound {m : Model} {s : Path.Session} {records : Generator.Records} {r : Report}
    {i : Path.Input}
    (loaded : RustyLR.Path.load records i = .ok s)
    (same : m.matchesSession s = true) (ok : m.check r = true) : Certified s r := by
  have machine := table_eq loaded same
  simp only [Model.matchesSession, Bool.and_eq_true, beq_iff_eq] at same
  obtain ⟨⟨⟨⟨⟨terms, other⟩, classifier⟩, _⟩, _⟩, _⟩ := same
  simp only [Model.check, machine, terms, other, classifier, Bool.and_eq_true,
    beq_iff_eq, Bool.not_eq_true'] at ok
  obtain ⟨⟨⟨ver, normal⟩, _⟩, first⟩ := ok
  split at first
  all_goals try contradiction
  rename_i u edge
  obtain ⟨state, rest⟩ := Bool.and_eq_true_iff.mp first
  exact ⟨ver, normal, u, (shift_iff edge u).mp rfl, eq_of_beq state, walk_sound rest⟩

-- The bootstrap premise only needs an empty input. In particular it
-- cannot assume that the user-supplied stream already parses.
def empty : RustyLR.Path.Input := ⟨0, "patterns", []⟩

theorem loaded_input {s : Path.Session} {records : Generator.Records} {r : Report}
    (loaded : RustyLR.Path.load records empty = .ok s)
    (ok : Certified s r) : RustyLR.Path.load records r.input = .ok s := by
  obtain ⟨_, _, u, start, state, walked⟩ := ok
  clear start state
  have bound : ∀ row ∈ r.rows, row.token ≤ s.emission.declared.otherToken := by
    generalize r.rows = rows at walked ⊢
    induction walked with
    | endOfInput =>
      simp
    | step lt _ _ _ _ _ ih =>
      exact List.forall_mem_cons.mpr ⟨lt, ih⟩
  have allowed := (RustyLR.Path.load_sound loaded).allowed
  simp only [RustyLR.Path.Input.allowed, empty, Bool.and_eq_true] at allowed
  have custom : Classifier.literal s.emission.grammar = false := by
    have tok := allowed.1.1
    unfold Classifier.literal at tok ⊢
    split at tok
    · have eq : "patterns" = s.emission.grammar.tokenType := by
        exact eq_of_beq tok
      rw [← eq]
      decide
    · simp_all
  have good : r.input.allowed s.emission = true := by
    simp [RustyLR.Path.Input.allowed, Report.input, custom, RustyLR.Path.Input.letters,
      Classifier.Input.legal]
    exact ⟨bound, allowed.2⟩
  unfold RustyLR.Path.load at loaded ⊢
  split at loaded
  · contradiction
  split at loaded
  · contradiction
  split at loaded
  case isFalse =>
    contradiction
  cases loaded
  simp_all

theorem recognition {m : Model} {s : Path.Session} {records : Generator.Records} {r : Report}
    (loaded : RustyLR.Path.load records empty = .ok s)
    (same : m.matchesSession s = true) (ok : m.check r = true) :
    Generator.validate records = .ok () ∧ Certified s r ∧
      Recognition.WordAt s.emission.original 0 (r.input.ids s.emission) := by
  have result := report_sound loaded same ok
  have valid := RustyLR.Path.load_sound (loaded_input loaded result)
  refine ⟨valid.checked, result, valid.recognized ?_⟩
  have table : s.emission.checkedTable = .ok s.table := by
    unfold RustyLR.Path.load at loaded
    split at loaded
    · contradiction
    split at loaded
    · contradiction
    split at loaded
    case isFalse =>
      contradiction
    cases loaded
    assumption
  obtain ⟨rank, checked⟩ := Generator.Emission.checkedTable_ranked table
  let engine : Engine := ⟨s.table, rank⟩
  obtain ⟨_, _, _, start, _, rest⟩ := result
  obtain ⟨u, read⟩ := rest.reads
  apply (Engine.succeeds (e := engine) (s := [(0, 0)]) checked .root _ []).mpr
  refine ⟨u, Reads.cons start ?_⟩
  simpa [Report.input, RustyLR.Path.Input.letters, classify, Classifier.Input.classOf,
    Engine.control, engine, Function.comp_def] using read

def current : Except String Model := do
  Generator.decode (← Json.parse pinned)

def verify (m : Model) (r : Report) : Except String Unit :=
  if r.model != m.stamp then .error "grammar parser version mismatch. Install a matching generator and verifier."
  else if m.check r then .ok ()
  else .error "grammar parser did not follow the checked token, query and state sequence"

structure Bootstrap where
  report : Report
  witness : RustyLR.Path.Witness
  moves : List Nat
  deriving FromJson, ToJson

-- The bootstrap runner also captures every concrete reduction. Zero
-- denotes a shift, including the virtual start and final EOF here.
def bootstrap (m : Model) (cert : Generator.Records) (b : Bootstrap) : Except String Unit :=
  match RustyLR.Path.load cert empty with
  | .error e => .error e
  | .ok s =>
    if m.matchesSession s && m.check b.report && b.witness.slots.isEmpty then
      match RustyLR.Path.check s b.report.input b.witness (b.moves.length + 1) with
      | .error e => .error e
      | .ok log =>
        if log.map ParseTree.encode == b.moves then .ok ()
        else .error "shift/reduction trace mismatch"
    else .error "wrong grammar parser model, lexer decisions or choices"

theorem bootstrap_sound {m : Model} {cert : Generator.Records} {b : Bootstrap}
    (ok : bootstrap m cert b = .ok ()) :
    Generator.validate cert = .ok () ∧
    ∃ (s : RustyLR.Path.Session) (tr : Trace),
      RustyLR.Path.load cert b.report.input = .ok s ∧ m.matchesSession s = true ∧
      Certified s b.report ∧ b.witness.version = 1 ∧ b.witness.start = 0 ∧
      b.witness.slots = [] ∧ tr.map ParseTree.encode = b.moves ∧
      RustyLR.Path.Occurrence s.table.machine (b.report.input.root s.emission) [] tr ∧
      Recognition.WordAt s.emission.original 0 (b.report.input.ids s.emission) := by
  -- Trace replay is meaningful only for the session selected by the report.
  unfold bootstrap at ok
  split at ok
  · contradiction
  rename_i s loaded
  split at ok
  case isFalse =>
    contradiction
  rename_i matched
  split at ok
  · contradiction
  rename_i tr replayed
  split at ok
  case isFalse =>
    contradiction
  rename_i trace_eq

  -- The empty slot list pins down the parser path for this input.
  simp only [Bool.and_eq_true, List.isEmpty_iff] at matched
  obtain ⟨⟨same, checked⟩, single⟩ := matched
  have observed := report_sound loaded same checked
  have valid := loaded_input loaded observed
  obtain ⟨accepted, ver, start, path, word⟩ := RustyLR.Path.check_sound valid replayed
  rw [single] at path
  exact ⟨accepted, s, tr, valid, same, observed, ver, start, single,
    eq_of_beq trace_eq, path, word⟩

end RustyLR.Frontend
