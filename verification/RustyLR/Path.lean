import RustyLR.Generator

/-! Evidence for individual accepting occurrences on the same decoded table as
    generator verification. A path contains a slot only at a competing cell.
    Even identical moves in two different slots are separate occurrences. -/
namespace RustyLR.Path
open Lean DFS Generator

structure Input where
  start : Nat
  kind : String
  tokens : List Nat
  deriving FromJson, ToJson

structure Witness where
  version : Nat
  start : Nat
  slots : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

/-- For custom tokens the consumer can check only the pattern that won,
    with the fallback numbered immediately after the last declaration. -/
def Input.letters (i : Input) : List Classifier.Input :=
  if i.kind == "patterns" then i.tokens.map fun n => .matchesPatterns (· == n)
  else i.tokens.map .code

def Input.allowed (i : Input) (a : Emission) : Bool :=
  let g := a.grammar
  (if Classifier.literal g then i.kind == g.tokenType
   else i.kind == "patterns" && i.tokens.all (· ≤ a.declared.otherToken)) &&
  i.letters.all (Classifier.Input.legal g) && i.start < a.original.starts.size

def Input.ids (i : Input) (a : Emission) :=
  i.letters.map (Classifier.Input.id a.classifier a.declared.otherToken)

def Input.root (i : Input) (a : Emission) : Config :=
  let s := a.payload.source
  ⟨[(0, 0)], (s.terminals + 2 + i.start) ::
    (i.letters.map (Classifier.Input.classOf a.classifier) ++ [s.terminals + 1]), []⟩

structure Session where
  emission : Emission
  table : Table

def load (records : Records) (i : Input) : Except String Session :=
  match validatedPayload records with
  | .error e => .error e
  | .ok a =>
    match a.checkedTable with
    | .error e => .error e
    | .ok t => if i.allowed a then .ok ⟨a, t⟩ else .error "invalid start, token kind or input symbol"

structure Valid (records : Records) (i : Input) (s : Session) : Prop where
  checked : validate records = .ok ()
  parsed : validatedPayload records = .ok s.emission
  allowed : i.allowed s.emission = true
  decoded : ∃ m rows, Encoding.logical s.emission.payload = .ok m ∧
    decodeProgram s.emission.payload m = .ok rows ∧ s.table = table s.emission.payload.source rows
  word : Handles.ValidTokens s.emission.original (i.ids s.emission)
  root : i.root s.emission =
    Handles.framed s.emission.grammar s.emission.payload.source i.start (i.ids s.emission)
  complete : ∃ n, covered s.table.machine n (i.root s.emission) = true
  recognized : Succeeds s.table.machine (i.root s.emission) →
    Recognition.WordAt s.emission.original i.start (i.ids s.emission)

theorem load_sound {records : Records} {i : Input} {s : Session} (ok : load records i = .ok s) :
    Valid records i s := by
  unfold load at ok
  split at ok
  · contradiction
  rename_i a parsed
  split at ok
  · contradiction
  rename_i t checked
  split at ok
  case isFalse =>
    contradiction
  rename_i allowed
  cases ok
  obtain ⟨accepted, decoded⟩ := Emission.checkedTable_sound checked
  have v : validate records = .ok () := by
    simp [validate, parsed, accepted]
  obtain ⟨b, hb, linked, _, _, _, _, _, _, _, _, _, recognition, _, _, _, _, cls, _⟩ := validate_sound v
  rw [parsed] at hb
  cases hb
  have eligible := allowed
  simp only [Input.allowed, Bool.and_eq_true, List.all_eq_true, decide_eq_true_eq] at eligible
  obtain ⟨⟨_, legal⟩, start⟩ := eligible
  obtain ⟨ids, classes⟩ := cls.word legal
  have word : Handles.ValidTokens a.original (i.ids a) := by
    obtain ⟨_, _, _, _, _, _, _, _, _, _, size⟩ := linked
    exact fun j hj => by
        rw [size]
        exact ids j hj
  have root : i.root a = Handles.framed a.grammar a.payload.source i.start (i.ids a) := by
    simp only [Input.root, Input.ids, Handles.framed, classes]
  obtain ⟨r, ranked⟩ := Emission.checkedTable_ranked checked
  refine ⟨v, parsed, allowed, decoded, word, root, Ranking.complete ranked _ .root, ?_⟩
  obtain ⟨m, rows, _, hm, hr, _, all⟩ := recognition
  obtain ⟨m', rows', hm', hr', rfl⟩ := decoded
  rw [hm] at hm'
  cases hm'
  rw [hr] at hr'
  cases hr'
  change Succeeds (machine a.payload.source rows) (i.root a) → _
  rw [root]
  exact (all i.start (i.ids a) start word).2.2.2.2.2.1

/-- The index is into the full ordered cell, before any preview pruning. -/
def pick (ms : List Move) (slots : List Nat) : Option (Move × List Nat) :=
  match ms, slots with
  | [], _ => none
  | [m], js => some (m, js)
  | _ :: _ :: _, [] => none
  | _ :: _ :: _, i :: js => ms[i]?.map (fun m => (m, js))

theorem pick_mem {ms : List Move} {slots : List Nat} {m : Move} {rest : List Nat}
    (ok : pick ms slots = some (m, rest)) :
    m ∈ ms := by
  unfold pick at ok
  split at ok
  · contradiction
  · simp at ok
    simp [ok.1]
  · contradiction
  · obtain ⟨_, ha, eq⟩ := Option.map_eq_some_iff.mp ok
    cases eq
    exact List.mem_of_getElem? ha

/-- Remember which occurrence was selected even if erasing the indices
    gives the same trace. Neither the producer nor the verifier runs Rust. -/
inductive Occurrence (t : Machine) : Config → List Nat → Trace → Prop
  | done {c : Config} : accepted c = true → Occurrence t c [] []
  | step {c : Config} {js : List Nat} {m : Move} {rest : List Nat} {d : Config} {tr : Trace} :
      accepted c = false →
      pick (order (moves t c)) js = some (m, rest) → transition t c m = some d →
      Occurrence t d rest tr → Occurrence t c js (m :: tr)

theorem Occurrence.exec {t : Machine} {c : Config} {js : List Nat} {tr : Trace}
    (h : Occurrence t c js tr) : Exec t c tr := by
  induction h with
  | done ok =>
    exact .done ok
  | step _ pickOk edge _ ih =>
    exact .step (pick_mem pickOk) (by simpa [child, edge] using ih)

private def choiceError (ms : List Move) (slots : List Nat) : String :=
  match ms, slots with
  | [], _ => "blocked path"
  | _, [] => "missing choice at a fork"
  | _, i :: _ => s!"invalid choice {i} for {ms.length} alternatives"

/-- Bound moves on this path, never the number of results. Keep this
    tail recursive so deterministic stretches use no native call stack. -/
def replay (t : Machine) : Nat → Config → List Nat → Except String Trace
  | 0, _, _ => .error "step limit reached"
  | n + 1, c, js =>
    if accepted c then
      if js.isEmpty then .ok c.history.reverse else .error "extra choices after EOF"
    else match pick (order (moves t c)) js with
      | none => .error (choiceError (order (moves t c)) js)
      | some (m, rest) =>
        match transition t c m with
        | none => .error "invalid stack transition"
        | some d => replay t n d rest

theorem history {t : Machine} {c : Config} {m : Move} {d : Config}
    (edge : transition t c m = some d) :
    d.history = m :: c.history := by
  have ok := DFS.recorded (t := t) (c := c) (m := m) (by simp [edge])
  simpa [child, edge] using ok.1

theorem replay_sound {t : Machine} {n : Nat} {c : Config} {js : List Nat} {tr : Trace}
    (ok : replay t n c js = .ok tr) :
    ∃ suffix, Occurrence t c js suffix ∧ tr = c.history.reverse ++ suffix := by
  induction n generalizing c js with
  | zero =>
    simp [replay] at ok
  | succ n ih =>
    rw [replay] at ok
    split at ok
    next done =>
      split at ok
      case isFalse =>
        contradiction
      rename_i empty
      simp at empty
      subst js
      cases ok
      exact ⟨[], .done done, by simp⟩
    next active =>
      split at ok
      · contradiction
      rename_i m rest choice
      split at ok
      · contradiction
      rename_i d edge
      obtain ⟨tail, h, eq⟩ := ih ok
      exact ⟨m :: tail, .step (by simpa using active) choice edge h,
        by simp [eq, history edge]⟩

theorem Occurrence.replay {t : Machine} {c : Config} {js : List Nat} {tr : Trace}
    (h : Occurrence t c js tr) (n : Nat) (lt : tr.length < n) :
    Path.replay t n c js = .ok (c.history.reverse ++ tr) := by
  induction h generalizing n with
  | done ok =>
    cases n with
    | zero =>
      omega
    | succ =>
      simp [Path.replay, ok]
  | step active choice edge _ ih =>
    cases n with
    | zero =>
      omega
    | succ n =>
      simp only [List.length_cons] at lt
      simp [Path.replay, active, choice, edge, ih n (by omega), history edge]

def check (s : Session) (i : Input) (w : Witness) (fuel : Nat) : Except String Trace :=
  if w.version == 1 && w.start == i.start then replay s.table.machine fuel (i.root s.emission) w.slots
  else .error "wrong path version or start"

theorem check_sound {records : Records} {i : Input} {s : Session} {w : Witness} {fuel : Nat}
    {tr : Trace} (loaded : load records i = .ok s)
    (ok : check s i w fuel = .ok tr) :
    validate records = .ok () ∧ w.version = 1 ∧ w.start = i.start ∧
    Occurrence s.table.machine (i.root s.emission) w.slots tr ∧
    Recognition.WordAt s.emission.original i.start (i.ids s.emission) := by
  have valid := load_sound loaded
  unfold check at ok
  split at ok
  case isFalse =>
    contradiction
  rename_i header
  simp at header
  obtain ⟨suffix, run, eq⟩ := replay_sound ok
  simp only [Input.root, List.reverse_nil, List.nil_append] at eq
  subst tr
  exact ⟨valid.checked, header.1, header.2, run, valid.recognized run.exec.succeeds⟩

end RustyLR.Path
