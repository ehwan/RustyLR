import RustyLR.Rotation
import RustyLR.Normalization

/-! The grammar verifier still enforces the precise transformation history.
    Use its intermediate snapshots as proposals for a second, semantic
    check. No property of the proposal generator is needed for soundness. -/
namespace RustyLR.Language

structure View where
  body : Grammar
  starts : List Nat
  deriving DecidableEq

def view (s : Values.Snapshot) : View := ⟨grammar s.ir, s.starts.toList⟩

/-- An ordered list of languages retains multiple entry points and their
    positions. A language is a set of words, irrespective of ambiguity. -/
def languages (s : View) : List (Word → Prop) :=
  s.starts.map (Derives s.body)

inductive Method where
  | unchanged
  | equations (forward backward : Proposal)
  | rotate (rs : Array (Option Repeat))

def connects (a b : View) : Method → Bool
  | .unchanged => a == b
  | .equations f g =>
    a.starts.map f.rename == b.starts.map Binding.keep &&
    b.starts.map g.rename == a.starts.map Binding.keep &&
    check a.body b.body f && check b.body a.body g
  | .rotate rs => a.starts == b.starts && rotation a.body b.body rs

private theorem starts_eq {a b : Grammar} {f g : Proposal}
    (ab : check a b f = true) (ba : check b a g = true)
    {xs ys : List Nat}
    (forward : xs.map f.rename = ys.map Binding.keep)
    (backward : ys.map g.rename = xs.map Binding.keep) :
    xs.map (Derives a) = ys.map (Derives b) := by
  induction xs generalizing ys with
  | nil =>
    cases ys
    all_goals simp_all
  | cons x xs ih =>
    cases ys with
    | nil =>
      contradiction
    | cons y ys =>
      simp only [List.map_cons, List.cons.injEq] at forward backward ⊢
      exact ⟨funext fun word => propext ⟨includes ab forward.1 word, includes ba backward.1 word⟩,
        ih forward.2 backward.2⟩

theorem connects_sound {a b : View} {m : Method}
    (ok : connects a b m = true) : languages a = languages b := by
  cases m with
  | unchanged =>
    exact congrArg languages (eq_of_beq ok)
  | equations f g =>
    simp only [connects, Bool.and_eq_true, beq_iff_eq] at ok
    exact starts_eq ok.1.2 ok.2 ok.1.1.1 ok.1.1.2
  | rotate rs =>
    simp only [connects, Bool.and_eq_true, beq_iff_eq] at ok
    unfold languages
    rw [ok.1]
    exact List.map_congr_left fun i _ => funext fun w => propext (rotation_sound ok.2 i w)

/-- Keep the production identities needed to invert a *particular* tree.
    These are reconstructed from the checked snapshots, never supplied
    by the path producer. A view alone erases action and binding metadata. -/
inductive Rewrite where
  | same
  | prune
  | units
  | quotient
  | compact
  | optional (index : Nat)
  | markers (initial : Nat)
  | rotation

structure Step where
  pass : String
  how : Method
  output : View
  rewrite : Rewrite
  snapshot : GrammarEvidence.Snapshot

def verify (a b : View) : List Step → Except String Unit
  | [] => if a == b then .ok () else .error "disconnected grammar languages"
  | s :: rest =>
    if connects a s.output s.how then verify s.output b rest
    else .error s!"cannot certify grammar language at {s.pass}"

theorem verify_sound {a b : View} {xs : List Step}
    (ok : verify a b xs = .ok ()) : languages a = languages b := by
  induction xs generalizing a with
  | nil =>
    unfold verify at ok
    split at ok
    · exact congrArg languages (eq_of_beq (by assumption))
    · contradiction
  | cons s xs ih =>
    rw [verify] at ok
    split at ok
    · exact (connects_sound (by assumption : connects a s.output s.how = true)).trans (ih ok)
    · contradiction

private def identical : Proposal := {rename := .keep}

private def eliminate (hide : Nat → Bool) (depth : Nat) : Proposal :=
  {rename := localBindings hide, hide, depth}

private def change (kind : String) (a b : Grammar) : Method :=
  let gone := fun i => (rules b i).isEmpty && !(rules a i).isEmpty
  match kind with
  | "reach" =>
    .equations {rename := fun i => if gone i then .forget else .keep i} identical
  | "productive" =>
    .equations {rename := localBindings (fun i => (rules b i).isEmpty)} identical
  | "unit" =>
    let depth := (List.range a.size).countP gone
    .equations {rename := localBindings gone, depth} {identical with hide := gone, depth}
  | _ => .equations identical identical

/-- Productionless helpers and their empty callers denote the empty
    language. A nullable wrapper still has a nonempty family of rules. -/
def emptySets (a b : Values.Snapshot) : Step :=
  ⟨"empty terminal sets", change "productive" (grammar a.ir) (grammar b.ir), view b, .prune, b.ir⟩

private def compact (s : GrammarEvidence.Snapshot) : Method := Id.run do
  let mut keep := #[]
  let mut back := #[]
  for n in s.nts, i in [:s.nts.size] do
    if n.root || !n.rules.isEmpty then
      keep := keep.push (Binding.keep back.size)
      back := back.push (Binding.keep i)
    else keep := keep.push .forget
  return .equations {rename := fun i => keep[i]?.getD .forget}
    {rename := fun i => back[i]?.getD .forget}

/-- Both liveness stages and the final helper remap are identity steps
    on words. The slot map, not just the spelling of a start name, must
    carry every declared start to its actual output position. -/
def rewrites (a b : Values.Snapshot) (t : GrammarEvidence.Trace) : Array Step := Id.run do
  let mut current := t.source
  let mut left := grammar current
  let mut path := #[Step.mk "first value pass" .unchanged ⟨left, a.starts.toList⟩ .same current]
  for c in t.changes do
    let right := grammar c.output
    let undo := match c.kind with
      | "unit" => Rewrite.units
      | "terminal" => .quotient
      | _ => .prune
    path := path.push ⟨c.kind, change c.kind left right, ⟨right, a.starts.toList⟩, undo, c.output⟩
    current := c.output
    left := right
  path := path.push ⟨"compaction", compact current, ⟨grammar t.output, b.starts.toList⟩, .compact, t.output⟩
  return path.push ⟨"second value pass", .unchanged, view b, .same, b.ir⟩

def rotations (a b : Grammar) : Method :=
  .rotate (a.mapIdx fun i ps =>
    if ps == rules b i then none else
    match ps with
    | [[x], _ :: xs] => some ⟨x, xs.dropLast⟩
    | _ => none)

/-- Reuse each expansion snapshot. A fresh take marker is just epsilon
    here, including when later selection renumbers it or drops it. -/
def normalize (t : Normalization.Trace) (stages : Normalization.Stages) : Array Step := Id.run do
  let initial := t.source.ir.nts.size
  let starts := t.source.starts.toList
  let mut path := #[]
  for (idx, s) in stages.expansions do
    let p := eliminate (fun i => i == idx || i >= initial) 1
    path := path.push (Step.mk "optional expansion" (.equations p p) ⟨grammar s, starts⟩ (.optional idx) s)
  let selected := grammar stages.selected
  let erase := eliminate (fun i => i >= initial) 1
  let method := if path.isEmpty then Method.unchanged else .equations erase erase
  path := path.push ⟨"choice markers", method, ⟨selected, starts⟩, .markers initial, stages.selected⟩
  let last := view t.target
  let rotation := if t.prior.isNone then Method.unchanged else rotations selected last.body
  return path.push ⟨"repetition rotation", rotation, last, .rotation, t.target.ir⟩

end RustyLR.Language
