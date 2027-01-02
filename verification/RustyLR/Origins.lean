import RustyLR.GrammarPath
import RustyLR.OccurrenceRanks

/-! Check production identities once for every translation, including
    unreachable rules. The path verifier uses exactly these inverse maps.
    No input, successful parse or user-supplied correspondence is needed. -/
namespace RustyLR.Origins
open GrammarEvidence

structure Rule where
  lhs : Nat
  index : Nat
  arity : Nat

def index (g : Snapshot) : Array Rule := Id.run do
  let mut out := #[]
  for n in g.nts, i in [:g.nts.size] do
    for p in n.rules, j in [:n.rules.size] do
      out := out.push (Rule.mk i j p.rhs.size)
  return out

/-- Buckets are proposals. Use rank within the old key *before* projecting
    terminals. Two occurrences with the same key must keep different ranks.
    Distinct members of a merged terminal family can share one rank. -/
private def buckets (before after : Array Production) (image : Option (Array Nat)) :
    Array (Array Nat) := Id.run do
  let normalize := if image.isSome then key else id
  let mut counts : Std.HashMap Production Nat := {}
  let mut groups : Std.HashMap (Production × Nat) (Array Nat) := {}
  for p in before, j in [:before.size] do
    let k := normalize p
    let d := counts.getD k 0
    counts := counts.insert k (d + 1)
    let q := match image with
      | none => k
      | some f => key (project f p)
    groups := groups.alter (q, d) fun js => some ((js.getD #[]).push j)
  counts := {}
  let mut out := #[]
  for p in after do
    let k := normalize p
    let d := counts.getD k 0
    counts := counts.insert k (d + 1)
    out := out.push (groups.getD (k, d) #[])
  return out

def offsets (s : Snapshot) : Array Nat := Id.run do
  let mut base := 0
  let mut out := #[]
  for n in s.nts do
    out := out.push base
    base := base + n.rules.size
  return out

/-- Check both address directions against the catalog used to build
    the LR states. No inverse can silently change a global rule ID. -/
def acceptsIDs (s : Snapshot) (ids : Array Rule) : Bool :=
  let flat := Normalization.productions s
  let bases := offsets s
  ids.size == flat.size && (List.range ids.size).all fun k =>
    match ids[k]? with
    | none => false
    | some r =>
      match bases[r.lhs]?, s.nts[r.lhs]? with
      | some base, some n =>
        match n.rules[r.index]? with
        | some q => base + r.index == k && r.arity == q.rhs.size && flat[k]? == some (r.lhs, q)
        | _ => false
      | _, _ => false

def emitsIDs (s : Snapshot) (bases : Array Nat) : Bool :=
  let flat := Normalization.productions s
  (List.range s.nts.size).all fun lhs =>
    match s.nts[lhs]?, bases[lhs]? with
    | some n, some base => (List.range n.rules.size).all fun j =>
      flat[base + j]? == (n.rules[j]?).map (lhs, ·)
    | _, _ => false

theorem address_of_id {s : Snapshot} {ids : Array Rule} {k : Nat} {r : Rule}
    (ok : acceptsIDs s ids = true) (atID : ids[k]? = some r) :
    ∃ (n : Nonterminal) (q : Production) (base : Nat), s.nts[r.lhs]? = some n ∧ n.rules[r.index]? = some q ∧
      (offsets s)[r.lhs]? = some base ∧ base + r.index = k ∧ r.arity = q.rhs.size ∧
      (Normalization.productions s)[k]? = some (r.lhs, q) := by
  have hit := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 k
    (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp atID).choose)
  rw [atID] at hit
  simp only at hit
  split at hit
  all_goals try contradiction
  split at hit
  all_goals try contradiction
  simp only [Bool.and_eq_true, beq_iff_eq] at hit
  exact ⟨_, _, _, by assumption, by assumption, by assumption, hit.1.1, hit.1.2, hit.2⟩

theorem id_of_address {s : Snapshot} {bases : Array Nat} {lhs j : Nat}
    {n : Nonterminal} {q : Production} {base : Nat} (ok : emitsIDs s bases = true)
    (row : s.nts[lhs]? = some n) (slot : n.rules[j]? = some q) (start : bases[lhs]? = some base) :
    (Normalization.productions s)[base + j]? = some (lhs, q) := by
  have hits := List.all_eq_true.mp ok lhs (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp row).choose)
  simp only [row, start] at hits
  have hit := List.all_eq_true.mp hits j (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp slot).choose)
  simpa only [slot, Option.map_some, beq_iff_eq] using hit

abbrev Variant := Nat × Option Nat

/-- List the choices in forward expansion order. Each optional adds the
    taking half after all existing variants, so the first bit changes
    fastest. Even equal right sides get different positions. -/
def alternatives (m : Nonterminal) (idx : Nat) : Array Variant :=
  (m.rules.toList.zipIdx.flatMap fun (prod, j) =>
    let uses := prod.rhs.countP (·.sym == 4 * idx)
    if uses > 0 && m.pattern != some "Optional" && Normalization.maySplit prod (4 * idx) then
      (List.range (2^uses)).map fun bits => (j, some bits)
    else [(j, none)]).toArray

def variants (s : Snapshot) (idx : Nat) := s.nts.map (alternatives · idx)

def presentAt (mask k : Nat) := mask.testBit k

structure Stage where
  pass : String
  old : Snapshot
  next : Snapshot
  kind : Language.Rewrite
  starts : List Nat
  image : Array Nat
  families : Array (Array (Array Nat))
  rules : Array Rule
  slots : Array (Array Variant)
  bases : Array Nat

def prepare (old : Snapshot) (starts : List Nat) (step : Language.Step) : Stage :=
  let next := step.snapshot
  let image := old.classes.map fun ids =>
    (ids[0]?.bind (next.owners[·]?)).getD next.classes.size
  let build := fun f => old.nts.zipWith (fun a b => buckets a.rules b.rules f) next.nts
  let families := match step.rewrite with
    | .prune => build none
    | .quotient => build (some image)
    | _ => #[]
  let slots := match step.rewrite with
    | .optional idx => variants old idx
    | _ => #[]
  ⟨step.pass, old, next, step.rewrite, starts, image, families, index next, slots, offsets old⟩

def stages (source : Values.Snapshot) (steps : List Language.Step) : List Stage := Id.run do
  let mut out := []
  let mut old := source.ir
  let mut starts := source.starts.toList
  for step in steps do
    out := prepare old starts step :: out
    old := step.snapshot
    starts := step.output.starts
  return out

def Stage.family (p : Stage) (lhs i : Nat) : Array Nat :=
  ((p.families[lhs]?).bind (·[i]?)).getD #[]

def Stage.pruned (p : Stage) (lhs i : Nat) : Option Nat :=
  match p.family lhs i with
  | #[j] => some j
  | _ => none

/-- Declarative condition. Compare prefixes in the two catalogs,
    independently of the proposed buckets. -/
def aligned (old new : Array Production) (image : Option (Array Nat)) (i j : Nat) : Bool :=
  match old[j]?, new[i]? with
  | some a, some b =>
    match image with
    | none => a == b && rank old id j a == rank new id i b
    | some f => key (project f a) == key b && rank old key j a == rank new key i b
  | _, _ => false

-- Close over the two rank arrays once per row, never once per slot.
private def compareAt (old new : Array Production) (image : Option (Array Nat))
    (left right : Array Nat) (i j : Nat) : Bool :=
  match old[j]?, new[i]? with
  | some a, some b =>
    (match image with
    | none => a == b
    | some f => key (project f a) == key b) && left[j]? == right[i]?
  | _, _ => false

private theorem compare_spec (old new : Array Production) (image : Option (Array Nat)) :
    let f := if image.isSome then key else id
    compareAt old new image (ranks old f) (ranks new f) = aligned old new image := by
  funext i j
  unfold compareAt aligned
  cases ha : old[j]?
  all_goals cases hb : new[i]?
  all_goals cases image
  all_goals simp [ranks_spec, ha, hb]

def Stage.pruneRow (p : Stage) (lhs : Nat) : Bool :=
  match p.old.nts[lhs]?, p.next.nts[lhs]? with
  | some a, some b =>
    let test := compareAt a.rules b.rules none (ranks a.rules id) (ranks b.rules id)
    (List.range b.rules.size).all fun i => (p.pruned lhs i).any (test i)
  | _, _ => false

def Stage.quotientOK (p : Stage) (lhs : Nat) : Bool :=
  match p.old.nts[lhs]?, p.next.nts[lhs]? with
  | some a, some b =>
    let slots := List.range b.rules.size
    -- Each old occurrence must appear once, even if a different member
    -- of its class was selected as the emitted representative.
    let test := compareAt a.rules b.rules (some p.image) (ranks a.rules key) (ranks b.rules key)
    let js := slots.flatMap fun i => (p.family lhs i).toList
    js.mergeSort == List.range a.rules.size &&
      slots.all fun i =>
        let group := p.family lhs i
        !group.isEmpty && group.toList.all (test i)
  | _, _ => false

private def increasing (lo : Nat) : List Nat → Bool
  | [] => true
  | j :: js => lo ≤ j && increasing (j + 1) js

private theorem increasing_sound {lo : Nat} {xs : List Nat} (ok : increasing lo xs = true) :
    (∀ j ∈ xs, lo ≤ j) ∧ xs.Pairwise (· < ·) := by
  induction xs generalizing lo with
  | nil =>
    simp
  | cons j js ih =>
    simp only [increasing, Bool.and_eq_true, decide_eq_true_eq] at ok
    obtain ⟨greater, pairs⟩ := ih ok.2
    exact ⟨List.forall_mem_cons.mpr ⟨ok.1, fun k h => Nat.le_trans ok.1 (Nat.le_of_lt (greater k h))⟩,
      List.pairwise_cons.mpr ⟨greater, pairs⟩⟩

def Stage.retained (p : Stage) (lhs : Nat) :=
  (List.range ((p.next.nts[lhs]?).map (·.rules.size) |>.getD 0)).filterMap (p.pruned lhs)

def Stage.pruning (p : Stage) : Bool :=
  (List.range p.next.nts.size).all fun lhs =>
    p.pruneRow lhs && increasing 0 (p.retained lhs)

theorem retained_order {p : Stage} {lhs : Nat} (checked : p.pruning = true)
    (row : lhs < p.next.nts.size) : (p.retained lhs).Pairwise (· < ·) :=
  (increasing_sound (Bool.and_eq_true_iff.mp
    (List.all_eq_true.mp checked lhs (List.mem_range.mpr row))).2).2

def Stage.quotient (p : Stage) : Bool :=
  p.old.nts.size == p.next.nts.size &&
  (List.range p.next.nts.size).all p.quotientOK

/-- Changing the inverse to select the opposite duplicate now invalidates
    the static check, even when both source trees are legal. -/
theorem pruned_sound {p : Stage} {lhs i : Nat} {n : Nonterminal}
    (checked : p.pruning = true) (row : p.next.nts[lhs]? = some n) (inside : i < n.rules.size) :
    ∃ a j x y, p.old.nts[lhs]? = some a ∧ p.pruned lhs i = some j ∧
      a.rules[j]? = some x ∧ n.rules[i]? = some y ∧ (x == y) = true ∧
      rank a.rules id j x = rank n.rules id i y := by
  have ok := (Bool.and_eq_true_iff.mp (List.all_eq_true.mp checked lhs
    (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp row).choose))).1
  unfold Stage.pruneRow at ok
  rw [row] at ok
  split at ok
  all_goals try contradiction
  rename_i a b ha hb
  cases hb
  have eq := compare_spec a.rules n.rules none
  simp only [Option.isSome_none, Bool.false_eq_true, ↓reduceIte] at eq
  rw [eq] at ok
  have slot := List.all_eq_true.mp ok i (List.mem_range.mpr inside)
  cases hj : p.pruned lhs i
  all_goals simp [hj] at slot
  rename_i j
  simp only [aligned] at slot
  split at slot
  all_goals try contradiction
  exact ⟨a, j, _, _, ha, rfl, by assumption, by assumption, (Bool.and_eq_true_iff.mp slot).1,
    eq_of_beq (Bool.and_eq_true_iff.mp slot).2⟩

theorem quotient_sound {p : Stage} {lhs : Nat} {n : Nonterminal}
    (checked : p.quotient = true) (row : p.next.nts[lhs]? = some n) :
    ∃ a, p.old.nts[lhs]? = some a ∧
      ((List.range n.rules.size).flatMap fun i => (p.family lhs i).toList).mergeSort =
        List.range a.rules.size ∧
      ∀ i < n.rules.size, (p.family lhs i).isEmpty = false ∧
        ∀ j ∈ (p.family lhs i).toList, aligned a.rules n.rules (some p.image) i j = true := by
  have ok := List.all_eq_true.mp (Bool.and_eq_true_iff.mp checked).2 lhs
    (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp row).choose)
  unfold Stage.quotientOK at ok
  rw [row] at ok
  split at ok
  all_goals try contradiction
  rename_i a b ha hb
  cases hb
  have eq := compare_spec a.rules n.rules (some p.image)
  simp only [Option.isSome_some, ↓reduceIte] at eq
  rw [eq] at ok
  exact ⟨a, ha, by simpa only [Bool.and_eq_true, beq_iff_eq, Bool.not_eq_true',
    List.all_eq_true, List.mem_range] using ok⟩

/-- Deleted unary rules form a chain. Store wrappers in execution order,
    from the surviving symbol back to the child the parent expects. -/
def Stage.chain (p : Stage) (sym : Nat) : Option (Nat × List Nat) := do
  let mut current := sym
  let mut wrap := []
  for _ in [:p.old.nts.size + 1] do
    if current % 4 != 0 then return (current, wrap)
    let i := current / 4
    let n ← p.next.nts[i]?
    if !n.rules.isEmpty then return (current, wrap)
    let #[prod] := (← p.old.nts[i]?).rules | none
    let #[x] := prod.rhs | none
    wrap := i :: wrap
    current := x.sym
  none

def Stage.variant (p : Stage) (r : Rule) : Option Variant :=
  p.slots[r.lhs]?.bind (·[r.index]?)

private def syms (r : Production) := r.rhs.map (·.sym)

-- Generate the full production at its inverse address. This independently
-- reconstructs slot shifts for named inputs as well as the visible symbols.
private def Stage.expansion (p : Stage) (r : Rule) (idx : Nat) : Option Production := do
  let (j, bits) ← p.variant r
  let prod ← (← p.old.nts[r.lhs]?).rules[j]?
  let some mask := bits | return prod
  let opt ← p.old.nts[idx]?
  let #[present, absent] := opt.rules | none
  let #[x] := present.rhs | none
  guard absent.rhs.isEmpty
  let mut rhs := #[]
  let mut inputs := #[]
  let mut k := 0
  for y in prod.rhs, i in [:prod.rhs.size] do
    if y.sym != 4 * idx then
      if prod.inputs.contains i then inputs := inputs.push rhs.size
      rhs := rhs.push y
    else
      if presentAt mask k then
        if p.next.nts.size > p.old.nts.size then rhs := rhs.push ⟨4 * p.old.nts.size, none, #[]⟩
        rhs := rhs.push {x with binding := none}
      k := k + 1
  return {prod with rhs, inputs}

def Stage.shape (p : Stage) (r : Rule) : Option Bool := do
  let n ← p.next.nts[r.lhs]?
  let q ← n.rules[r.index]?
  let oldRule := (p.old.nts[r.lhs]?).bind (·.rules[r.index]?)
  match p.kind with
  | .optional idx =>
    if r.lhs == p.old.nts.size then return q.rhs.isEmpty && r.index == 0
    return (← p.expansion r idx) == q
  | .markers initial =>
    if r.lhs >= initial then return q.rhs.isEmpty && r.index == 0
    let before ← oldRule
    let keep := fun x : Item => x.sym % 4 != 0 || x.sym / 4 < initial
    return before.rhs.filter keep == q.rhs.filter keep &&
      {before with rhs := q.rhs, inputs := q.inputs} == q
  | .rotation =>
    let old ← p.old.nts[r.lhs]?
    let before ← oldRule
    if old.pattern == n.pattern then return before == q
    if r.index == 0 then return {before with order := none} == q
    return r.index == 1 && {before with rhs := before.rhs.reverse} == q &&
      (syms q)[0]? == some (4 * r.lhs)
  | .units =>
    let before ← oldRule
    return {before with rhs := q.rhs} == q &&
      (← (syms before).mapM fun x => Prod.fst <$> p.chain x) == syms q
  | .same =>
    let before ← oldRule
    let needed := n.merge.isSome || n.ty.isSome || p.starts.contains r.lhs
    return before.rhs.map (fun x => (x.sym, x.binding)) == q.rhs.map (fun x => (x.sym, x.binding)) &&
      before.prec == q.prec && before.dprec == q.dprec && before.order == q.order &&
      Values.acceptsAction before q needed
  | _ => none

private def Stage.catalog (p : Stage) : Bool :=
  match p.kind with
  | .same => p.old.nts.map (fun n => (n.name, n.rules.size)) ==
      p.next.nts.map (fun n => (n.name, n.rules.size))
  | .optional idx => p.slots == variants p.old idx
  | _ => true

def Stage.mapping (p : Stage) : Bool :=
  match p.kind with
  | .prune => p.pruning
  | .quotient => p.quotient
  | .compact =>
    match GrammarEvidence.compact p.old with
    | .ok nts => {p.old with nts} == p.next
    | .error _ => false
  | _ => p.catalog && p.rules.toList.all fun r => p.shape r == some true

def Stage.check (p : Stage) : Bool :=
  acceptsIDs p.next p.rules && emitsIDs p.old p.bases && p.mapping

theorem Stage.mapped {p : Stage} (checked : p.check = true) : p.mapping = true :=
  (Bool.and_eq_true_iff.mp checked).2

private def Stage.diagnosis (p : Stage) : String := Id.run do
  let msg := s!"invalid production occurrence map at {p.pass}"
  if !acceptsIDs p.next p.rules || !emitsIDs p.old p.bases then return msg ++ " (global index)"
  match p.kind with
  | .prune | .quotient =>
    for n in p.next.nts, i in [:p.next.nts.size] do
      if !match p.kind with
          | .prune => p.pruneRow i && increasing 0 (p.retained i)
          | _ => p.quotientOK i then return s!"{msg} in {n.name}"
  | .compact => return msg
  | _ =>
    for r in p.rules do
      if p.shape r != some true then return s!"{msg} in {r.lhs}.{r.index}"
  return msg

def verify (source : Values.Snapshot) (steps : List Language.Step) : Except String Unit :=
  let work := stages source steps
  if work.all Stage.check then .ok ()
  else .error (((work.find? (!·.check)).map Stage.diagnosis).getD "invalid production occurrence map")

def Valid (source : Values.Snapshot) (steps : List Language.Step) : Prop :=
  ∀ p ∈ stages source steps, p.check = true

theorem Stage.variant_spec {p : Stage} {idx : Nat} (valid : p.check = true)
    (tag : p.kind = .optional idx)
    (r : Rule) : p.variant r = (variants p.old idx)[r.lhs]?.bind (·[r.index]?) := by
  replace valid := mapped valid
  simp only [mapping, tag, Bool.and_eq_true, catalog, beq_iff_eq] at valid
  rw [variant, valid.1]

theorem verify_sound {s : Values.Snapshot} {steps : List Language.Step}
    (ok : verify s steps = .ok ()) : Valid s steps := by
  simp only [verify] at ok
  split at ok
  case isFalse =>
    contradiction
  exact List.all_eq_true.mp (by assumption)

theorem Stage.checked_shape {p : Stage} {r : Rule} (checked : p.check = true)
    (mem : r ∈ p.rules.toList)
    (kind : p.kind = .units ∨ (∃ idx, p.kind = .optional idx) ∨
      (∃ idx, p.kind = .markers idx) ∨ p.kind = .rotation ∨ p.kind = .same) :
    p.shape r = some true := by
  replace checked := mapped checked
  rcases kind with h | ⟨_, h⟩ | ⟨_, h⟩ | h | h
  all_goals simp only [Stage.mapping, h, Bool.and_eq_true, List.all_eq_true, beq_iff_eq] at checked
  all_goals exact checked.2 r mem

end RustyLR.Origins
