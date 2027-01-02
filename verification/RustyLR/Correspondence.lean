import RustyLR.SourceTree
import RustyLR.Suffix.Transfer

/-! Compare all occurrences on one input. A result in each translation
    is identified by its local address. The common key is the complete
    original derivation, including duplicate production occurrences. -/
namespace RustyLR.Correspondence
open Lean DFS Path ParseTree

structure Entry where
  path : Witness
  trace : Trace
  tree : Tree
  deriving DecidableEq

def label (s : Session) (i : Input) (p : SourceTree.Plan) (fuel : Nat)
    (a : Enumeration.Answer) : Except String Entry := do
  let w := a.witness i
  let e ← expand s i w fuel
  let body ← SourceTree.derive s i p fuel e.before
  return ⟨w,e.after,SourceTree.make s i body⟩

def all (s : Session) (i : Input) (fuel : Nat) : Except String (List Entry) := do
  let p ← SourceTree.prepare s i
  let answers ← Enumeration.enumerate s i fuel none some
  answers.mapM (label s i p fuel)

structure Complete (s : Session) (i : Input) (fuel : Nat) (xs : List Entry) : Prop where
  ordered : ∃ n, covered s.table.machine n (i.root s.emission) = true ∧
    xs.map Entry.path = (Enumeration.reference s.table.machine n (Enumeration.start s i)).map
      (Enumeration.Answer.witness i)
  checked : ∀ x ∈ xs, Occurrence s.table.machine (i.root s.emission) x.path.slots x.trace ∧
    SourceTree.output s i x.path fuel = .ok x.tree

private theorem labels {records i s p fuel as xs} (loaded : load records i = .ok s)
    (ready : SourceTree.prepare s i = .ok p)
    (ok : List.mapM (label s i p fuel) as = .ok xs) :
    xs.map Entry.path = as.map (Enumeration.Answer.witness i) ∧
    ∀ x ∈ xs, Occurrence s.table.machine (i.root s.emission) x.path.slots x.trace ∧
      SourceTree.output s i x.path fuel = .ok x.tree := by
  induction as generalizing xs with
  | nil => cases ok; simp
  | cons a as ih =>
    rw [List.mapM_cons] at ok
    simp only [bind,Except.bind,label] at ok
    split at ok <;> try contradiction
    rename_i item result
    split at ok <;> try contradiction
    rename_i rest tail
    split at result <;> try contradiction
    rename_i e expanded
    split at result <;> try contradiction
    rename_i body restored
    cases result
    cases ok
    obtain ⟨eq,each⟩ := ih tail
    refine ⟨by simp [eq],?_⟩
    intro x hx
    rcases List.mem_cons.mp hx with rfl | mem
    · refine ⟨(expand_sound loaded expanded).decoded,?_⟩
      simp [SourceTree.output,expanded,ready,restored,bind,Except.bind,pure,Except.pure]
    · exact each x mem

theorem all_sound {records i s fuel xs} (loaded : load records i = .ok s)
    (ok : all s i fuel = .ok xs) : Complete s i fuel xs := by
  unfold all at ok
  simp only [bind,Except.bind] at ok
  split at ok <;> try contradiction
  rename_i p ready
  split at ok <;> try contradiction
  rename_i as search
  obtain ⟨n,bound,eq⟩ := Enumeration.enumerate_sound loaded search
  obtain ⟨paths,checked⟩ := labels loaded ready ok
  simp [Enumeration.want] at eq
  subst as
  exact ⟨⟨n,bound,paths⟩,checked⟩

structure Pair where
  left : Entry
  right : Entry
  deriving DecidableEq

/-- The first different *move* must be two distinct reductions after
    a common execution prefix. Shift/reduce reversals never pass this test. -/
def tied : Trace → Trace → Bool
  | m::ms, n::ns => if m = n then tied ms ns else
    match m,n with
    | .reduce _, .reduce _ => true
    | _,_ => false
  | _,_ => false

def Siblings (x y : Trace) : Prop :=
  ∃ pre a b xs ys, a ≠ b ∧ x = pre ++ .reduce a :: xs ∧ y = pre ++ .reduce b :: ys

theorem tied_sound {x y} (ok : tied x y = true) : Siblings x y := by
  induction x generalizing y with
  | nil => contradiction
  | cons m ms ih =>
    cases y with
    | nil => contradiction
    | cons n ns =>
      rw [tied.eq_def] at ok
      simp only at ok
      split at ok
      · rename_i eq
        subst n
        obtain ⟨pre,a,b,xs,ys,diff,rfl,rfl⟩ := ih ok
        exact ⟨m::pre,a,b,xs,ys,diff,rfl,rfl⟩
      · rename_i diff
        cases m <;> cases n <;> try contradiction
        rename_i a b
        exact ⟨[],a,b,ms,ns,fun h => diff (by rw [h]),rfl,rfl⟩

inductive Extract (ties : Bool) : List Pair → Pair → List Pair → Prop
  | here {x xs} : Extract ties (x::xs) x xs
  | pass {x y xs ys} : ties = true → Siblings x.left.trace y.left.trace →
      Siblings x.right.trace y.right.trace → Extract ties xs y ys →
      Extract ties (x::xs) y (x::ys)

inductive Ordered (ties : Bool) : List Pair → List Entry → Prop
  | nil : Ordered ties [] []
  | cons {xs x rest ys} : Extract ties xs x rest → Ordered ties rest ys →
      Ordered ties xs (x.right::ys)

theorem Extract.perm {ties xs x rest} (ok : Extract ties xs x rest) :
    xs.Perm (x::rest) := by
  induction ok with
  | here => exact .refl _
  | pass _ _ _ _ ih => exact (ih.cons _).trans (.swap ..)

theorem Ordered.perm {ties xs ys} (ok : Ordered ties xs ys) :
    (xs.map Pair.right).Perm ys := by
  induction ok with
  | nil => exact .nil
  | cons moved _ ih => exact (moved.perm.map _).trans (ih.cons _)

theorem Ordered.strict {xs ys} (ok : Ordered false xs ys) : xs.map Pair.right = ys := by
  induction ok with
  | nil => rfl
  | cons step _ ih =>
    cases step with
    | here => simp [ih]
    | pass bad => contradiction

def extract (ties : Bool) (wanted : Entry) : List Pair → Option (Pair × List Pair)
  | [] => none
  | x::xs =>
    if x.right = wanted then some (x,xs)
    else if ties then do
      let (y,ys) ← extract ties wanted xs
      if tied x.left.trace y.left.trace && tied x.right.trace y.right.trace then
        some (y,x::ys)
      else none
    else none

theorem extract_sound {ties wanted xs x rest}
    (ok : extract ties wanted xs = some (x,rest)) :
    wanted = x.right ∧ Extract ties xs x rest := by
  induction xs generalizing rest with
  | nil => contradiction
  | cons a as ih =>
    rw [extract] at ok
    split at ok
    · cases ok
      exact ⟨by symm; assumption,.here⟩
    · split at ok <;> try contradiction
      rename_i enabled
      cases h : extract ties wanted as with
      | none => simp [h] at ok
      | some ans =>
        obtain ⟨y,ys⟩ := ans
        simp [h] at ok
        obtain ⟨⟨l,r⟩,rfl,rfl⟩ := ok
        obtain ⟨eq,sub⟩ := ih h
        exact ⟨eq,.pass enabled (tied_sound l) (tied_sound r) sub⟩

def ordered (ties : Bool) : List Entry → List Pair → Bool
  | [], xs => xs.isEmpty
  | y::ys, xs =>
    match extract ties y xs with
    | none => false
    | some (_,rest) => ordered ties ys rest

theorem ordered_sound {ties ys xs} (ok : ordered ties ys xs = true) : Ordered ties xs ys := by
  induction ys generalizing xs with
  | nil => simp [ordered] at ok; subst xs; exact .nil
  | cons y ys ih =>
    rw [ordered] at ok
    split at ok <;> try contradiction
    rename_i x rest found
    obtain ⟨rfl,move⟩ := extract_sound found
    exact .cons move (ih ok)

structure Link where
  left : Witness
  right : Witness
  tree : Tree
  deriving FromJson, ToJson, DecidableEq

structure Report where
  version : Nat
  pairs : List Link
  deriving FromJson, ToJson, DecidableEq

def report (pairs : List Pair) : Report :=
  ⟨1,pairs.map fun p => ⟨p.left.path,p.right.path,p.left.tree⟩⟩

/-- Proposal construction has no authority. Match equal keys in stable
    order, then validate the two projections and all crossed positions. -/
def propose (xs ys : List Entry) : List Pair := Id.run do
  -- Both lists concern one start and input. Group by postorder and
  -- preserve the order of equal keys. Replay checks the entire tree.
  let mut groups : Std.HashMap (List Nat) (List Entry) := {}
  for y in ys.reverse do
    let k := y.tree.postorder
    groups := groups.insert k (y :: groups.getD k [])
  let mut out := []
  for x in xs do
    let k := x.tree.postorder
    let y::rest := groups.getD k [] | return []
    groups := groups.insert k rest
    out := Pair.mk x y :: out
  return out.reverse

def common (s r : Session) (i : Input) : Bool :=
  decide (s.emission.original = r.emission.original) &&
  s.emission.declared == r.emission.declared &&
  s.emission.classifier.ranges == r.emission.classifier.ranges &&
  i.ids s.emission == i.ids r.emission

def verify (s r : Session) (i : Input) (fuel : Nat) (ties : Bool) : Except String Report := do
  unless common s r i do throw "different original grammars, policies or token identities"
  let left ← all s i fuel
  let right ← all r i fuel
  let pairs := propose left right
  if decide (pairs.map Pair.left = left) && pairs.all (fun p => decide (p.left.tree = p.right.tree))
      && ordered ties right pairs then return report pairs
  throw "different derivations, multiplicities or preferences"

structure Certified (s r : Session) (i : Input) (fuel : Nat) (ties : Bool)
    (v : Report) : Prop where
  grammar : s.emission.original = r.emission.original
  policy : s.emission.declared = r.emission.declared
  ranges : s.emission.classifier.ranges = r.emission.classifier.ranges
  input : i.ids s.emission = i.ids r.emission
  correspondence : ∃ pairs right, v = report pairs ∧ Complete s i fuel (pairs.map Pair.left) ∧
    Complete r i fuel right ∧ (∀ p ∈ pairs, p.left.tree = p.right.tree) ∧ Ordered ties pairs right ∧
    (pairs.map Pair.right).Perm right

theorem verify_sound {a b i s r fuel ties v} (left : load a i = .ok s) (right : load b i = .ok r)
    (ok : verify s r i fuel ties = .ok v) : Certified s r i fuel ties v := by
  unfold verify at ok
  simp only [bind,Except.bind] at ok
  split at ok <;> try contradiction
  rename_i same
  simp [common] at same
  obtain ⟨⟨⟨grammar,policy⟩,ranges⟩,word⟩ := same
  simp only [pure,Except.pure] at ok
  split at ok <;> try contradiction
  rename_i xs first
  split at ok <;> try contradiction
  rename_i ys second
  split at ok <;> try contradiction
  rename_i accepted
  simp only [Bool.and_eq_true,decide_eq_true_eq,List.all_eq_true] at accepted
  obtain ⟨⟨projection,trees⟩,order⟩ := accepted
  have h := ordered_sound order
  cases ok
  exact ⟨grammar,policy,ranges,word,propose xs ys,ys,rfl,
    by rw [projection]; exact all_sound left first,
    all_sound right second,trees,h,h.perm⟩

def check (s r : Session) (i : Input) (fuel : Nat) (ties : Bool) (expected : Report) :
    Except String Unit :=
  match verify s r i fuel ties with
  | .error e => .error e
  | .ok got => if got = expected then .ok () else .error "different correspondence"

theorem check_sound {s r i fuel ties expected}
    (ok : check s r i fuel ties expected = .ok ()) : verify s r i fuel ties = .ok expected := by
  unfold check at ok
  split at ok <;> try contradiction
  split at ok <;> try contradiction
  subst expected
  assumption

end RustyLR.Correspondence
