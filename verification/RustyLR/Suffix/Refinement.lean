import RustyLR.Suffix.Search

/-! Translation validation from optimized rows back to the resolved
    unoptimized table. A graph relates adjacent pairs of stack frames.
    It is finite even when either parser has unbounded stack depth. -/
namespace RustyLR.Suffix.Refinement
open Encoding

/-- Number alternatives locally, including two occurrences of the same
    production. A deterministic cell contributes no decision. -/
def cell (m : Source) (q : Nat) (t : Symbol) :=
  (sites m q).filter fun a => token m a == t

def mark (m : Source) (a : Site) : Option Nat :=
  let cs := cell m a.1 (token m a)
  if cs.any (· != a) then some (cs.idxOf a) else none

def decisions (m : Source) (p : List Site) := p.filterMap (mark m)

theorem row_of {m : Source} {a : Site} {q : Nat} (h : a ∈ sites m q) : a.1 = q := by
  obtain ⟨_, _, rfl⟩ := List.mem_map.mp h
  rfl

private theorem at_index {cs : List Site} {a : Site} (h : a ∈ cs) :
    cs[cs.idxOf a]? = some a := by
  have lt := List.idxOf_lt_length_of_mem h
  rw [List.getElem?_eq_getElem lt, List.getElem_idxOf lt]

/-- On a fixed input the sequence of choices suffices to recover the
    whole successful path. Forced reductions may be absent from the code. -/
theorem decisions_injective {m : Source} {s : Nat} {w : List Nat} {p q : List Site}
    (l : Accepts m s w p) (r : Accepts m s w q)
    (eq : decisions m p = decisions m q) : p = q := by
  obtain ⟨a, _, rfl, pa, ta, left⟩ := l
  obtain ⟨b, _, rfl, pb, tb, right⟩ := r
  refine lockstep (fun x y xs ys => decisions m (x :: xs) = decisions m (y :: ys))
    ?_ ?_ eq pa pb (ta.trans tb.symm) left right
  · intro x y u _ _ _ _ h px py t _ _
    apply Classical.byContradiction
    intro ne
    let cs := cell m u (token m y)
    have hx : x ∈ cs := by
      exact List.mem_filter.mpr ⟨px, by simp [t]⟩
    have hy : y ∈ cs := by
      exact List.mem_filter.mpr ⟨py, by simp⟩
    have dx : cs.any (· != x) = true := by
      exact List.any_eq_true.mpr ⟨y, hy, by simp [Ne.symm ne]⟩
    have dy : cs.any (· != y) = true := by
      exact List.any_eq_true.mpr ⟨x, hx, by simp [ne]⟩
    simp only [decisions, List.filterMap_cons, mark, row_of px, row_of py, t] at h
    simp only [cs] at dx dy
    simp only [dx, dy, ite_true] at h
    have same : cs.idxOf x = cs.idxOf y := by
      exact (List.cons.inj h).1
    exact ne (Option.some.inj ((at_index hx).symm.trans (by rw [same, at_index hy])))
  · intro x u v xs ys h _ _
    cases hm : mark m x
    all_goals simpa only [decisions, List.filterMap_cons, hm, List.cons.injEq, true_and] using h

structure Model where
  before : Source
  after : Source
  -- One nonempty list of old terminal classes per new class.
  classes : Array (Nat × List Nat)
  -- Names help the search distinguish a skipped unit from a retained
  -- reduction of width one. Soundness never assumes that names are unique.
  lhs : Array (Option Nat)

-- Project old decisions to the surviving choices. A pruned, unproductive
-- competitor can turn a two-way choice into a forced action, or move the
-- remaining slots. This is only a labeling of old paths. We still prove
-- each old step. Equal old paths give equal labels for any such function.
def Model.label (p : Model) (a : Site) : Option Nat :=
  let cs := cell p.before a.1 (token p.before a)
  if cs.any (· != a) then
    let kept := cs.filter fun x =>
      match op p.before x with
      | .shift .. => true
      | .reduce i => p.lhs.contains (some (rule p.before i).1)
    if kept.contains a && kept.any (· != a) then some (kept.idxOf a) else none
  else none

def Model.project (p : Model) (path : List Site) := path.filterMap p.label

def Model.preimages (p : Model) (i : Nat) :=
  let (x, xs) := p.classes[i]?.getD (i, [])
  x :: xs

def Model.tokens (p : Model) (t : Symbol) : List Symbol :=
  if t.1 == 0 then (p.preimages t.2).map (0, ·) else [t]

-- Rows are paired in (before, after) order. Each edge points down the stack.
abbrev Frame := Nat × Nat
abbrev Edge := Frame × Frame
abbrev Graph := List Edge

def tops (g : Graph) := ((0, 0) :: g.map Prod.fst).eraseDups

def parents (g : Graph) (q : Frame) : List Frame :=
  g.filterMap fun (u, r) => if u == q then some r else none

def layer (g : Graph) (q : Frame) : Nat → List Frame
  | 0 => [q]
  | k + 1 => ((layer g q k).flatMap (parents g)).eraseDups

/-- Adjacent pairs above a common boundary. A list item can have an
    arbitrary pair of tails below that boundary. They need not agree in
    height while a rotated repetition still has pending reductions. -/
inductive Frames (g : Graph) (root : Frame) (x y : List Nat) : Frame → List Nat → List Nat → Prop
  | bottom : Frames g root x y root x y
  | add {q r : Frame} {xs ys : List Nat} : (q, r) ∈ g → Frames g root x y r xs ys →
      Frames g root x y q (r.1 :: xs) (r.2 :: ys)

theorem parent {g : Graph} {q r : Frame} (h : (q, r) ∈ g) : r ∈ parents g q :=
  List.mem_filterMap.mpr ⟨_, h, by simp⟩

-- A complete stack can never pop past its bottom. Inside one list item
-- we additionally check this at every shorter pop depth.
theorem cut {g : Graph} {root q : Frame} {x y xs ys zs : List Nat} {k d : Nat}
    (s : Frames g root x y q xs ys) (land : (q.2 :: ys).drop k = d :: zs)
    (bound : ∀ i < k, root ∈ layer g q i → y = []) :
    ∃ r us, r ∈ layer g q k ∧ r.2 = d ∧ (q.1 :: xs).drop k = r.1 :: us ∧
      Frames g root x y r us zs := by
  induction k generalizing d zs with
  | zero =>
    obtain ⟨rfl, rfl⟩ := List.cons.inj land
    exact ⟨q, xs, by simp [layer], rfl, rfl, s⟩
  | succ k ih =>
    rw [← List.drop_drop] at land ⊢
    cases e : (q.2 :: ys).drop k with
    | nil =>
      simp [e] at land
    | cons i is =>
      obtain ⟨v, us, mem, _, eq, tail⟩ := ih e (fun j lt => bound j (by omega))
      rw [e] at land
      cases tail with
      | bottom =>
        simp [bound k (by omega) mem] at land
      | @add _ z as bs edge prior =>
        obtain ⟨rfl, rfl⟩ := List.cons.inj land
        exact ⟨z, as, List.mem_eraseDups.mpr
          (List.mem_flatMap.mpr ⟨v, mem, parent edge⟩), rfl, by
              rw [eq]
              rfl, prior⟩

def validGraph (p : Model) (g : Graph) : Bool :=
  let valid := fun r : Frame => r.1 < p.before.states.size && r.2 < p.after.states.size
  g.all (fun (u, v) => valid u && valid v) && g.eraseDups.length == g.length

def closed (g : Graph) (requests : List (Option Edge)) :=
  requests.all fun req => req.any g.contains

-- Untrusted finite search, shared by the main table and item subgraphs.
-- Every strict iteration adds an edge. Always replay the final obligations.
def saturate (p : Model) (need : Graph → List (Option Edge)) : Graph := Id.run do
  let mut g := []
  let n := p.before.states.size * p.after.states.size
  for _ in [:n * n + 1] do
    let todo := need g
    if todo.contains none then break
    let next := (g ++ todo.filterMap id).eraseDups
    if next.length == g.length then break
    g := next
  return g

def compatible (p : Model) (a b : Site) : Bool :=
  p.label a == mark p.after b &&
  match op p.before a, op p.after b with
  | .shift _ none, .shift .. => true
  | .reduce i, .reduce j =>
    let (n, k) := rule p.before i
    let (m, w) := rule p.after j
    k == w && p.lhs[m]?.join == some n
  | _, _ => false

def findSite (p : Model) (u : Nat) (b : Site) (t : Symbol) : Option Site :=
  (cell p.before u t).find? fun a => compatible p a b

-- Reaching the same new row through different histories can yield
-- different old rows. Check all possible old lookaheads at each pair.
def every (p : Model) (q : Nat) (test : Site → Symbol → Bool) : Bool :=
  (sites p.after q).all fun b => (p.tokens (token p.after b)).all (test b)

def ready (p : Model) (raw q : Nat) :=
  every p q fun b t => (findSite p raw b t).isSome

-- Preserve choices in the reductions of an item. Bypasses must match
-- reductions that contribute no projected decision.
def matchesPop (p : Model) (t : Symbol) (raw width base dst : Nat) (choice : Option Nat) : Bool :=
  (cell p.before raw t).any fun a =>
    p.label a == choice &&
    match op p.before a with
    | .reduce i => (rule p.before i).2 == width && go p.before base (rule p.before i).1 == some dst
    | _ => false

def silent (p : Model) (t : Symbol) (raw width base dst : Nat) : Bool :=
  matchesPop p t raw width base dst none

def uniformPop (p : Model) (q raw width base dst : Nat) : Bool :=
  every p q fun _ t => silent p t raw width base dst

-- Restore old unit reductions skipped by inlining or bypass. Every
-- possible next lookahead must admit the same silent stack change.
def seek {α : Type} (p : Model) (d base raw : Nat) (done : Nat → Option α) : Nat → Option α
  | 0 => none
  | fuel + 1 =>
    match done raw with
    | some value => some value
    | none => do
      let e ← (p.before.states[base]?.getD default).gotos.toList.find? fun e =>
        uniformPop p d raw 1 base e.dst
      seek p d base e.dst done fuel

-- After a shift or goto, match any forced steps and list rotations.
-- The caller stays in place below the returned pair of frames.
abbrev Enter := Frame → Nat → Nat → Option Frame

-- A right-recursive list can grow the old stack while the optimized
-- table reuses one frame. At an exit, the original parser reduces the
-- last item, then unwinds zero or more earlier items. A separator adds
-- one frame on each side before the next item.
structure Loop where
  exit : Nat
  unwind : Nat
  separator : Option Frame

def Loop.caller (r : Loop) (raw : Nat) := (r.separator.map Prod.fst).getD raw
def Loop.extra (r : Loop) := (r.separator.map Prod.fst).toList

def follows (p : Model) (b : Site) (t : Symbol) (raw dst d : Nat) (k : Option Nat) : Bool :=
  token p.after b != eof && decide (op p.after b = .shift d k) &&
    (findSite p raw b t).any fun a => decide (op p.before a = .shift dst none)

-- A rotated list of nonterminals has a separate list reduction after
-- reducing the item. Every way out of that row must be a silent pop.
def handoff (p : Model) (q width base dst : Nat) : Bool :=
  (sites p.after q).all fun b =>
    (mark p.after b).isNone &&
    match op p.after b with
    | .reduce j => (rule p.after j).2 == width && go p.after base (rule p.after j).1 == some dst
    | _ => false

-- Check the part of a rotated list that parses one item. An item may
-- itself recurse. Saturate adjacent frame pairs instead of enumerating
-- token strings or assuming a bound on the item's nesting depth.
structure Item where
  base : Nat
  raw : Nat
  dst : Nat
  extra : Nat
  start : Frame

def hop (p : Model) (q : Frame) (b : Site) (t : Symbol) (d : Nat)
    (k : Option Nat := none) : Option Nat :=
  ((p.before.states[q.1]?.getD default).shifts.toList.find? fun e =>
    follows p b t q.1 e.dst d k).map Shift.dst

def Item.pop (i : Item) (p : Model) (inner : Enter) (q : Frame) (b : Site) (t : Symbol)
    (j : Nat) (r : Frame) : List (Option Edge) :=
  let (n, k) := rule p.after j
  match go p.after r.2 n with
  | none => []
  | some v =>
    if r == i.start then
      if matchesPop p t q.1 k r.1 i.raw (mark p.after b) &&
         handoff p v (i.extra + 2) i.base i.dst then [] else [none]
    else
      [do
        let e ← (p.before.states[r.1]?.getD default).gotos.toList.find? fun e =>
          matchesPop p t q.1 k r.1 e.dst (mark p.after b)
        return (← inner r e.dst v, r)]

-- A folded append leaves the list frame in place. In the original
-- parser the shifted item and the old list are both popped, then the
-- caller must recreate exactly that list frame.
def appendOK (p : Model) (g : Graph) (root : Frame) (raw d k : Nat) (r : Frame) : Bool :=
  r.2 != d || (r != root && ready p r.1 d && (parents g r).all fun z =>
    uniformPop p d raw (k + 2) z.1 r.1)

def Item.steps (i : Item) (p : Model) (inner : Enter) (g : Graph) (q : Frame)
    (b : Site) (t : Symbol) : List (Option Edge) :=
  match op p.after b with
  | .shift d none => [do
    let raw ← hop p q b t d
    return (← inner q raw d, q)]
  | .reduce j =>
    let k := (rule p.after j).2
    if (List.range k).all (fun l => !(layer g q l).contains i.start)
    then (layer g q k).flatMap (i.pop p inner q b t j)
    else [none]
  | .shift d (some k) =>
    if (List.range k).all (fun l => !(layer g q l).contains i.start) &&
       (hop p q b t d (some k)).any (fun raw =>
         (layer g q k).all (appendOK p g i.start raw d k))
    then [] else [none]

def Item.need (i : Item) (p : Model) (inner : Enter) (first : Frame) (g : Graph) :
    List (Option Edge) :=
  some (first, i.start) :: (g.map Prod.fst).eraseDups.flatMap fun q =>
    (sites p.after q.2).flatMap fun b =>
      (p.tokens (token p.after b)).flatMap fun t =>
        if (findSite p q.1 b t).isSome then i.steps p inner g q b t else []

def Item.check (i : Item) (p : Model) (inner : Enter) (first : Frame) : Bool :=
  let need := i.need p inner first
  let g := saturate p need
  (g.all fun e => e.1 != i.start) && closed g (need g)

def item (p : Model) (inner : Enter) (base raw d extra : Nat) (start : Frame)
    (b : Site) (t : Symbol) : Bool :=
  follows p b t start.1 raw d (some extra) ||
  match op p.after b with
  | .shift v none =>
    (hop p start b t v).any fun u =>
      -- A bypass can reduce a one-token item on the shift itself.
      (handoff p v (extra + 2) base d && uniformPop p v u 1 start.1 raw) ||
      (inner start u v).any ((Item.mk base raw d extra start).check p inner)
  | _ => false

def Loop.check (r : Loop) (p : Model) (inner : Enter) (base raw d parent : Nat) : Bool :=
  (r.separator.all fun sep =>
    every p sep.2 (item p inner parent raw d 1 sep)) &&
  every p d fun b t =>
    if (findSite p r.exit b t).isSome then
      let w := r.extra.length + 2
      silent p t raw 1 base r.exit && silent p t r.unwind w base r.exit &&
      silent p t raw 1 (r.caller raw) r.unwind &&
      silent p t r.unwind w (r.caller raw) r.unwind
    else match r.separator with
      | none => item p inner parent raw d 0 (raw, d) b t
      | some sep => follows p b t raw sep.1 sep.2 none

def rotations (p : Model) (base raw d : Nat) : List Loop :=
  let shifts := fun (m : Source) (i : Nat) => (m.states[i]?.getD default).shifts.toList
  let separators := none :: (shifts p.before raw).flatMap fun a =>
    (shifts p.after d).map fun b => some (a.dst, b.dst)
  (p.before.states[base]?.getD default).gotos.toList.flatMap fun e =>
    separators.filterMap fun sep => do
      let c := (sep.map Prod.fst).getD raw
      let u ← go p.before c e.nt
      return Loop.mk e.dst u sep

-- Only a recursive call with the same callers and the same entry pair
-- can use this proposed exit. Its proof uses a strictly shorter path.
def remember (known : Enter) (base : Frame) (raw d : Nat) (exit : Frame) : Enter :=
  fun q u v => if q == base && u == raw && v == d then some exit else known q u v

def rotation (p : Model) (nested : Enter → Enter) (known : Enter) : Enter := fun base raw d =>
  match known base raw d with
  | some z => some z
  | none =>
    let dsts := d :: (p.after.states[base.2]?.getD default).gotos.toList.map Goto.dst
    let candidates := dsts.flatMap fun z => (rotations p base.1 raw z).map (z, ·)
    let choice := candidates.find? fun (z, r) =>
      (z == d || handoff p d 1 base.2 z) &&
        r.check p (nested (remember known base raw d (r.exit, z))) base.1 raw z base.2
    choice.map fun (z, r) => (r.exit, z)

-- An optimized shift can bypass a unit before a list initializer.
def enterWith (p : Model) (fallback : Enter) : Enter := fun q raw d =>
  seek p d q.1 raw (fun u => if ready p u d then some (u, d) else fallback q u d)
    (p.before.states.size + 1)

-- Allow one new nested rotation per nonterminal on a search branch.
-- Recursive calls can reuse a checked exit even at the search limit.
def enterAt (p : Model) : Nat → Enter → Enter
  | 0 => enterWith p
  | depth + 1 => fun known => enterWith p (rotation p (enterAt p depth) known)

def enter (p : Model) (base : Frame) (raw d : Nat) : Option Edge :=
  (enterAt p p.after.nonterms (fun _ _ _ => none) base raw d).map (·, base)

def reduceEdges (p : Model) (i j : Nat) (r : Frame) : List (Option Edge) :=
  match go p.after r.2 (rule p.after j).1 with
  | none => []
  | some d => [(go p.before r.1 (rule p.before i).1).bind fun u => enter p r u d]

-- A missing obligation is represented by none, distinct from a step
-- with no possible successor (for instance a missing optimized goto).
def obligations (p : Model) (g : Graph) (q : Frame) (a b : Site) : List (Option Edge) :=
  match op p.before a, op p.after b with
  | .shift raw none, .shift d k =>
    if token p.after b == eof then [] else
    match k with
    | none => [enter p q raw d]
    | some n => if (layer g q n).all (appendOK p g (0, 0) raw d n) then [] else [none]
  | .reduce i, .reduce j => (layer g q (rule p.after j).2).flatMap (reduceEdges p i j)
  | _, _ => [none]

def required (p : Model) (g : Graph) : List (Option Edge) :=
  (tops g).flatMap fun q => (sites p.after q.2).flatMap fun b =>
    (p.tokens (token p.after b)).flatMap fun t =>
      match findSite p q.1 b t with
      -- The root and every ordinary entry require all sites. At a
      -- rotated exit the loop check handles the remaining sites.
      | none => []
      | some a => obligations p g q a b

def check (p : Model) (g : Graph) : Bool :=
  validGraph p g && ready p 0 0 && closed g (required p g)

def propose (p : Model) := saturate p (required p)

end RustyLR.Suffix.Refinement
