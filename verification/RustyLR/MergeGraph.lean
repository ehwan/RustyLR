import RustyLR.Correspondence

/-! Pack original production occurrences from an exhaustive syntax search.
    A stack entry is a node identity. In particular, equal values, physical
    states or byte ranges alone never establish a shared prefix. -/
namespace RustyLR.Merging
open Lean Path Correspondence

structure Shape where
  rule : Option Nat
  children : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

structure Key where
  /-- The residual stack, top first, after popping this RHS. -/
  base : List Nat
  left : Nat
  right : Nat
  lhs : Option Nat
  /-- Retain the full production shape except at a declared merge. -/
  fixed : Option Shape
  deriving FromJson, ToJson, DecidableEq, Repr

structure Sample where
  path : Nat
  shape : Shape
  deriving FromJson, ToJson, DecidableEq, Repr

structure Node where
  key : Key
  samples : List Sample
  deriving FromJson, ToJson, DecidableEq, Repr

structure Graph where
  nodes : Array Node
  roots : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

def marked (s : Session) (lhs : Nat) : Bool :=
  (s.emission.original.ir.nts[lhs]?.bind (·.merge)).isSome

def key (s : Session) (base : List Nat) (l r : Nat) (lhs : Option Nat) (shape : Shape) : Key :=
  ⟨base,l,r,lhs,if lhs.any (marked s) then none else some shape⟩

/-- Two different productions can share an entry only at a merge of
    the very same nonterminal, range and residual stack. -/
theorem sharing {s b c l l' r r' x y a d}
    (eq : key s b l r x a = key s c l' r' y d) (ne : a ≠ d) :
    b = c ∧ l = l' ∧ r = r' ∧ x = y ∧ ∃ n, x = some n ∧ marked s n = true := by
  simp only [key,Key.mk.injEq] at eq
  obtain ⟨rfl,rfl,rfl,rfl,same⟩ := eq
  refine ⟨rfl,rfl,rfl,rfl,?_⟩
  cases x with
  | none => simp [ne] at same
  | some n =>
    refine ⟨n,rfl,?_⟩
    cases h : marked s n <;> simp [h,ne] at same ⊢

def intern (ns : Array Node) (k : Key) (sample : Sample) :
    Except String (Nat × Array Node) := do
  let id := ns.findIdx (fun n => n.key == k)
  if let some n := ns[id]? then
    if n.samples.any (·.path == sample.path) then throw "recursive merge on the same range"
    return (id,ns.set! id {n with samples := n.samples ++ [sample]})
  return (ns.size,ns.push ⟨k,[sample]⟩)

/-- Process the input frontier in postorder. The previous top ends at
    the current cursor, even for epsilon and shifted zero-width tokens. -/
def pack (s : Session) (i : Input) (xs : List Entry) : Except String Graph := do
  -- Distinct producer slots that the inverse maps to the same entire
  -- source tree would need extra labels to distinguish their contributions.
  unless (xs.map (·.tree.postorder)).Nodup do throw "indistinguishable source occurrences"
  let rs := Language.catalog (Language.grammar s.emission.original.ir)
  let mut ns : Array Node := #[]
  let mut roots := []
  for (x,p) in xs.zipIdx do
    let mut stack : List Nat := []
    let mut pos := 0
    for m in x.tree.postorder.map ParseTree.decodeMove do
      let (shape,base,left,right,lhs) ← match m with
        | .shift => pure (Shape.mk none [],stack,pos,pos+1,none)
        | .reduce id => do
          let some (nt,rhs) := rs[id]? | throw "unknown production"
          let (top,rest) := stack.splitAt rhs.length
          unless top.length == rhs.length do throw "incomplete RHS"
          let children := top.reverse
          let left ← match children with
            | [] => pure pos
            | head::_ => do
              let some first := ns[head]? | throw "missing left child"
              pure first.key.left
          pure (Shape.mk (some id) children,rest,left,pos,some nt)
      let k := key s base left right lhs shape
      let (id,next) ← intern ns k ⟨p,shape⟩
      ns := next
      stack := id :: base
      pos := right
    unless pos == i.tokens.length do throw "wrong merge input length"
    let [root] := stack | throw "expected a single root"
    roots := root :: roots
  return ⟨ns,roots.reverse⟩

structure Position where
  stack : List Nat
  cursor : Nat
  deriving DecidableEq

/-- Read the immutable graph independently of the interning algorithm.
    Every visited sample must carry the current path index. -/
def lookup (g : Graph) (p : Nat) (k : Key) (a : Shape) : Option Nat := do
  let id := g.nodes.findIdx (fun n => n.key == k)
  let n ← g.nodes[id]?
  guard (n.key = k ∧ Sample.mk p a ∈ n.samples)
  return id

theorem lookup_sound {g p k a id} (ok : lookup g p k a = some id) :
    ∃ n, g.nodes[id]? = some n ∧ n.key = k ∧ Sample.mk p a ∈ n.samples := by
  unfold lookup at ok
  simp only [bind,Option.bind_eq_some_iff,guard,ite_eq_left_iff,pure,Option.some.injEq] at ok
  obtain ⟨n,mem,_,t,eq⟩ := ok
  subst id
  refine ⟨n,mem,?_⟩
  by_cases valid : n.key = k ∧ Sample.mk p a ∈ n.samples
  · exact valid
  · cases t valid

def step (s : Session) (g : Graph) (p : Nat) (pos : Position) :
    DFS.Move → Option Position
  | .shift => do
    let a := Shape.mk none []
    let id ← lookup g p (key s pos.stack pos.cursor (pos.cursor+1) none a) a
    return ⟨id::pos.stack,pos.cursor+1⟩
  | .reduce rule => do
    let (nt,rhs) ← (Language.catalog (Language.grammar s.emission.original.ir))[rule]?
    let (top,base) := pos.stack.splitAt rhs.length
    guard (top.length = rhs.length)
    let a := Shape.mk (some rule) top.reverse
    let mut left := pos.cursor
    for child in top do
      let n ← g.nodes[child]?
      guard (n.key.right = left)
      left := n.key.left
    let id ← lookup g p (key s base left pos.cursor (some nt) a) a
    return ⟨id::base,pos.cursor⟩

inductive Walk (s : Session) (g : Graph) (p : Nat) : Position → DFS.Trace → Position → Prop
  | nil {x} : Walk s g p x [] x
  | cons {x m y ms z} :
    step s g p x m = some y → Walk s g p y ms z → Walk s g p x (m::ms) z

theorem walk {s g p tr x z} (ok : List.foldlM (step s g p) x tr = some z) :
    Walk s g p x tr z := by
  induction tr generalizing x with
  | nil => cases ok; exact .nil
  | cons m ms ih =>
    simp only [List.foldlM_cons,bind,Option.bind_eq_some_iff] at ok
    obtain ⟨y,first,more⟩ := ok
    exact .cons first (ih more)

def aligns (s : Session) (i : Input) (xs : List Entry) (g : Graph) : Bool :=
  xs.length == g.roots.length && xs.zipIdx.all fun (x,p) =>
    let endPos := g.roots[p]?.map fun r => Position.mk [r] i.tokens.length
    endPos.isSome && (x.tree.postorder.map ParseTree.decodeMove).foldlM
      (step s g p) ⟨[],0⟩ == endPos

theorem aligns_sound {s i xs g} (ok : aligns s i xs g = true) :
    xs.length = g.roots.length ∧ ∀ item ∈ xs.zipIdx, ∃ r, g.roots[item.2]? = some r ∧
      Walk s g item.2 ⟨[],0⟩ (item.1.tree.postorder.map ParseTree.decodeMove) ⟨[r],i.tokens.length⟩ := by
  simp only [aligns,Bool.and_eq_true,beq_iff_eq,List.all_eq_true] at ok
  refine ⟨ok.1,fun item mem => ?_⟩
  obtain ⟨has,eq⟩ := ok.2 item mem
  cases h : g.roots[item.2]? with
  | none => simp [h] at has
  | some r => exact ⟨r,rfl,walk (by simpa [h] using eq)⟩

end RustyLR.Merging
