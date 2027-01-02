import RustyLR.Correspondence

/-! Pack original production occurrences from an exhaustive syntax search.
    A stack entry is a node identity. In particular, equal values, physical
    states or byte ranges alone never establish a shared prefix. -/
namespace RustyLR.Merging
open Lean Path Correspondence

structure Shape where
  rule : Option Nat
  children : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr, Hashable

structure Key where
  /-- The residual stack, top first, after popping this RHS. -/
  base : List Nat
  left : Nat
  right : Nat
  lhs : Option Nat
  /-- Retain the full production shape except at a declared merge. -/
  fixed : Option Shape
  deriving FromJson, ToJson, DecidableEq, Repr, Hashable

structure Sample where
  path : Nat
  shape : Shape
  deriving FromJson, ToJson, DecidableEq, Repr, Hashable

structure Node where
  key : Key
  samples : List Sample
  deriving FromJson, ToJson, DecidableEq, Repr

structure Graph where
  nodes : Array Node
  roots : List Nat
  deriving FromJson, ToJson, DecidableEq, Repr

def markedIn (a : Generator.Emission) (lhs : Nat) : Bool :=
  (a.original.ir.nts[lhs]?.bind (·.merge)).isSome

def marked (s : Session) := markedIn s.emission

def key (s : Session) (base : List Nat) (l r : Nat) (lhs : Option Nat) (shape : Shape) : Key :=
  ⟨base, l, r, lhs, if lhs.any (marked s) then none else some shape⟩

/-- Two different productions can share an entry only at a merge of
    the very same nonterminal, range and residual stack. -/
theorem sharing {s : Session} {b c : List Nat} {l l' r r' : Nat} {x y : Option Nat} {a d : Shape}
    (eq : key s b l r x a = key s c l' r' y d) (ne : a ≠ d) :
    b = c ∧ l = l' ∧ r = r' ∧ x = y ∧ ∃ n, x = some n ∧ marked s n = true := by
  simp only [key, Key.mk.injEq] at eq
  obtain ⟨rfl, rfl, rfl, rfl, same⟩ := eq
  refine ⟨rfl, rfl, rfl, rfl, ?_⟩
  cases x with
  | none =>
    simp [ne] at same
  | some n =>
    refine ⟨n, rfl, ?_⟩
    cases h : marked s n
    all_goals simp [h, ne] at same ⊢

structure Builder where
  nodes : Array Node := #[]
  ids : Std.HashMap Key Nat := {}

/-- Paths arrive in increasing order. A repeated key on a single
    path is therefore always the most recent sample in that node.
    Keep samples newest first until all paths have been packed. -/
def intern (b : Builder) (k : Key) (sample : Sample) : Except String (Nat × Builder) := do
  if let some id := b.ids[k]? then
    let some n := b.nodes[id]? | throw "missing interned node"
    if n.samples.head?.any (·.path >= sample.path) then throw "recursive merge on the same range"
    let nodes := b.nodes.set! id {n with samples := sample :: n.samples}
    return (id, {b with nodes})
  let id := b.nodes.size
  return (id, ⟨b.nodes.push ⟨k, [sample]⟩, b.ids.insert k id⟩)

def Builder.finish (b : Builder) (roots : List Nat) : Graph :=
  ⟨b.nodes.map fun n => {n with samples := n.samples.reverse}, roots.reverse⟩

/-- Process the input frontier in postorder. The previous top ends at
    the current cursor, even for epsilon and shifted zero-width tokens. -/
def pack (s : Session) (i : Input) (xs : List Entry) : Except String Graph := do
  -- Distinct producer slots that the inverse maps to the same entire
  -- source tree would need extra labels to distinguish their contributions.
  let mut seen : Std.HashSet (List Nat) := {}
  let rs := Language.catalog (Language.grammar s.emission.original.ir)
  let mut b : Builder := {}
  let mut roots := []
  for (x, p) in xs.zipIdx do
    if seen.contains x.tree.postorder then throw "indistinguishable source occurrences"
    seen := seen.insert x.tree.postorder
    let mut stack : List Nat := []
    let mut pos := 0
    for m in x.tree.postorder.map ParseTree.decodeMove do
      let (shape, base, left, right, lhs) ← match m with
        | .shift => pure (Shape.mk none [], stack, pos, pos + 1, none)
        | .reduce id => do
          let some (nt, rhs) := rs[id]? | throw "unknown production"
          let (top, rest) := stack.splitAt rhs.length
          unless top.length == rhs.length do throw "incomplete RHS"
          let children := top.reverse
          let left ← match children with
            | [] => pure pos
            | head :: _ => do
              let some first := b.nodes[head]? | throw "missing left child"
              pure first.key.left
          pure (Shape.mk (some id) children, rest, left, pos, some nt)
      let k := key s base left right lhs shape
      let (id, next) ← intern b k ⟨p, shape⟩
      b := next
      stack := id :: base
      pos := right
    unless pos == i.tokens.length do throw "wrong merge input length"
    let [root] := stack | throw "expected a single root"
    roots := root :: roots
  return b.finish roots

structure Position where
  stack : List Nat
  cursor : Nat
  deriving DecidableEq

/-- Build an independent read index from the finished graph. Every
    lookup still checks the node key and the exact path/shape sample. -/
structure Index where
  ids : Std.HashMap Key Nat
  samples : Array (Std.HashSet Sample)

def index (g : Graph) : Index := Id.run do
  let mut ids := {}
  for n in g.nodes, i in [:g.nodes.size] do
    ids := ids.insert n.key i
  return ⟨ids, g.nodes.map fun n => .ofList n.samples⟩

def lookup (g : Graph) (ix : Index) (p : Nat) (k : Key) (a : Shape) : Option Nat := do
  let id ← ix.ids[k]?
  let n ← g.nodes[id]?
  let samples ← ix.samples[id]?
  guard (n.key = k ∧ Sample.mk p a ∈ samples)
  return id

theorem lookup_sound {g : Graph} {p : Nat} {k : Key} {a : Shape} {id : Nat}
    (ok : lookup g (index g) p k a = some id) :
    ∃ n, g.nodes[id]? = some n ∧ n.key = k ∧ Sample.mk p a ∈ n.samples := by
  unfold lookup at ok
  simp only [bind, Option.bind_eq_some_iff, guard, pure, Option.some.injEq] at ok
  obtain ⟨i, _, n, mem, set, hs, _, valid, rfl⟩ := ok
  have converted : (index g).samples = g.nodes.map fun n => Std.HashSet.ofList n.samples := by
    simp [index]
  rw [converted, Array.getElem?_map, mem] at hs
  cases hs
  split at valid
  case isFalse =>
    contradiction
  rename_i checked
  exact ⟨n, mem, checked.1, by simpa using checked.2⟩

def catalog (s : Session) := Language.catalog (Language.grammar s.emission.original.ir)

abbrev Hit := Nat × Sample

def step (s : Session) (g : Graph) (ix : Index) (rs : Array (Nat × Language.Rhs))
    (p : Nat) (pos : Position) :
    DFS.Move → Option (Position × Hit)
  | .shift => do
    let a := Shape.mk none []
    let id ← lookup g ix p (key s pos.stack pos.cursor (pos.cursor + 1) none a) a
    return (⟨id :: pos.stack, pos.cursor + 1⟩, id, ⟨p, a⟩)
  | .reduce rule => do
    let (nt, rhs) ← rs[rule]?
    let (top, base) := pos.stack.splitAt rhs.length
    guard (top.length = rhs.length)
    let a := Shape.mk (some rule) top.reverse
    let mut left := pos.cursor
    for child in top do
      let n ← g.nodes[child]?
      guard (n.key.right = left)
      left := n.key.left
    let id ← lookup g ix p (key s base left pos.cursor (some nt) a) a
    return (⟨id :: base, pos.cursor⟩, id, ⟨p, a⟩)

inductive Walk (s : Session) (g : Graph) (p : Nat) :
    Position → DFS.Trace → Position → List Hit → Prop where
  | nil {x : Position} : Walk s g p x [] x []
  | cons {x : Position} {m : DFS.Move} {y : Position} {ms : DFS.Trace} {z : Position}
      {hit : Hit} {hits : List Hit} :
    step s g (index g) (catalog s) p x m = some (y, hit) →
    Walk s g p y ms z hits → Walk s g p x (m :: ms) z (hit :: hits)

private def scan (s : Session) (g : Graph) (ix : Index) (rs : Array (Nat × Language.Rhs))
    (p : Nat) : DFS.Trace → Position → List Hit → Option (Position × List Hit)
  | [], x, acc => some (x, acc.reverse)
  | m :: ms, x, acc => do
    let (y, hit) ← step s g ix rs p x m
    scan s g ix rs p ms y (hit :: acc)

theorem walk {s : Session} {g : Graph} {p : Nat} {tr : DFS.Trace} {x z : Position}
    {acc log : List Hit}
    (ok : scan s g (index g) (catalog s) p tr x acc = some (z, log)) :
    ∃ hits, Walk s g p x tr z hits ∧ log = acc.reverse ++ hits := by
  induction tr generalizing x acc with
  | nil =>
    cases ok
    exact ⟨[], .nil, by simp⟩
  | cons m ms ih =>
    simp only [scan, bind, Option.bind_eq_some_iff] at ok
    obtain ⟨⟨y, hit⟩, first, more⟩ := ok
    obtain ⟨hits, rest, eq⟩ := ih more
    exact ⟨hit :: hits, .cons first rest, by simpa using eq⟩

private def replay (s : Session) (i : Input) (g : Graph) (ix : Index)
    (rs : Array (Nat × Language.Rhs)) (roots : Array Nat) (item : Entry × Nat) :
    Option (List Hit) := do
  let r ← roots[item.2]?
  let (endPos, hits) ← scan s g ix rs item.2 (item.1.tree.postorder.map ParseTree.decodeMove) ⟨[], 0⟩ []
  guard (endPos = Position.mk [r] i.tokens.length)
  return hits

/-- Partition the visited samples by actual path, in traversal order. -/
inductive Visits (s : Session) (i : Input) (g : Graph) :
    List (Entry × Nat) → List Hit → Prop where
  | nil : Visits s i g [] []
  | cons {x : Entry} {p r : Nat} {xs : List (Entry × Nat)} {hits rest : List Hit} :
      g.roots[p]? = some r →
      Walk s g p ⟨[], 0⟩ (x.tree.postorder.map ParseTree.decodeMove) ⟨[r], i.tokens.length⟩ hits →
      Visits s i g xs rest → Visits s i g ((x, p) :: xs) (hits ++ rest)

theorem visits {s : Session} {i : Input} {g : Graph} {xs : List (Entry × Nat)}
    {logs : List (List Hit)}
    (ok : xs.mapM (replay s i g (index g) (catalog s) g.roots.toArray) = some logs) :
    Visits s i g xs logs.flatten := by
  induction xs generalizing logs with
  | nil =>
    cases ok
    exact .nil
  | cons x xs ih =>
    obtain ⟨x, p⟩ := x
    rw [List.mapM_cons] at ok
    simp only [bind, Option.bind_eq_some_iff, pure, Option.some.injEq] at ok
    obtain ⟨log, first, tail, more, rfl⟩ := ok
    simp only [replay, List.getElem?_toArray, bind, Option.bind_eq_some_iff,
      guard, pure, Option.some.injEq] at first
    obtain ⟨r, root, ⟨y, hits⟩, ran, _, valid, rfl⟩ := first
    split at valid
    case isFalse =>
      contradiction
    rename_i eq
    change y = ⟨[r], i.tokens.length⟩ at eq
    subst y
    obtain ⟨seen, exec, same⟩ := walk ran
    change hits = seen at same
    subst hits
    exact .cons root exec (ih more)

def increasing (limit : Nat) : Nat → List Sample → Bool
  | _, [] => true
  | lo, x :: xs => lo ≤ x.path && x.path < limit && increasing limit (x.path + 1) xs

theorem increasing_sound {limit lo : Nat} {xs : List Sample} (ok : increasing limit lo xs = true) :
    (∀ x ∈ xs, lo ≤ x.path ∧ x.path < limit) ∧ xs.Pairwise (fun a b => a.path < b.path) := by
  induction xs generalizing lo with
  | nil =>
    simp
  | cons x xs ih =>
    simp only [increasing, Bool.and_eq_true, decide_eq_true_eq] at ok
    obtain ⟨⟨low, high⟩, more⟩ := ok
    obtain ⟨bounds, ordered⟩ := ih more
    constructor
    · intro y mem
      rcases List.mem_cons.mp mem with rfl | hy
      · exact ⟨low, high⟩
      · have child_bound := bounds y hy
        omega
    · exact .cons (fun y hy => (bounds y hy).1) ordered

def InOrder (g : Graph) : Prop :=
  ∀ n ∈ g.nodes, (∀ s ∈ n.samples, s.path < g.roots.length) ∧
    n.samples.Pairwise (fun a b => a.path < b.path)

/-- Replay consumes every node and every sample. A fabricated sample
    must not become a contributor just because its key is shared. -/
def covers (g : Graph) (ix : Index) (seen : List Hit) : Bool :=
  let members := Std.HashSet.ofList seen
  g.nodes.toList.zipIdx.all fun (node, id) =>
    ix.ids[node.key]? == some id && !node.samples.isEmpty &&
    node.samples.all fun a => members.contains (id, a)

def Covered (g : Graph) (seen : List Hit) : Prop :=
  ∀ item ∈ g.nodes.toList.zipIdx,
    (index g).ids[item.1.key]? = some item.2 ∧ item.1.samples ≠ [] ∧
    ∀ a ∈ item.1.samples, (item.2, a) ∈ seen

theorem covers_sound {g : Graph} {seen : List Hit} (ok : covers g (index g) seen = true) :
    Covered g seen := by
  intro item mem
  simpa [and_assoc, List.all_eq_true] using List.all_eq_true.mp ok item mem

def aligns (s : Session) (i : Input) (xs : List Entry) (g : Graph) : Bool :=
  let ix := index g
  let roots := g.roots.toArray
  let rs := catalog s
  (g.nodes.all fun n => increasing roots.size 0 n.samples) &&
  xs.length == roots.size &&
  (xs.zipIdx.mapM (replay s i g ix rs roots)).any (fun logs => covers g ix logs.flatten)

def Aligned (s : Session) (i : Input) (xs : List Entry) (g : Graph) : Prop :=
  InOrder g ∧ xs.length = g.roots.length ∧
    ∃ seen, Visits s i g xs.zipIdx seen ∧ Covered g seen

theorem aligns_sound {s : Session} {i : Input} {xs : List Entry} {g : Graph}
    (ok : aligns s i xs g = true) : Aligned s i xs g := by
  simp only [aligns, List.size_toArray, Bool.and_eq_true, beq_iff_eq] at ok
  refine ⟨?_, ok.1.2, ?_⟩
  · intro n hn
    obtain ⟨i, lt, rfl⟩ := Array.mem_iff_getElem.mp hn
    obtain ⟨bounds, order⟩ := increasing_sound (Array.all_eq_true.mp ok.1.1 i lt)
    exact ⟨fun x hx => (bounds x hx).2, order⟩
  · obtain ⟨_, all⟩ := ok
    cases h : xs.zipIdx.mapM (replay s i g (index g) (catalog s) g.roots.toArray) with
    | none =>
      simp [h] at all
    | some logs =>
      exact ⟨logs.flatten, visits h, covers_sound (by simpa [h] using all)⟩

end RustyLR.Merging
