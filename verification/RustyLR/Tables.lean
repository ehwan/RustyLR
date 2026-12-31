import RustyLR.Encoding

/- A row exposes all its ordered action data and all labelled successors.
   Access paths use edge positions, so the theorem also detects reordering,
   missing edges and multiplicity. This is the logical, expanded table. -/
namespace RustyLR.Tables

inductive Label where
  | shift (term : Encoding.Symbol) (push : Bool) (fold : Encoding.Words)
  | goto (nt : Nat) (push : Bool) (fold : Encoding.Words)
  deriving DecidableEq, Inhabited

structure Row where
  decisions : Array Encoding.Reduction × Array Encoding.Symbol
  edges : Array (Label × Nat)
  deriving DecidableEq

abbrev Table := Array Row
abbrev Image := Array (Option Nat)

def translate (f : Image) (row : Row) : Row :=
  { row with edges := row.edges.map fun (label, dst) =>
      (label, (f[dst]?.join).getD 0) }

def cell (a b : Table) (f : Image) (i : Nat) : Bool :=
  match f[i]?.join with
  | none => true
  | some j =>
    match a[i]? with
    | none => false
    | some row =>
      row.edges.all (fun e => (f[e.2]?.join).isSome) &&
      decide (b[j]? = some (translate f row))

def checkRows (a b : Table) (f : Image) : Bool :=
  f[0]?.join == some 0 && (Array.range f.size).all (cell a b f)

def walk (t : Table) (i : Nat) : List Nat → Option Row
  | [] => t[i]?
  | n :: ns => do
    let r ← t[i]?
    let e ← r.edges[n]?
    walk t e.2 ns

theorem walk_mapped {a b : Table} {f : Image} (ok : checkRows a b f = true)
    (path : List Nat) {i j : Nat} (ij : f[i]?.join = some j) :
    walk b j path = (walk a i path).map (translate f) := by
  induction path generalizing i j with
  | _ =>
    have hi : i < f.size := by
      apply Decidable.byContradiction
      intro h
      simp [Array.getElem?_eq_none (Nat.le_of_not_gt h)] at ij
    have h := Array.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2 i (by simpa using hi)
    rw [Array.getElem_range] at h
    unfold cell at h
    rw [ij] at h
    cases hr : a[i]? with
    | none => simp [hr] at h
    | some r =>
      simp only [hr, Bool.and_eq_true, decide_eq_true_eq] at h
      first
      | solve | simp only [walk, hr, h.2, Option.map_some]
      | rename_i n ns ih
        simp only [walk, hr, h.2, Option.bind_some, bind, translate, Array.getElem?_map]
        cases he : r.edges[n]? with
        | none => rfl
        | some e =>
          obtain ⟨hn, eq⟩ := Array.getElem?_eq_some_iff.mp he
          have hx := Array.all_eq_true.mp h.1 n hn
          rw [eq] at hx
          cases hj : f[e.2]?.join with
          | none => simp [hj] at hx
          | some y =>
            simp only [Option.map_some, Option.bind_some, hj, Option.getD_some]
            exact ih hj

/-- Every finite observation from the root agrees, even on cyclic tables.
    The right side merely renames the destinations in the observed row. -/
theorem checkRows_sound {a b : Table} {f : Image} (ok : checkRows a b f = true)
    (path : List Nat) : walk b 0 path = (walk a 0 path).map (translate f) :=
  walk_mapped ok path (eq_of_beq (Bool.and_eq_true_iff.mp ok).1)

end RustyLR.Tables

namespace RustyLR.Tables
open Lean

abbrev Physical := Encoding.State

def edges (r : Physical) : Array (Label × Nat) :=
  (r.shifts.map fun e => (Label.shift e.term e.push e.fold, e.dst)) ++
  (r.gotos.map fun e => (Label.goto e.nt e.push e.fold, e.dst))

structure Witness where
  pass : String
  input : Array Physical
  output : Array Physical
  image : Array (Option (Nat × Nat))
  deriving FromJson, ToJson

def width (r : Physical) := (r.chain.map (·.steps.size)).getD 1

/-- Expand each packed chain into one logical row per step. Only a shift
    of a real terminal without a fold can be represented by a chain. -/
def expand (rows : Array Physical) (compress : Bool) :
    Except String (Array Nat × Table) := do
  if rows.isEmpty then throw "empty LR table"
  let mut base := #[]
  let mut size := 0
  for r in rows do
    base := base.push size
    size := size + width r
  let mut t := #[]
  for i in [:rows.size] do
    let r := rows[i]!
    match r.chain with
    | none =>
      for (label, dst) in edges r do
        if dst >= rows.size then throw "invalid edge"
        if let .shift .. := label then
          if i == 0 && rows[dst]!.chain.isSome then throw "compressed virtual start target"
      for red in r.reductions do
        unless red.first == r.preferences.contains red.term do throw "priority mismatch"
      t := t.push ⟨(r.reductions,r.preferences), (edges r).map fun (label,dst) => (label,base[dst]!)⟩
    | some c =>
      unless compress && i != 0 && c.dst < rows.size && (edges r).isEmpty &&
          r.reductions.isEmpty && r.preferences.isEmpty &&
          2 <= c.steps.size && c.steps.size <= 65535 do throw "invalid chain"
      for k in [:c.steps.size] do
        let (symbol,push) := c.steps[k]!
        unless symbol.1 == 0 do throw "invalid chain step"
        let dst := if k+1 == c.steps.size then base[c.dst]! else t.size + 1
        t := t.push ⟨(#[],#[]), #[(.shift symbol push #[0,0,0],dst)]⟩
  return (base,t)

/-- Mark on insertion so a worklist of at most n entries suffices even
    in a cyclic graph. All targets were bounds-checked by expand. -/
private def reachable (rows : Array Physical) : Array Bool := Id.run do
  let mut seen := (Array.replicate rows.size false).set! 0 true
  let mut queue := #[0]
  for k in [:rows.size] do
    if k >= queue.size then break
    for (_, dst) in edges rows[queue[k]!]! do
      unless seen[dst]! do
        seen := seen.set! dst true
        queue := queue.push dst
  return seen

def prepare (w : Witness) : Except String (Table × Table × Image) := do
  unless #["Prune", "Minimize", "Compress"].contains w.pass &&
      w.image.size == w.input.size do throw "invalid pass or map domain"
  let (_, a) ← expand w.input false
  let (base, b) ← expand w.output (w.pass == "Compress")
  let seen := reachable w.input
  let mut f := #[]
  let mut covered := Array.replicate b.size false
  for i in [:w.image.size] do
    match w.image[i]! with
    | none =>
      if seen[i]! || w.pass != "Prune" then throw s!"missing image of row {i}"
      f := f.push none
    | some (dst, off) =>
      unless seen[i]! && dst < base.size && off < width w.output[dst]! &&
          (i == 0 || dst != 0) do throw s!"invalid image of row {i}"
      let j := base[dst]! + off
      if covered[j]! && w.pass != "Minimize" then throw "non-injective image"
      covered := covered.set! j true
      f := f.push (some j)
  unless covered.all id do throw "unmapped output"
  return (a,b,f)

def check (w : Witness) : Except String Unit := do
  let (a,b,f) ← prepare w
  if checkRows a b f then pure () else throw s!"{w.pass} changed a row or the root"

/-- Successful replay yields logical tables agreeing on every access path.
    The extraction of physical rows and their logical interpretation are
    explicit in the statement. They are part of the model. -/
theorem check_sound {w : Witness} (ok : check w = .ok ()) :
    ∃ a b f, prepare w = .ok (a,b,f) ∧
      ∀ path, walk b 0 path = (walk a 0 path).map (translate f) := by
  unfold check at ok
  cases h : prepare w with
  | error e => simp [h, bind, Except.bind] at ok
  | ok triple =>
    obtain ⟨a,b,f⟩ := triple
    refine ⟨a,b,f,rfl,checkRows_sound ?_⟩
    cases hrows : checkRows a b f with
    | true => rfl
    | false => simp [h, bind, Except.bind, hrows, throw] at ok

end RustyLR.Tables
