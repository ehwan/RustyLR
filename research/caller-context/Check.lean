import Lean
import RustyLR.Generator

/-! Independent decoding of the packed arrays. The certificate is passed
    separately. The verifier does not trust a representative row, a class
    partition, the Rust lookup results, or a list of occupied keys. -/
namespace Caller
open Lean RustyLR Encoding

structure Detail where
  fold : Words
  rules : Words
  first : Bool
  deriving FromJson, ToJson, DecidableEq

abbrev Address := Nat × Nat

structure Rows where
  offsets : Words
  keys : Words
  values : Words
  deriving FromJson, ToJson

structure Sparse where
  terms : Rows
  gotos : Rows
  deriving FromJson, ToJson

/-- Recover holes independently of the Rust binary search. Requiring
    increasing keys rules out shadowed entries and ambiguous hits. -/
def Rows.dense (r : Rows) (n width : Nat) : Option Words := do
  guard (r.offsets.size == n + 1 && r.offsets[0]? == some 0 &&
    r.offsets.back? == some r.keys.size && r.keys.size == r.values.size)
  let mut result := Array.replicate (n * width) 0
  for b in [:n] do
    let start := r.offsets[b]!
    let stop := r.offsets[b+1]!
    guard (start ≤ stop && stop ≤ r.keys.size)
    let mut next := 0
    for i in [start:stop] do
      let k := r.keys[i]!
      guard (next ≤ k && k < width && r.values[i]! != 0)
      result := result.set! (b * width + k) r.values[i]!
      next := k + 1
  return result

structure Image where
  width : Nat
  nonterms : Nat
  block_bits : Nat
  addresses : Words
  bases : Words
  members : Words
  masks : Words
  terms : Words
  gotos : Words
  details : Array Detail
  spans : Words
  steps : Array (Nat × Nat)
  sparse : Sparse
  deriving FromJson, ToJson

namespace Image

def blocks (w : Image) := w.bases.size - 1

def count (w : Image) (b : Nat) := w.bases[b + 1]! - w.bases[b]!

/-- Block numbers are biased by one. An edge payload of zero is a miss. -/
def splitCode (w : Image) (code : Nat) : Option Address := do
  let stride := 2 ^ w.block_bits
  let block := code % stride
  guard (0 < block && block ≤ w.blocks && code < 16384)
  return (block - 1, code / stride)

def pair (w : Image) (q : Nat) := w.addresses[q]?.bind w.splitCode

def state (w : Image) (a : Address) : Option Nat := do
  let start ← w.bases[a.1]?
  let stop ← w.bases[a.1 + 1]?
  guard (start + a.2 < stop)
  w.members[start + a.2]?

def every (n : Nat) (f : Nat → Bool) := (Array.range n).all f

private theorem each {n : Nat} {f : Nat → Bool} (ok : every n f = true)
    (i : Nat) (lt : i < n) : f i = true := by
  have h := Array.all_eq_true.mp ok i (by simpa using lt)
  rwa [Array.getElem_range] at h

def inverse (w : Image) (n : Nat) : Bool :=
  every n (fun q => ((w.pair q).bind w.state) == some q) &&
  every w.blocks (fun b => every (w.count b) fun c =>
    ((w.state (b, c)).bind fun q => w.pair q) == some (b, c))

-- The state is renamed, the offset is preserved even inside a chain.
theorem position {w : Image} {n q : Nat} (ok : w.inverse n = true) (hq : q < n)
    (offset : Nat) :
    ((w.pair q).bind fun a => (w.state a).map (·, offset)) = some (q, offset) := by
  have left := eq_of_beq (each (Bool.and_eq_true_iff.mp ok).1 q hq)
  simpa [Option.map_bind, Function.comp_def] using congrArg (Option.map (·, offset)) left

theorem address {w : Image} {n b c : Nat} (ok : w.inverse n = true)
    (hb : b < w.blocks) (hc : c < w.count b) :
    ((w.state (b, c)).bind fun q => w.pair q) = some (b, c) :=
  eq_of_beq (each (each (Bool.and_eq_true_iff.mp ok).2 b hb) c hc)

/-- Resolve a fixed destination or take the caller from the source.
    The push bit is independent of the destination in either case. -/
def edge (w : Image) (a : Address) (raw : Nat) : Check (Option (Nat × Bool)) :=
  if raw == 0 then .ok none
  else if raw ≥ 65536 then .error "invalid edge"
  else
    match w.splitCode (raw % 16384) with
    | none => .error "invalid block"
    | some (b, c) =>
      let carry := raw.testBit 14
      let dst := (b, if carry then a.2 else c)
      match w.state dst with
      | none => .error "invalid destination"
      | some q =>
        if carry && (c != 0 || w.count b != w.count a.1 || w.pair q != some dst) then
          .error "caller changed"
        else .ok (some (q, raw.testBit 15))

theorem carried {w : Image} {a : Address} {raw q : Nat} {push : Bool}
    (ok : w.edge a raw = .ok (some (q, push))) (carry : raw.testBit 14 = true) :
    ∃ b, w.pair q = some (b, a.2) ∧ w.count b = w.count a.1 ∧ push = raw.testBit 15 := by
  unfold edge at ok
  split at ok
  · simp at ok
  split at ok
  · contradiction
  split at ok
  · contradiction
  next b c _ =>
    simp only [carry, ↓reduceIte, Bool.true_and] at ok
    split at ok
    · contradiction
    split at ok
    · contradiction
    next valid =>
      simp only [Except.ok.injEq, Option.some.injEq, Prod.mk.injEq] at ok
      simp at valid
      exact ⟨b, ok.1 ▸ valid.2, valid.1.2, ok.2.symm⟩

def symbol (s : Source) (k : Nat) : Symbol :=
  if k < s.terminals then (0, k)
  else if k == s.terminals then (1, 0)
  else if k == s.terminals + 1 then (2, 0)
  else (3, k - s.terminals - 2)

def action (w : Image) (a : Address) (k : Nat) :
    Check (Option (Nat × Bool) × Option Detail) := do
  let some word := w.terms[a.1 * w.width + k]? | throw "short action table"
  if word == 0 then return (none, none)
  let some d := w.details[word / 65536 % 32768]? | throw "invalid detail"
  let low := word % 65536
  if word.testBit 31 then
    let some mask := w.masks[low]? | throw "invalid mask index"
    unless mask > 0 && mask < 2 ^ w.count a.1 && d.rules.size == 1 &&
        !d.first && d.fold == #[0, 0, 0] do throw "invalid conditional reduction"
    return (none, if mask.testBit a.2 then some d else none)
  let target ← w.edge a low
  unless target.isSome || !d.rules.isEmpty do throw "empty action"
  if target.isNone && d.fold != #[0, 0, 0] then throw "fold without shift"
  if d.first && d.rules.isEmpty then throw "preference without reduction"
  return (target, some d)

def chain (w : Image) (s : Source) (a : Address) : Check (Option Chain) := do
  let start := w.spans[a.1]!
  let stop := w.spans[a.1 + 1]!
  if start == stop then return none
  unless w.count a.1 == 1 && start + 2 ≤ stop && stop ≤ w.steps.size do throw "wrong chain extent"
  let mut steps := #[]
  let mut dst := 0
  for i in [start:stop] do
    let (k, raw) := w.steps[i]!
    unless k < s.terminals && raw < 65536 do throw "invalid chain step"
    steps := steps.push ((0, k), raw.testBit 15)
    let low := raw % 32768
    if i + 1 == stop then
      let some target := w.splitCode low | throw "invalid chain exit"
      let some q := w.state target | throw "invalid chain destination"
      dst := q
    else
      unless low == 0 do throw "early chain exit"
  return some ⟨dst, steps⟩

def row (w : Image) (s : Source) (q : Nat) : Check State := do
  let some a := w.pair q | throw "missing address"
  let mut shifts := #[]
  let mut reductions := #[]
  let mut preferences := #[]
  let mut gotos := #[]
  for k in [:w.width] do
    let (target, detail) ← w.action a k
    let some d := detail | continue
    let term := symbol s k
    if let some (dst, push) := target then
      shifts := shifts.push ⟨term, dst, push, d.fold⟩
    if !d.rules.isEmpty then
      reductions := reductions.push ⟨term, d.rules, d.first⟩
      if d.first then preferences := preferences.push term
  for nt in [:w.nonterms] do
    -- Only a whole suffix of empty goto rows may be absent.
    let word := w.gotos[a.1 * w.nonterms + nt]?.getD 0
    if let some (dst, push) ← w.edge a word then
      gotos := gotos.push ⟨nt, dst, push, #[0, 0, 0]⟩
  return ⟨shifts, gotos, reductions, preferences, ← w.chain s a⟩

def dimensions (w : Image) (s : Source) : Bool :=
  let n := s.states.size
  n > 0 && n < 16384 && w.width == s.terminals + 2 + s.starts &&
  w.width < 65536 && w.nonterms == s.nonterms && w.nonterms > 0 && w.nonterms < 65536 &&
  0 < w.block_bits && w.block_bits ≤ 14 && w.blocks < 2 ^ w.block_bits &&
  w.addresses.size == n && w.members.size == n && w.bases[0]? == some 0 &&
  w.bases.back? == some n &&
  every w.blocks (fun b => 1 ≤ w.count b && w.count b ≤ 32) &&
  w.terms.size == w.blocks * w.width && w.terms.all (· < 2^32) &&
  w.gotos.size ≤ w.blocks * w.nonterms && w.gotos.size % w.nonterms == 0 &&
  w.masks.size ≤ 65536 && w.masks.all (· < 2^32) &&
  w.details.size ≤ 32768 && decide (w.details[0]? = some ⟨#[0,0,0], #[], false⟩) &&
  w.details.all (fun d => d.fold.size == 3 && d.fold.all (· < 65536) && d.rules.all (· < 65536)) &&
  w.spans.size == w.blocks + 1 && w.spans[0]? == some 0 && w.spans.back? == some w.steps.size &&
  w.steps.size < 65536

def restore (w : Image) (s : Source) : Check (Array State) := do
  unless w.dimensions s do throw "invalid dimensions"
  unless w.inverse s.states.size do throw "invalid address map"
  (Array.range s.states.size).mapM (w.row s)

def allGotos (w : Image) := w.gotos ++ Array.replicate (w.blocks * w.nonterms - w.gotos.size) 0

def sparseOK (w : Image) : Bool :=
  w.sparse.terms.dense w.blocks w.width == some w.terms &&
  w.sparse.gotos.dense w.blocks w.nonterms == some w.allGotos

def verify (w : Image) (s : Source) : Check Unit := do
  let restored ← w.restore s
  unless restored == s.states do throw "changed a logical row"
  unless w.sparseOK do throw "changed a sparse cell"

/-- Equality of complete rows includes every absent key and stored choice.
    No assumption on how blocks or mask bits were chosen is necessary. -/
theorem sound {w : Image} {s : Source} (ok : w.verify s = .ok ()) :
    w.inverse s.states.size = true ∧ w.restore s = .ok s.states ∧
    w.sparse.terms.dense w.blocks w.width = some w.terms ∧
    w.sparse.gotos.dense w.blocks w.nonterms = some w.allGotos := by
  unfold verify at ok
  cases h : w.restore s with
  | error e => simp [h, bind, Except.bind] at ok
  | ok rows =>
    by_cases same : rows = s.states
    · subst rows
      have sparse : w.sparseOK = true := by
        cases eq : w.sparseOK
        · simp [h, eq, bind, Except.bind, throw] at ok
        · rfl
      simp only [sparseOK, Bool.and_eq_true, beq_iff_eq] at sparse
      refine ⟨?_, rfl, sparse⟩
      cases maps : w.inverse s.states.size with
      | true => rfl
      | false =>
        cases dims : w.dimensions s <;> simp [restore, dims, maps, bind, Except.bind, throw] at h
    · simp [h, same, bind, Except.bind, throw] at ok

end Image

open Generator

/-- Replaying a complete generator certificate ties the recovered rows to
    the same numbered table used by the original ordered DFS proof. -/
def check (records : Records) (w : Image) : Check Unit := do
  let out ← validatedPayload records
  out.check
  w.verify out.payload.source

theorem check_sound {records : Records} {w : Image} (ok : check records w = .ok ()) :
    ∃ out, validatedPayload records = .ok out ∧ DFS.Ordered out.payload ∧
      w.inverse out.payload.source.states.size = true ∧
      w.restore out.payload.source = .ok out.payload.source.states ∧
      w.sparse.terms.dense w.blocks w.width = some w.terms ∧
      w.sparse.gotos.dense w.blocks w.nonterms = some w.allGotos := by
  unfold check at ok
  cases parsed : validatedPayload records with
  | error e => simp [parsed, bind, Except.bind] at ok
  | ok out =>
    cases valid : out.check with
    | error e => simp [parsed, valid, bind, Except.bind] at ok
    | ok u =>
      have full : validate records = .ok () := by simp [validate, parsed, valid]
      obtain ⟨other, linked, _, _, _, _, _, ordered, _⟩ := validate_sound full
      rw [parsed] at linked
      cases linked
      exact ⟨out, rfl, ordered, Image.sound (by simpa [parsed, valid, bind, Except.bind] using ok)⟩

/-- Both sides yield the very same logical action/goto arrays and fold
    dictionary. Expanding the restored chains also preserves non-head rows. -/
theorem cells {records : Records} {w : Image} (ok : check records w = .ok ()) :
    ∃ out rows m, validatedPayload records = .ok out ∧
      w.restore out.payload.source = .ok rows ∧
      logical out.payload = .ok m ∧
      logical {out.payload with source := {out.payload.source with states := rows}} = .ok m ∧
      Tables.expand rows true = Tables.expand out.payload.source.states true := by
  obtain ⟨out, parsed, ⟨m, _, orig, _⟩, _, restored, _⟩ := check_sound ok
  exact ⟨out, out.payload.source.states, m, parsed, restored, orig, orig, rfl⟩

run_cmd do
  for name in #[``Image.position, ``Image.address, ``Image.carried, ``Image.sound, ``check_sound, ``cells] do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

end Caller

open Lean RustyLR.Generator

def main (paths : List String) : IO Unit := do
  if paths.isEmpty then throw (IO.userError "usage: check-rows CERTIFICATE.json ...")
  for path in paths do
    let file := (System.FilePath.mk path).withExtension "rows.json"
    let records ← IO.ofExcept (decode (α := Records) (← IO.ofExcept (Json.parse (← IO.FS.readFile path))))
    let w ← IO.ofExcept (decode (α := Caller.Image) (← IO.ofExcept (Json.parse (← IO.FS.readFile file))))
    IO.ofExcept (Caller.check records w)
    IO.println s!"{path} {w.addresses.size} states, {w.blocks} blocks"
