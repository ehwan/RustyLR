import Lean.Data.Json
import Std.Data.TreeMap
import Init.Omega

/-! A verifier for the generated parser's DFS and deterministic tables. -/

namespace RustyLR.Encoding

open Lean

abbrev Words := Array Nat
abbrev Slots := Array (Nat × Nat)
abbrev Symbol := Nat × Nat

structure Shift where
  term : Symbol
  dst : Nat
  push : Bool
  fold : Words
  deriving FromJson, ToJson, DecidableEq, Inhabited

/-- Appending keeps the existing list frame and removes only separators. -/
def Shift.append (e : Shift) : Option Nat :=
  match e.fold with
  | #[2, _, n] | #[3, _, n] => some n
  | _ => none

structure Goto where
  nt : Nat
  dst : Nat
  push : Bool
  fold : Words
  deriving FromJson, ToJson, DecidableEq, Inhabited

structure Reduction where
  term : Symbol
  rules : Words
  first : Bool
  deriving FromJson, ToJson, DecidableEq, Inhabited

structure Chain where
  dst : Nat
  steps : Array (Symbol × Bool)
  deriving FromJson, ToJson, DecidableEq, Inhabited

structure State where
  shifts : Array Shift
  gotos : Array Goto
  reductions : Array Reduction
  preferences : Array Symbol
  chain : Option Chain
  deriving FromJson, ToJson, DecidableEq, Inhabited

structure Source where
  terminals : Nat
  starts : Nat
  nonterms : Nat
  states : Array State
  rules : Array (Nat × Nat)
  deriving FromJson, ToJson

structure Rows where
  len : Nat
  spans : Array Words
  keys : Words
  cells : Array Words
  deriving FromJson, ToJson

structure Flat where
  stride : Nat
  ntStride : Nat
  sparse : Bool
  cap : Nat
  terms : Rows
  gotos : Rows
  ranked : Bool
  ranks : Option (Words × Words)
  folds : Array Words
  deriving FromJson, ToJson

structure Direct where
  actions : Slots
  gotos : Slots
  folds : Words
  deriving FromJson, ToJson

structure Continuation where
  wide : Bool
  count : Nat
  sources : Words
  offsets : Words
  byClass? : Option (Nat × Slots)
  deriving FromJson, ToJson

structure Payload where
  source : Source
  width : Nat
  ntWidth : Nat
  names : Words
  lengths : Words
  chains : Words
  steps : Words
  packing : String
  flat : Option Flat
  direct : Option Direct
  hasContinuation : Bool
  continuation : Option Continuation
  hasShiftBlock? : Option Bool
  shiftBlock? : Option Words
  hasDefaults : Bool
  defaults : Option (Words × Words)
  deriving FromJson, ToJson

abbrev Check := Except String

def discriminant (s : Source) (t : Symbol) : Check Nat := do
  match t with
  | (0, i) => if i < s.terminals then return i
  | (1, 0) => return s.terminals
  | (2, 0) => return s.terminals + 1
  | (3, i) => if i < s.starts then return s.terminals + 2 + i
  | _ => pure ()
  throw "invalid terminal"

def packFold (kind rule pop : Nat) : Nat := kind * 16777216 + pop * 65536 + rule

theorem fold_fields {kind rule pop : Nat} (hr : rule < 65536) (hp : pop < 256) :
    let w := packFold kind rule pop
    w / 16777216 = kind ∧ w % 65536 = rule ∧ w / 65536 % 256 = pop := by
  simp only [packFold]
  omega

def foldWord (s : Source) (f : Words) : Check Nat := do
  if f == #[0, 0, 0] then return 0
  let #[kind, rule, pop] := f | throw "invalid fold"
  unless kind ∈ [1, 2, 3, 4] && rule < s.rules.size && rule < 65536 && pop < 256 &&
      (pop == 0 || kind == 2 || kind == 3) do throw "invalid fold fields"
  return packFold kind rule pop

/-- A shift uses one bit for its push flag. Shared packed gotos cannot use
    target zero without pushing since a zero word means a missing cell. -/
def target (dst : Nat) (push : Bool) : Nat := dst + 32768 * push.toNat

theorem target_fields {dst : Nat} (push : Bool) (bound : dst < 32768) :
    target dst push % 32768 = dst ∧ target dst push / 32768 = push.toNat := by
  cases push
  all_goals simp [target]
  all_goals omega

def shiftWord (tag dst : Nat) (push : Bool) : Nat :=
  tag * 65536 + target dst push

theorem shift_fields {tag dst : Nat} (push : Bool) (ht : tag < 32768) (hd : dst < 32768) :
    let w := shiftWord tag dst push
    w < 2147483648 ∧ w / 65536 = tag ∧ w % 32768 = dst ∧
      w / 32768 % 2 = push.toNat := by
  cases push
  all_goals simp [shiftWord, target]
  all_goals omega

def reduceWord (lhs len rule : Nat) : Nat :=
  2147483648 + len * 4194304 + lhs * 4096 + rule

/-- Matching a packed reduction determines all three runtime fields.
    This includes the high tag bit that distinguishes a reduction. -/
theorem reduction_fields {lhs len rule : Nat}
    (hn : lhs < 1024) (hl : len < 512) (hr : rule < 4096) :
    let w := reduceWord lhs len rule
    w / 2147483648 = 1 ∧ w / 4194304 % 512 = len ∧
    w / 4096 % 1024 = lhs ∧ w % 4096 = rule := by
  simp only [reduceWord]
  omega

structure Edge where
  dst : Nat
  push : Bool
  fold : Nat
  tag : Nat
  -- Keep the source stack effect independent of the packed fold decoder.
  append : Option Nat

inductive Action where
  | goto (d : Edge)
  | shift (d : Edge)
  | reduce (rules : Words)
  | conflict (d : Edge) (rules : Words) (first : Bool)

abbrev Row := Array (Nat × Action)

structure Logical where
  terms : Array Row
  gotos : Array Row
  folds : Words

/-- Rebuild logical cells by terminal discriminant. The source preserves the
    original rule list order, with a separate shift preference for conflicts. -/
def logical (p : Payload) : Check Logical := do
  let s := p.source
  unless p.width == s.terminals + 2 + s.starts && p.ntWidth == s.nonterms &&
      s.states.size > 0 && s.starts > 0 do throw "dimension mismatch"
  unless p.names == s.rules.map Prod.fst && p.lengths == s.rules.map Prod.snd &&
      p.names.all (fun n => n < s.nonterms && n < 32768) &&
      p.lengths.all (· < 4294967296) do throw "production metadata mismatch"
  let mut terms := #[]
  let mut gotos := #[]
  let mut chains := #[]
  let mut steps := #[]
  let mut folds := #[]
  let mut shiftIndex := 0
  for state in s.states do
    let mut row : Std.TreeMap Nat Action := ∅
    let mut nts : Std.TreeMap Nat Action := ∅
    for sh in state.shifts do
      let key ← discriminant s sh.term
      unless sh.dst < s.states.size && sh.dst < 65536 && key < 32768 &&
          !row.contains key do throw "invalid shift"
      let word ← foldWord s sh.fold
      if word != 0 then folds := (folds.push shiftIndex).push word
      let tag := if word == 0 then 1 else folds.size
      shiftIndex := shiftIndex + 1
      row := row.insert key (.shift ⟨sh.dst, sh.push, word, tag, sh.append⟩)
    for r in state.reductions do
      let key ← discriminant s r.term
      unless key < 32768 && !r.rules.isEmpty &&
          r.rules.all (fun id => id < s.rules.size && id < 65536) do throw "invalid reduction"
      match row.get? key with
      | none => row := row.insert key (.reduce r.rules)
      | some (.shift d) =>
        unless d.fold == 0 do throw "conflicting fold"
        row := row.insert key (.conflict d r.rules r.first)
      | _ => throw "duplicate reduction"
    for g in state.gotos do
      unless g.nt < s.nonterms && g.nt < 32768 && g.dst < s.states.size &&
          g.dst < 65536 && !nts.contains g.nt &&
          g.fold == #[0, 0, 0] do throw "invalid goto"
      nts := nts.insert g.nt (.goto ⟨g.dst, g.push, 0, 0, none⟩)
    if let some c := state.chain then
      unless row.isEmpty && nts.isEmpty && c.steps.size >= 2 && c.steps.size < 65536 &&
          c.dst < s.states.size && c.dst < 65536 && terms.size < 65536 do throw "invalid chain"
      chains := chains ++ #[terms.size, c.dst, c.steps.size]
      for (t, push) in c.steps do
        let key ← discriminant s t
        unless t.1 == 0 && key < 32768 do throw "invalid chain terminal"
        steps := steps.push (target key push)
    terms := terms.push row.toArray
    gotos := gotos.push nts.toArray
  unless chains == p.chains && steps == p.steps do throw "chain mismatch"
  return ⟨terms, gotos, folds⟩

def directWord (s : Source) (shared : Bool) (a : Action) : Check Nat := do
  match a with
  | .shift e => return shiftWord e.tag e.dst e.push
  | .reduce #[rule] =>
    let some (lhs, len) := s.rules[rule]? | throw "invalid packed rule"
    return reduceWord lhs len rule
  | .goto _ => throw "unexpected terminal goto"
  | _ => if shared then throw "shared table lost a conflict" else return 0

/-- Packed evidence omits zero words. Compare the next stored pair and
    advance only on a nonzero word. A final count excludes extra pairs. -/
def packedCell (slot word : Nat) (next : Option (Nat × Nat)) : Bool :=
  if word == 0 then next.map Prod.fst != some slot else next == some (slot, word)

theorem packedCell_sound {slot word : Nat} {next : Option (Nat × Nat)}
    (ok : packedCell slot word next = true) :
    (word = 0 → ∀ w, next ≠ some (slot, w)) ∧ (word ≠ 0 → next = some (slot, word)) := by
  constructor
  · intro zero w here
    simp [packedCell, zero, here] at ok
  · intro nz
    simpa [packedCell, nz] using ok

/-- Compare exactly the nonzero slots, so both spurious and missing actions
    fail without expanding a large dense table of misses. Zero at a conflict
    deliberately routes the deterministic interpreter back to DFS. -/
def checkDirect (p : Payload) (m : Logical) (d : Direct) : Check Unit := do
  unless p.source.states.size ≤ 32768 && p.ntWidth ≤ 1024 &&
      p.source.rules.size ≤ 4096 && p.lengths.all (· < 512) &&
      d.folds == m.folds && d.folds.size < 32768 do throw "direct packing bounds or folds"
  let shared := p.flat.isNone
  let mut actions := 0
  let mut gotos := 0
  for i in [:m.terms.size] do
    for (k, a) in m.terms[i]! do
      let w ← directWord p.source shared a
      unless packedCell (i * p.width + k) w d.actions[actions]? do
        throw s!"packed actions mismatch at {i}/{k}"
      if w != 0 then actions := actions + 1
    for (k, a) in m.gotos[i]! do
      let .goto e := a | throw "unexpected nonterminal action"
      let w := target e.dst e.push
      -- Separate DFS tables retain membership. The direct interpreter
      -- reads only a goto already required by a reduction, where zero
      -- decodes as destination zero and push=false.
      unless packedCell (i * p.ntWidth + k) w d.gotos[gotos]? do
        throw s!"packed gotos mismatch at {i}/{k}"
      if w != 0 then gotos := gotos + 1
      else if shared then throw "shared table lost goto zero"
  unless d.actions.size == actions do throw "packed actions mismatch"
  unless d.gotos.size == gotos do throw "packed gotos mismatch"

/-- The reduction tag, all three fields and the criterion for eliding
    a pending goto are independent in the fixed-lookahead encoding. -/
theorem class_fields {rule offset len : Nat}
    (hr : rule < 256) (ho : offset < 131072) (hl : len < 64) :
    let w := 2147483648 + rule + 256 * offset + 33554432 * len
    w / 2147483648 = 1 ∧ w % 256 = rule ∧ w / 256 % 131072 = offset ∧
    w / 33554432 % 64 = len ∧ (w ≥ 2181038080 ↔ 0 < len) := by
  omega

theorem continuation_fields {word next : Nat} (ht : word < 65536) (hn : next < 4294967296) :
    let pair := word + 65536 * next
    pair % 65536 = word ∧ pair / 65536 = next ∧ pair < 2^48 := by
  omega

/-- Reconstruct the full domain of each displacement from the logical
    rows. Aliases must preserve both the goto word and the terminal used
    at its destination, hence also the next batch action. -/
def checkClasses (p : Payload) (m : Logical) (c : Continuation)
    (stored : Nat) (recipe : Slots) : Check Unit := do
  unless p.direct.isSome && c.wide && c.sources.isEmpty && c.offsets.isEmpty &&
      256 < m.gotos.size && m.gotos.size ≤ 1024 && p.width ≤ 128 && p.ntWidth ≤ 128 &&
      0 < c.count && c.count ≤ 131072 && p.source.rules.size ≤ 256 &&
      p.lengths.all (· < 64) do throw "invalid class continuation dimensions"
  let mut columns : Array Slots := Array.replicate p.ntWidth #[]
  let mut used := 0
  let mut keys : Std.TreeMap Nat Unit := ∅
  for base in [:m.gotos.size] do
    for (lhs, a) in m.gotos[base]! do
      let .goto e := a | throw "unexpected class goto"
      let g := target e.dst e.push
      unless g != 0 do throw "unrepresentable class goto"
      columns := columns.modify lhs (·.push (base, g))
      used := base + 1
    for (k, a) in m.terms[base]! do
      match a with
      | .shift _ => pure ()
      | .reduce #[r] =>
        let some (lhs, _) := p.source.rules[r]? | throw "invalid class production"
        keys := keys.insert (lhs * p.width + k) ()
      | _ => throw "class continuation conflict"
  unless used == stored do throw "wrong stored goto rows"
  unless recipe.map Prod.fst == keys.toArray.map Prod.fst do throw "class key coverage"
  let mut slots : Std.TreeMap Nat (Nat × Nat) := ∅
  let mut count := 0
  for (key, d) in recipe do
    let some bases := columns[key / p.width]? | throw "invalid class lhs"
    unless !bases.isEmpty && d < 131072 do throw "invalid class displacement"
    for (base, g) in bases do
      let slot := base + d
      let pair := (key % p.width, g)
      if let some prev := slots.get? slot then
        unless prev == pair do throw "class continuation collision"
      slots := slots.insert slot pair
      count := max count (slot + 1)
  unless count == c.count do throw "wrong class continuation size"

/-- A displaced column may alias another only when both transitions push
    exactly the same value and reach the same destination. This suffices
    for every lookahead since each then indexes the same batch action row. -/
def checkContinuation (p : Payload) (m : Logical) (c : Continuation) : Check Unit := do
  if let some (stored, recipe) := c.byClass? then
    return ← checkClasses p m c stored recipe
  unless p.direct.isSome && c.offsets.size == p.ntWidth && c.offsets.all (· < 1024) &&
      c.count == c.sources.size * p.width && c.count > 0 &&
      c.sources.all (· < m.gotos.size * p.ntWidth) do throw "invalid continuation dimensions"
  let mut targets : Std.TreeMap Nat Nat := ∅
  for base in [:m.gotos.size] do
    for (lhs, a) in m.gotos[base]! do
      let .goto e := a | throw "unexpected continuation action"
      targets := targets.insert (base * p.ntWidth + lhs) (target e.dst e.push)
  for (index, word) in targets.toArray do
    let base := index / p.ntWidth
    let offset := c.offsets[index % p.ntWidth]!
    let slot := if c.wide then offset ^^^ base else offset + base
    let some source := c.sources[slot]? | throw "continuation outside table"
    unless targets.get? source == some word do throw s!"continuation collision at {slot}"

/-- Each position in the mask needs an explicit reduction, even in a
    consistent state. A default must never widen the accepted lookaheads. -/
def checkDefaults (width : Nat) (rows : Array Row) (rules masks : Words) : Check Unit := do
  let words := (width + 63) / 64
  unless width ≤ 128 && rules.size == rows.size && masks.size == rows.size * words do
    throw "invalid default table size"
  for i in [:rows.size] do
    let row : Row := rows[i]!
    let mut rule := 0
    let mut mask := 0
    if let some (_, Action.reduce #[r]) := row[0]? then
      if row.all (fun (_, a) => match a with
          | .reduce #[r'] => r == r'
          | _ => false) then
        rule := r + 1
        for (k, _) in row do mask := mask + 2^k
    unless rule == rules[i]! && rule < 65536 do throw s!"default rule at state {i}"
    for j in [:words] do
      unless masks[i * words + j]! == (mask / 2^(64 * j)) % 2^64 do
        throw s!"default mask at state {i}"

def flatCell (folds : Array Words) (cap slot : Nat) (a : Action) (cell : Words) : Bool :=
  match a with
  | .goto e => cell == #[slot, 0, e.dst, e.push.toNat]
  | .shift e =>
    if e.fold == 0 then cell == #[slot, 1, e.dst, e.push.toNat]
    else match cell[2]? with
      | some id => cell == #[slot, 2, id] && id < 65536 &&
          folds[id]? == some #[e.dst, e.push.toNat, e.fold]
      | none => false
  | .reduce rs => rs.size ≤ cap && cell == #[slot, 3] ++ rs
  | .conflict e rs first => rs.size ≤ cap &&
      cell == #[slot, if first then 4 else 5, e.dst, e.push.toNat] ++ rs

/-- A physical conflict cell accepted by the verifier cannot change the
    choice between shifting first and reducing first. -/
theorem conflict_preference {folds : Array Words} {cap slot : Nat} {cell rs rs' : Words}
    {d d' : Edge} {first first' : Bool}
    (h : flatCell folds cap slot (.conflict d rs first) cell = true)
    (h' : flatCell folds cap slot (.conflict d' rs' first') cell = true) :
    first = first' := by
  simp [flatCell] at h h'
  have same := congrArg (fun a : Words => a[1]?) (h.2.symm.trans h'.2)
  cases first
  all_goals cases first'
  all_goals simp [Array.getElem?_append] at same ⊢

/-- Compare the canonical layout, including holes in dense rows and every
    miss sentinel in the optional sparse terminal rank index. -/
def checkRows (rows : Array Row) (actual : Rows) (f : Flat)
    (width stride : Nat) (ranks : Option (Words × Words)) : Check Unit := do
  unless (stride == 0 || (!f.sparse && stride == width)) &&
      actual.spans.size == (if stride == 0 then rows.size else 0) do
    throw "invalid stride or span count"
  if let some (offsets, _) := ranks then
    unless f.sparse && offsets.size == rows.size && width ≤ 255 do throw "invalid rank index"
  let mut start := 0
  let mut count := 0
  for i in [:rows.size] do
    let row : Row := rows[i]!
    let (first, len) :=
      if stride != 0 then (0, stride)
      else if f.sparse then (0, row.size)
      else match row[0]?, row.back? with
        | some (k, _), some (last, _) => (k, last + 1 - k)
        | _, _ => (0, 0)
    if stride == 0 then
      unless actual.spans[i]? == some #[start, first, len] && first < 65536 &&
          len < 65536 && start < 4294967296 do throw s!"span at state {i}"
    let mut rank := 0
    let mut expected := if ranks.isSome then Array.replicate width 255 else #[]
    for (k, a) in row do
      let slot := start + (if f.sparse then rank else k - first)
      if f.sparse then
        unless actual.keys[slot]? == some k && k < 65536 do throw s!"key at state {i}/{k}"
        if ranks.isSome then expected := expected.set! k rank
      let some cell := actual.cells[count]? | throw s!"missing cell at state {i}/{k}"
      unless flatCell f.folds f.cap slot a cell do throw s!"cell at state {i}/{k}"
      count := count + 1
      rank := rank + 1
    if let some (offsets, bytes) := ranks then
      let offset := offsets[i]!
      unless offset < 65536 && bytes.extract offset (offset + width) == expected do
        throw s!"ranks at state {i}"
    start := start + len
  unless actual.len == start && actual.cells.size == count &&
      actual.keys.size == (if f.sparse then count else 0) do throw "wrong physical table size"

/-- Replay every cell of the scanner's arithmetic entry dispatch.
    Unrecognized classes still use the regular state machine. -/
def checkShiftBlock (p : Payload) (m : Logical) (block : Words) : Check Unit := do
  let #[first, low, width] := block | throw "invalid shift block"
  let n := m.terms.size
  unless 0 < first && first < n && 0 < width && low + width ≤ p.source.terminals &&
      (n - first) % width == 0 do throw "invalid shift block dimensions"
  for q in [first:n] do
    unless p.source.states[q]!.chain.isNone do throw "chain inside shift block"
    -- The compiled arm replaces all shifts in these states. A smaller
    -- family of valid self-loops could otherwise hide a missing class.
    unless p.source.states[q]!.shifts.size == width do throw "incomplete shift block"
    for k in [low:low + width] do
      let some (_, .shift e) := m.terms[q]!.find? (·.1 == k) | throw "missing block shift"
      unless !e.push && e.fold == 0 && e.dst == q - (q - first) % width + (k - low) do
        throw "wrong block shift"

def verifyLayout (p : Payload) (m : Logical) : Check Unit := do
  unless p.hasShiftBlock?.getD false == p.shiftBlock?.isSome do throw "shift block mismatch"
  if let some block := p.shiftBlock? then checkShiftBlock p m block
  let layout := (p.flat.isSome, p.direct.isSome)
  unless (p.packing == "disabled" && layout == (true, false)) ||
      (p.packing == "separate" && layout == (true, true)) ||
      ((p.packing == "shared" || p.packing == "counted") && layout == (false, true)) do
    throw "missing or unexpected table"
  if let some d := p.direct then checkDirect p m d
  unless p.continuation.isSome == p.hasContinuation do throw "continuation presence mismatch"
  if let some c := p.continuation then checkContinuation p m c
  unless p.defaults.isSome == p.hasDefaults do throw "default table presence mismatch"
  if let some (rules, masks) := p.defaults then checkDefaults p.width m.terms rules masks
  if let some f := p.flat then
    unless f.cap > 0 && f.cap < 4294967296 do throw "invalid reduction capacity"
    unless f.ranks.isSome == f.ranked do throw "rank index presence mismatch"
    checkRows m.terms f.terms f p.width f.stride f.ranks
    checkRows m.gotos f.gotos f p.ntWidth f.ntStride none

def verify (p : Payload) : Check Unit := do
  verifyLayout p (← logical p)

end RustyLR.Encoding

def RustyLR.checkEncoding (payload : Lean.Json) : Except String Unit := do
  -- Null denotes an absent table. A missing key suggests a broken exporter.
  for key in ["direct", "flat", "defaults", "continuation"] do
    let _ ← payload.getObjVal? key
  let flat ← payload.getObjVal? "flat"
  if flat != .null then
    let _ ← flat.getObjVal? "ranks"
  RustyLR.Encoding.verify (← Lean.fromJson? payload)
