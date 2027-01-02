import RustyLR.Intersection

/-! First try matching the two marked grammars directly. A test can be
    redundant because of the preceding reduction or a later symbol.
    Only then build the grammar of actually permitted words. -/
namespace RustyLR.Marked
open Language

namespace Index

private abbrev Returns := Std.HashMap (Nat × Nat) (List Nat)

/-- Propose possible first tokens by saturation, including nullable
    returns. Only the checked equations give this proposal meaning. -/
private def possible (v : View) (tokens : List Nat) (limit budget : Nat) : Option Returns := do
  let mut first : Returns := {}
  let mut total := 0
  for _ in [:budget + 1] do
    let mut changed := false
    for ps in v.body, n in [:v.body.size] do
      let idx : Index := ⟨tokens, v.body.size, fun n j => first.getD (n, j) [], fun _ _ _ => 0⟩
      for j in tokens do
        let entries ← idx.gather j limit ps
        let old := first.getD (n, j) []
        let next := entries.foldl (fun xs (i, _) => if xs.contains i then xs else i :: xs) old
        if next.length > old.length then
          total := total + (next.length - old.length)
          guard (total ≤ budget)
          first := first.insert (n, j) next
          changed := true
    unless changed do return first
  none

structure Candidate where
  index : Index
  side : Side

def candidate (v : Side) (tokens : List Nat) (limit : Nat) : Option Candidate := do
  -- Bound both occupied variable slots and the retained right sides
  -- by the marked grammar size times the size of the alphabet.
  let size := v.view.body.foldl (fun total ps =>
    ps.foldl (fun n rhs => n + rhs.length + 1) (total + 1)) 0
  let budget := (size + 1) * tokens.length
  let first ← possible v.view tokens limit budget
  let current := fun n j => first.getD (n, j) []
  let mut names := #[]
  let mut numbered : Std.HashMap (Nat × Nat × Nat) Nat := {}
  for n in [:v.view.body.size] do
    for j in tokens do
      for i in current n j do
        numbered := numbered.insert (n, j, i) names.size
        names := names.push (v.names[n]?.getD "")
  let index : Index := ⟨tokens, v.view.body.size, current,
    fun n j i => numbered.getD (n, j, i) names.size⟩
  let mut g : Grammar := Array.replicate names.size []
  let mut remaining := budget
  for ps in v.view.body, n in [:v.view.body.size] do
    for j in tokens do
      let entries ← index.gather j (min limit remaining) ps
      remaining := remaining - entries.length
      for (i, q) in entries do
        g := g.modify (index.name n j i) (q :: ·)
  let mut roots := #[]
  for n in v.view.starts do
    roots := roots.push g.size
    names := names.push ""
    g := g.push (index.entry n)
  let side : Side := ⟨⟨g, roots.toList⟩, .unchanged, names, #[]⟩
  return ⟨index, side⟩

end Index

private def refinePair (a b : Side) (tokens : List Nat) (limit : Nat) : Option Bool :=
  match Index.candidate a tokens limit, Index.candidate b tokens limit with
  | some x, some y =>
    some (x.index.check limit a.view x.side.view && y.index.check limit b.view y.side.view &&
      (pair x.side y.side #[]).check x.side.view y.side.view)
  | _, _ => none

private theorem refine_sound {a b : Side} {tokens : List Nat} {limit : Nat}
    (ok : refinePair a b tokens limit = some true) (i : Nat) (w : Word) :
    Member a.view i w ↔ Member b.view i w := by
  unfold refinePair at ok
  split at ok
  all_goals try contradiction
  simp only [Option.some.injEq, Bool.and_eq_true] at ok
  obtain ⟨⟨left, right⟩, eq⟩ := ok
  rw [Index.sound left, Index.sound right]
  unfold Index.Accepted
  rw [Pairing.sound eq]

def Pairing.accepts (p : Pairing) (u v : View) (size : Nat) : Option Bool :=
  if p.check u v then some true
  else
    let tokens := 2 :: 3 :: Handles.spelled (List.range size)
    let limit := (u.body.size + v.body.size + 1) * tokens.length
    if connects u p.a.view p.a.inlineStep && connects v p.b.view p.b.inlineStep then
      refinePair p.a p.b tokens limit
    else some false

private theorem congruent {u v : View} (h : languages u = languages v) (i : Nat) (w : Word) :
    Member u i w ↔ Member v i w := by
  unfold Member
  rw [h]

theorem Pairing.accepts_sound {p : Pairing} {u v : View} {size : Nat}
    (ok : p.accepts u v size = some true)
    (i : Nat) (w : Word) : Member u i w ↔ Member v i w := by
  unfold accepts at ok
  split at ok
  · exact congruent (sound (by assumption : p.check u v = true)) i w
  · simp only at ok
    split at ok
    case isFalse =>
      contradiction
    rename_i good
    obtain ⟨left, right⟩ := Bool.and_eq_true_iff.mp good
    rw [congruent (connects_sound left), congruent (connects_sound right)]
    exact refine_sound ok i w

end RustyLR.Marked
