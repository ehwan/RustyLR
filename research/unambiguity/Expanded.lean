import RustyLR.Tables
import RustyLR.Suffix.Search
import Bridge

/-! Interpret compressed rows using the verifier's own logical table.
    Sites use logical row numbers, including intermediate chain steps. -/
namespace RustyLR.Suffix
open RustyLR Encoding

deriving instance DecidableEq for Source

def unpack (r : Tables.Row) : State :=
  ⟨r.edges.filterMap fun
     | (.shift t push f, d) => some ⟨t, d, push, f⟩
     | _ => none,
   r.edges.filterMap fun
     | (.goto n push f, d) => some ⟨n, d, push, f⟩
     | _ => none,
   r.decisions.1, r.decisions.2, none⟩

def shape (m : Source) (e : Shift) : Bool :=
  e.fold == #[0, 0, 0] ||
  (e.term.1 == 0 && (foldWord m e.fold).isOk &&
    match e.fold.toList with
    | [kind, i, k] =>
      (rule m i).2 == (if kind == 2 || kind == 3 then k + 2 else 1)
    | _ => false)

def supported (m : Source) : Bool :=
  let valid := fun t => (discriminant m t).isOk && t != (1, 0)
  let plain := fun d f => d < m.states.size && f == #[0, 0, 0]
  let root := m.states[0]?.getD default
  m.starts > 0 && root.shifts.size == m.starts && root.reductions.isEmpty &&
  (List.range m.starts).all (fun i => root.shifts.any (·.term == (3, i))) &&
  m.rules.all (fun r => r.1 < m.nonterms) &&
  m.states.all fun row =>
    row.chain.isNone &&
    row.shifts.all (fun e => valid e.term && e.dst < m.states.size && shape m e) &&
    (row.shifts.toList.map (·.term)).eraseDups.length == row.shifts.size &&
    row.gotos.all (fun e => e.nt < m.nonterms && plain e.dst e.fold) &&
    (row.gotos.toList.map (·.nt)).eraseDups.length == row.gotos.size &&
    (row.reductions.toList.map (·.term)).eraseDups.length == row.reductions.size &&
    row.reductions.all fun r =>
      valid r.term && !r.rules.isEmpty && r.rules.all (· < m.rules.size)

def expandSource (s : Source) : Except String Source := do
  let (_, t) ← Tables.expand s.states true
  let m := {s with states := t.map unpack}
  unless supported m do
    if m.states.any (fun r => r.shifts.any (·.term == (1, 0)) ||
        r.reductions.any (·.term == (1, 0))) then
      throw "error recovery is outside the path model"
    throw "unsupported table"
  return m

end RustyLR.Suffix
