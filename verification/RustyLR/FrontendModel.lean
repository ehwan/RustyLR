import RustyLR.Path

/-! A compact, layout-independent projection of the grammar parser.
    The checked-in projection is data, not a second generator. Bootstrap
    checks it against the decoded table of each fresh v4 certificate. -/
namespace RustyLR.Frontend
open Lean DFS

deriving instance DecidableEq for Entry
deriving instance DecidableEq for Classifier.Evidence

/-- Rows for the deterministic grammar parser. Store only the transitions
    needed by the syntax machine. Equality is checked *after* decoding. -/
structure Model where
  terminals : Nat
  other : Nat
  classifier : Classifier.Evidence
  rules : Array (Nat × Nat)
  gotos : Array (Array Encoding.Goto)
  cells : Array (Array Nat)
  deriving FromJson, ToJson

-- A diagnostic for mismatched generator/verifier releases. This stamp
-- carries no proof authority. Bootstrap checks the projection itself.
def Model.stamp (m : Model) : String := toString (hash (toJson m).compress)

private def pack (e : Entry) : Array Nat :=
  let initial := #[e.src.1, e.src.2, e.term]
  match e.cell.edge with
  | some ⟨(q, i), pop⟩ => initial ++ #[q, i, pop.map (· + 1) |>.getD 0]
  | none => initial ++ e.cell.plan.rules.toArray

private def unpack : Array Nat → Entry
  | #[q, i, a, r] => ⟨(q, i), a, ⟨{rules := [r]}, none⟩⟩
  | #[q, i, a, s, j, n] => ⟨(q, i), a, ⟨{shift := true}, some ⟨(s, j), if n == 0 then none else some (n - 1)⟩⟩⟩
  | _ => default

def project (s : Path.Session) : Model :=
  let src := s.emission.payload.source
  ⟨src.terminals, s.emission.declared.otherToken, s.emission.classifier, src.rules,
    src.states.map (·.gotos), s.table.entries.map pack⟩

def Model.matchesSession (m : Model) (s : Path.Session) : Bool :=
  let src := s.emission.payload.source
  m.terminals == src.terminals && m.other == s.emission.declared.otherToken &&
  m.classifier == s.emission.classifier && m.rules == src.rules &&
  m.gotos == src.states.map (·.gotos) && m.cells.map unpack == s.table.entries

def Model.table (m : Model) : Table where
  entries := m.cells.map unpack
  rule k := m.rules[k]?
  goto i lhs := do
    let row ← m.gotos[i]?
    let g ← row.find? (·.nt == lhs)
    return g.dst

theorem table_eq {m : Model} {s : Path.Session} {records : Generator.Records} {i : Path.Input}
    (loaded : Path.load records i = .ok s) (same : m.matchesSession s = true) :
    m.table.indexed = s.table.machine := by
  simp only [Model.matchesSession, Bool.and_eq_true, beq_iff_eq] at same
  obtain ⟨⟨⟨_, rs⟩, gs⟩, es⟩ := same
  obtain ⟨_, rows, _, _, eq⟩ := (Path.load_sound loaded).decoded
  rw [Table.indexed_eq, Model.table, rs, gs, es, eq]
  simp only [DFS.table, Table.machine]
  congr 1
  funext i lhs
  rw [Array.getElem?_map]
  cases s.emission.payload.source.states[i]?
  all_goals rfl

end RustyLR.Frontend
