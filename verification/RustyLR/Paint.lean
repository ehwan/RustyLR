import RustyLR.Marked

/-! Every successful tree in the checked table has a marked spelling.
    The caller after a complete right side is recovered by popping its
    exact length, independently of the number of intermediate actions. -/
namespace RustyLR.Marked.Model
open Language DFS Completeness
variable {m : Model} {g : Grammar}

theorem shift_move {q a d : Nat} {t : Machine} (ok : shift t q a = some d) :
    Move.shift ∈ ready t q a ∧
    ∀ qs tail h, child t ⟨(q, 0) :: qs, a :: tail, h⟩ .shift =
      ⟨(d, 0) :: (q, 0) :: qs, tail, .shift :: h⟩ := by
  unfold shift at ok
  split at ok
  all_goals try contradiction
  rename_i e edge
  split at ok
  case isFalse =>
    contradiction
  rename_i test
  simp only [Bool.and_eq_true, List.contains_iff_mem, Option.isNone_iff_eq_none, beq_iff_eq] at test
  obtain ⟨⟨hit, no⟩, off⟩ := test
  obtain rfl := Option.some.inj ok
  refine ⟨hit, ?_⟩
  intro qs tail h
  simp [child, transition, edge, no]
  exact Prod.ext rfl off

private theorem dead {t : Machine} {xs : List Nat} {h log : Trace} : ¬Exec t ⟨[], xs, h⟩ log := by
  intro live
  cases live with
  | done ok =>
    simp [accepted] at ok
  | step hit =>
    simp [moves, order] at hit

private theorem finish_node {id : Nat} {i : Nat} {p : Rhs} {q : Nat} {qs : List (Nat × Nat)}
    {r : Nat} {rs : List (Nat × Nat)} {tail : List Nat} {h : Trace} {more : List Move}
    (ok : m.Valid g) (slot : (catalog m.body)[id]? = some (i, p))
    (rest : tail ≠ []) (pop : ((r, 0) :: rs).drop p.length = (q, 0) :: qs)
    (live : Exec m.t ⟨(r, 0) :: rs, tail.map m.code, h⟩ (.reduce id :: more)) :
    ∃ d, m.t.goto q i = some d ∧ tail.headD 3 ∉ m.bans r id ∧
      Exec m.t ⟨(d, 0) :: (q, 0) :: qs, tail.map m.code, .reduce id :: h⟩ more := by
  cases tail with
  | nil =>
    contradiction
  | cons a xs =>
    cases live with
    | step hit next =>
      have size := (ok.slot slot).1
      cases e : m.t.goto q i with
      | none =>
        simp [child, transition, size, pop, e] at next
        exact False.elim (dead next)
      | some d =>
        refine ⟨d, rfl, ?_, ?_⟩
        · change Move.reduce id ∈ ready m.t r (m.code a) at hit
          simp [bans, hit]
        · simpa [child, transition, size, pop, e] using next

theorem token {a : Nat} {ids : List Nat} (h : m.symbol (.tokens ids) = true) (mem : a ∈ ids) :
    ∃ x xs, ids = x :: xs ∧ a ∈ m.alphabet ∧ a % 4 ≠ 0 ∧ m.code a = m.code x := by
  cases ids with
  | nil =>
    contradiction
  | cons x xs =>
    have ok := List.all_eq_true.mp h a mem
    simp only [Bool.and_eq_true, List.contains_iff_mem, bne_iff_ne, beq_iff_eq] at ok
    exact ⟨x, xs, rfl, ok.1.1, ok.1.2, ok.2⟩

/-- Successful execution of a sequence leaves exactly its symbols on
    top of the caller's stack. Its tests see the remaining raw input. -/
theorem paint (ok : m.Valid g) {p : Rhs} {w : Word} {tr : Trace}
    (tree : Postorder m.body p w tr)
    {q : Nat} {qs : List Position} {tail : List Nat} {h more : Trace} (row : q < m.rows)
    (domain : p.all m.symbol = true)
    (rest : tail ≠ [])
    (live : Exec m.t ⟨(q, 0) :: qs, (w ++ tail).map m.code, h⟩ (tr ++ more)) :
    ∃ d rhs u ds hist, m.project q p = some (d, rhs) ∧ Seq (Derives g) rhs u ∧
      erase u = w ∧ allows u tail ∧ ((d, 0) :: ds).drop p.length = (q, 0) :: qs ∧
      Exec m.t ⟨(d, 0) :: ds, tail.map m.code, hist⟩ more := by
  induction tree generalizing q qs h more tail with
  | nil =>
    exact ⟨q, [], [], qs, h, rfl, .nil, rfl, trivial, rfl, live⟩
  | @token a ids xs w tr mem _ ih =>
    obtain ⟨here, later⟩ := Bool.and_eq_true_iff.mp domain
    obtain ⟨x, xs', rfl, letter, raw, eq⟩ := token here mem
    cases live with
    | step hit next =>
      obtain ⟨d, edge, bound⟩ := ok.next row letter hit
      simp only [List.cons_append, List.map_cons, (shift_move edge).2] at next
      obtain ⟨r, rhs, u, ds, hist, proj, seq, word, test, drop, after⟩ := ih bound later rest next
      refine ⟨r, .tokens (x :: xs') :: rhs, a :: u, ds, hist, ?_,
        .cons (u := [a]) ⟨a, mem, rfl⟩ seq, ?_, ?_, ?_, after⟩
      · rw [eq] at edge
        simp [project, edge, proj]
      · simpa [erase, raw] using word
      · simp [allows, raw, test]
      · rw [List.length_cons, ← List.drop_drop, drop]
        rfl
  | @node i p id xs u w trace tr slot _ _ left right =>
    obtain ⟨here, later⟩ := Bool.and_eq_true_iff.mp domain
    have remaining : w ++ tail ≠ [] := by
      simp [rest]
    simp only [List.append_assoc, List.cons_append] at live
    obtain ⟨r, rhs, x, rs, hist, proj, seq, word, test, pop, after⟩ :=
      left row (ok.slot slot).2 remaining live
    obtain ⟨d, edge, mask, next⟩ := finish_node ok slot remaining pop after
    obtain ⟨bound, rule⟩ := ok.goto row (of_decide_eq_true here) edge
    let code := marks (m.bans r id)
    have deriv : Derives g (m.name q i) (x ++ code) := by
      apply least_closed
      refine ⟨rhs ++ literals code, ?_, seq.append (literal_seq.mpr rfl)⟩
      rw [rule]
      exact family_iff.mpr ⟨id, p, r, rhs, slot, proj, rfl⟩
    obtain ⟨k, z, y, ds, final, restProj, tailSeq, word', test', drop, endOK⟩ :=
      right bound later rest next
    refine ⟨k, .nt (m.name q i) :: z, (x ++ code) ++ y, ds, final, ?_,
      .cons deriv tailSeq, ?_, ?_, ?_, endOK⟩
    · simp [project, edge, restProj]
    · simp [code, word, word']
    · simp [code, word', test', test]
      simpa using mask
    · rw [List.length_cons, ← List.drop_drop, drop]
      rfl

end RustyLR.Marked.Model
