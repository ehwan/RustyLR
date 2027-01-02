import RustyLR.Paint

/-! Conversely, an admissible marked spelling chooses a genuine syntax
    tree. No veto can stop its postorder, so completeness forces success. -/
namespace RustyLR.Marked.Model
open DFS Language Completeness

variable {m : Model} {g : Grammar}

def Input (m : Model) (w : Word) := ∀ x ∈ w, x ∈ m.alphabet

/-- If a veto is reached, it must occur after this entire segment. -/
def Clear (m : Model) (src dst : List Position) (w tail : Word) (tr : Trace) : Prop :=
  ∀ more hist, Blocked m.t m.vs ⟨src, (w ++ tail).map m.code, hist⟩ (tr ++ more) →
    ∃ h, Blocked m.t m.vs ⟨dst, tail.map m.code, h⟩ more

private theorem compose {a b c : List Position} {u v tail : Word} {xs ys : Trace}
    (l : m.Clear a b u (v ++ tail) xs) (r : m.Clear b c v tail ys) :
    m.Clear a c (u ++ v) tail (xs ++ ys) := by
  intro more h bad
  rw [List.append_assoc, List.append_assoc] at bad
  obtain ⟨history, stop⟩ := l (ys ++ more) h bad
  exact r more history stop

private theorem blocked_step {t : Machine} {vs : Std.HashSet LR.Veto} {c : Config} {x : Move}
    {tr : List Move} (h : Blocked t vs c (x :: tr)) :
    (∃ q a qs tail hist r, c = ⟨(q, 0) :: qs, a :: tail, hist⟩ ∧
       x = moveOf r ∧ LR.Veto.mk q a r ∈ vs ∧ x ∉ ready t q a) ∨
      Blocked t vs (child t c x) tr := by
  cases h with
  | here hit absent =>
    exact .inl ⟨_, _, _, _, _, _, rfl, rfl, hit, absent⟩
  | prior _ next =>
    exact .inr next

theorem pass {t : Machine} {vs : Std.HashSet LR.Veto} {q : Nat} {qs : List Position} {a : Nat}
    {tail : List Nat} {hist : Trace} {x : Move} {tr : List Move} (hit : x ∈ ready t q a)
    (bad : Blocked t vs ⟨(q, 0) :: qs, a :: tail, hist⟩ (x :: tr)) :
    Blocked t vs (child t ⟨(q, 0) :: qs, a :: tail, hist⟩ x) tr := by
  rcases blocked_step bad with ⟨_, _, _, _, _, _, eq, _, _, no⟩ | later
  · cases eq
    exact False.elim (no hit)
  · exact later

private theorem reduction {id : Nat} {i : Nat} {p : Rhs} {q : Nat} {qs : List (Nat × Nat)}
    {r : Nat} {rs : List (Nat × Nat)} {d : Nat} {tail : List Nat}
    (ok : m.Valid g) (slot : (catalog m.body)[id]? = some (i, p))
    (edge : m.t.goto q i = some d) (pop : ((r, 0) :: rs).drop p.length = (q, 0) :: qs)
    (test : tail.headD 3 ∉ m.bans r id) (rest : tail ≠ []) (input : m.Input tail) :
    m.Clear ((r, 0) :: rs) ((d, 0) :: (q, 0) :: qs) [] tail [.reduce id] := by
  intro more h bad
  cases tail with
  | nil =>
    contradiction
  | cons a xs =>
    rcases blocked_step bad with ⟨_, _, _, _, _, rule, eq, move, cut, no⟩ | next
    · simp only [List.nil_append, List.map_cons] at eq
      cases eq
      cases rule with
      | none =>
        contradiction
      | some j =>
        change Move.reduce id = .reduce j at move
        cases move
        apply False.elim
        apply test
        exact List.mem_filter.mpr ⟨input a (by simp), by simp [cut, no, Std.HashSet.contains_iff_mem]⟩
    · refine ⟨.reduce id :: h, ?_⟩
      simpa [child, transition, (ok.slot slot).1, pop, edge] using next

def Loaded (m : Model) : Val := fun tag u =>
  ∀ {q i d qs tail}, m.name q i = tag → q < m.rows → i < m.body.size →
    m.t.goto q i = some d → tail ≠ [] → m.Input (erase u ++ tail) → allows u tail →
    ∃ tr, Postorder m.body [.nt i] (erase u) tr ∧
      m.Clear ((q, 0) :: qs) ((d, 0) :: (q, 0) :: qs) (erase u) tail tr

private theorem walk (ok : m.Valid g) {q : Nat} {p : Rhs} {d : Nat} {rhs : Rhs} {u : Word}
    {qs : List (Nat × Nat)} {tail : List Nat}
    (row : q < m.rows) (domain : p.all m.symbol = true)
    (proj : m.project q p = some (d, rhs)) (seq : Seq m.Loaded rhs u)
    (rest : tail ≠ []) (input : m.Input (erase u ++ tail)) (test : allows u tail) :
    ∃ tr ds, Postorder m.body p (erase u) tr ∧
      ((d, 0) :: ds).drop p.length = (q, 0) :: qs ∧
      m.Clear ((q, 0) :: qs) ((d, 0) :: ds) (erase u) tail tr := by
  induction p generalizing q qs u rhs with
  | nil =>
    simp [project] at proj
    obtain ⟨rfl, rfl⟩ := proj
    cases seq
    exact ⟨[], qs, .nil, rfl, fun _ _ h => ⟨_, h⟩⟩
  | cons x xs ih =>
    obtain ⟨here, later⟩ := Bool.and_eq_true_iff.mp domain
    cases x with
    | any =>
      contradiction
    | tokens ids =>
      cases ids with
      | nil =>
        contradiction
      | cons a as =>
        cases edge : shift m.t q (m.code a) with
        | none =>
          simp [project, edge] at proj
        | some r =>
          cases next : m.project r xs with
          | none =>
            simp [project, edge, next] at proj
          | some pair =>
            obtain ⟨j, z⟩ := pair
            simp [project, edge, next] at proj
            obtain ⟨rfl, rfl⟩ := proj
            cases seq with
            | @cons _ _ u w read more =>
              obtain ⟨y, mem, rfl⟩ := read
              obtain ⟨x, ys, eq, letter, raw, same⟩ := token here mem
              cases eq
              rw [← same] at edge
              have enabled := (shift_move edge).1
              obtain ⟨r', e', bound⟩ := ok.next row letter enabled
              rw [edge] at e'
              cases e'
              rw [erase_append] at input ⊢
              have visible : erase [y] = [y] := by
                simp [erase, raw]
              rw [visible, List.append_assoc] at input
              have tailOK : m.Input (erase w ++ tail) :=
                fun x hit => input x (List.mem_append_right [y] hit)
              obtain ⟨tr, ds, tree, drop, clear⟩ := ih (qs := (q, 0) :: qs) bound later next more
                tailOK ((allows_append ..).mp test).2
              rw [visible]
              refine ⟨.shift :: tr, ds, .token mem tree, ?_, ?_⟩
              · rw [List.length_cons, ← List.drop_drop, drop]
                rfl
              intro log hist bad
              simp only [List.cons_append, List.nil_append, List.map_cons] at bad
              have blocked := pass enabled bad
              rw [(shift_move edge).2] at blocked
              exact clear log (Move.shift :: hist) blocked
    | nt i =>
      cases edge : m.t.goto q i with
      | none =>
        simp [project, edge] at proj
      | some r =>
        cases next : m.project r xs with
        | none =>
          simp [project, edge, next] at proj
        | some pair =>
          obtain ⟨j, z⟩ := pair
          simp [project, edge, next] at proj
          obtain ⟨rfl, rfl⟩ := proj
          cases seq with
          | @cons _ _ u w read more =>
            have size : i < m.body.size := by
              exact of_decide_eq_true here
            have bound := (ok.goto row size edge).1
            obtain ⟨left, right⟩ := (allows_append ..).mp test
            rw [erase_append, List.append_assoc] at input
            obtain ⟨tr, first, part⟩ := read (qs := qs) rfl row size edge (by simp [rest]) input left
            have tailOK : m.Input (erase w ++ tail) :=
              fun x hit => input x (List.mem_append_right (erase u) hit)
            obtain ⟨log, ds, tree, drop, clear⟩ := ih (qs := (q, 0) :: qs) bound later next more
              tailOK right
            rw [erase_append]
            refine ⟨(tr ++ log), ds, first.append tree, ?_, compose part clear⟩
            rw [List.length_cons, ← List.drop_drop, drop]
            rfl

theorem closed (ok : m.Valid g) : Closed g m.Loaded := by
  rintro j w ⟨rhs, mem, seq⟩ q i d qs tail rfl row size edge rest input test
  rw [(ok.goto row size edge).2] at mem
  obtain ⟨id, p, r, body, slot, proj, rfl⟩ := family_iff.mp mem
  obtain ⟨u, v, rfl, left, right⟩ := split_seq seq
  obtain rfl := literal_seq.mp right
  simp only [erase_append, erase_marks, List.append_nil] at input ⊢
  simp only [allows_append, erase_marks, List.nil_append, allows_marks] at test
  obtain ⟨tr, rs, tree, pop, part⟩ := walk (qs := qs) ok row (ok.slot slot).2 proj left rest input test.1
  have reduced := reduction ok slot edge pop test.2 rest (fun x h => input x (List.mem_append_right (erase u) h))
  refine ⟨tr ++ [.reduce id], by simpa using Postorder.node slot tree .nil, ?_⟩
  simpa using compose (by simpa using part : m.Clear _ _ (erase u) ([] ++ tail) tr) reduced

end RustyLR.Marked.Model
