import RustyLR.Lookahead
import RustyLR.Suffix

/-! Project a slot path to the repository's existing per-token reduction
    traces. The converse would need predecessor and occurrence information. -/
namespace RustyLR.Suffix
open RustyLR Encoding

abbrev Trace := List (Symbol × List Nat)

def project (m : Source) : List Site → Trace
  | [] => []
  | a :: rest =>
    match op m a, project m rest with
    | .shift _ _, tail => (token m a, []) :: tail
    | .reduce i, (t, ids) :: tail => (t, i :: ids) :: tail
    | .reduce _, [] => []

private def Realizes (m : Source) (q : Nat) (xs : List Nat) (t : Symbol)
    (ids : List Nat) (rest : Trace) : Prop :=
  ∃ a path, a ∈ sites m q ∧ token m a = t ∧ Run m a xs (rest.map Prod.fst) path ∧
    project m (a :: path) = (t, ids) :: rest

variable {m : Source} {l : Lookahead.Model} {q p : Nat} {xs ys : List Nat}
  {t : Symbol} {o : Op} {ids : List Nat} {rest : Trace}

private theorem slot (mem : (t, o) ∈ actions m q) :
    ∃ a ∈ sites m q, token m a = t ∧ op m a = o := by
  obtain ⟨i, hi, h⟩ := List.getElem_of_mem mem
  refine ⟨(q, i), List.mem_map.mpr ⟨i, List.mem_range.mpr hi, rfl⟩, ?_⟩
  simp [token, op, action, List.getElem?_eq_getElem hi, h]

theorem drop_pop {k : Nat} (pop : Lookahead.Pop l k q xs p ys) :
    (q :: xs).drop k = p :: ys := by
  induction pop with
  | zero =>
    rfl
  | step _ _ ih =>
    exact ih

private theorem prepend (rows : l.rows = m.states) (rules : l.rules = m.rules)
    (plan : Lookahead.Plan l true t (p :: ys) q xs ids)
    (tail : Realizes m p ys t [] rest) : Realizes m q xs t ids rest := by
  induction plan with
  | shift _ landed =>
    cases landed
    exact tail
  | @reduce q xs b zs i d ids mem pop step _ ih =>
    obtain ⟨x, path, pos, held, run, trace⟩ := ih
    have act : (t, Op.reduce i) ∈ actions m q := by
      simp only [Lookahead.Model.ids, Lookahead.enabled, rows, ite_true] at mem
      obtain ⟨r, hr, yes⟩ := List.mem_flatMap.mp mem
      split at yes
      · rename_i same
        exact List.mem_append_right _ (List.mem_flatMap.mpr
          ⟨r, hr, List.mem_map.mpr ⟨i, yes, by simp [eq_of_beq same]⟩⟩)
      · contradiction
    obtain ⟨a, ha, ta, oa⟩ := slot act
    have land : reduce m a i xs = some (d, b :: zs) := by
      have row : a.1 = q := by
        obtain ⟨_, _, rfl⟩ := List.mem_map.mp ha
        rfl
      have drop := drop_pop pop
      simp only [Lookahead.Model.meta, rules] at drop step
      simp only [Lookahead.Model.go, rows] at step
      simp only [reduce, row, rule, drop, go, step]
      rfl
    exact ⟨a, x :: path, ha, ta, .pop oa land pos (held.trans ta.symm) run,
      by rw [project, oa, trace]⟩

private def Complete : List Symbol → Prop
  | [] => False
  | [u] => u = eof
  | u :: v :: us => u ≠ eof ∧ Complete (v :: us)

private theorem shifted {e : Shift} {stack next : List Nat}
    (step : Lookahead.afterShift e stack next) :
    ∃ zs, next = e.dst :: zs ∧ shiftStack e.dst (appendPop e.fold) stack = e.dst :: zs := by
  have append {d k : Nat} (h : next = stack.drop k ∧ next.head? = some d) :
      ∃ zs, next = d :: zs ∧ stack.drop k = d :: zs := by
    obtain ⟨rfl, head⟩ := h
    cases he : stack.drop k
    all_goals simp_all
  obtain ⟨t, d, b, ⟨f⟩⟩ := e
  -- Match the array literals in afterShift by their length and tag.
  match f with
  | [2, _, k] | [3, _, k] =>
    exact append (k := k) (d := d) step
  | [] | [_] | [_, _] | [0, _, _] | [1, _, _] | [_ + 4, _, _] | _ :: _ :: _ :: _ :: _ =>
    exact ⟨stack, step, rfl⟩

private theorem lift_run (rows : l.rows = m.states) (rules : l.rules = m.rules)
    {final : List Nat}
    (run : Lookahead.Run l true ((t, ids) :: rest) (q :: xs) final)
    (shape : Complete (t :: rest.map Prod.fst)) : Realizes m q xs t ids rest := by
  induction rest generalizing t ids q xs
  all_goals
    obtain ⟨p, ys, e, next, plan, mem, et, step, more⟩ := run
    apply prepend rows rules plan
    have act : (t, Op.shift e.dst (appendPop e.fold)) ∈ actions m p := by
      rw [rows] at mem
      exact List.mem_append_left _ (List.mem_map.mpr ⟨e, by simpa using mem, by simp [et]⟩)
    obtain ⟨a, ha, ta, oa⟩ := slot act

  case nil =>
    exact ⟨a, [], ha, ta, .finish oa (ta.trans shape), by simp [project, oa, ta]⟩
  case cons z rest ih =>
    obtain ⟨u, is⟩ := z
    obtain ⟨zs, rfl, after⟩ := shifted step
    obtain ⟨ne, last⟩ := shape
    obtain ⟨b, path, hb, tb, go, out⟩ := ih more last
    refine ⟨a, b :: path, ha, ta, ?_, by rw [project, oa, ta, out]⟩
    simp only [List.map_cons, ← tb]
    have row : a.1 = p := by
      obtain ⟨_, _, rfl⟩ := List.mem_map.mp ha
      rfl
    rw [← row] at after
    exact .shift oa (ta ▸ ne) after hb go

private theorem complete_input (t : Symbol) (ne : t ≠ eof) (word : List Nat) :
    Complete (t :: (word.map (0, ·) ++ [eof])) := by
  induction word generalizing t with
  | nil =>
    exact ⟨ne, rfl⟩
  | cons a _ ih =>
    exact ⟨ne, ih (0, a) (by simp [eof])⟩

/-- Keep the existing predecessor check. The slot machine can execute
    every successful annotated trace on the same expanded resolved rows. -/
theorem embeds (rows : l.rows = m.states) (rules : l.rules = m.rules)
    {start : Nat} {word : List Nat} {input : Trace} {final : List Nat}
    (shape : input.map Prod.fst = (3, start) :: (word.map (0, ·) ++ [eof]))
    (run : Lookahead.Run l true input [0] final) :
    ∃ path, Accepts m start word path ∧ project m path = input := by
  cases input with
  | nil =>
    contradiction
  | cons pair rest =>
    obtain ⟨u, ids⟩ := pair
    obtain ⟨rfl, h⟩ := List.cons.inj shape
    -- The virtual start precedes the word and its single EOF.
    have complete : Complete ((3, start) :: rest.map Prod.fst) := by
      rw [h]
      apply complete_input
      simp [eof]
    obtain ⟨a, path, mem, held, accepted, trace⟩ := lift_run rows rules run complete
    rw [h] at accepted
    exact ⟨a :: path, ⟨a, path, rfl, mem, held, accepted⟩, trace⟩

/-- The existing model records rule IDs. Two duplicate occurrences of
    one rule project to the same ID, so the slot theorem is stronger. -/
theorem unique_traces (unique : Unique m) (rows : l.rows = m.states)
    (rules : l.rules = m.rules) {start : Nat} {word : List Nat}
    {x y : Trace} {a b : List Nat}
    (sx : x.map Prod.fst = (3, start) :: (word.map (0, ·) ++ [eof]))
    (sy : y.map Prod.fst = (3, start) :: (word.map (0, ·) ++ [eof]))
    (left : Lookahead.Run l true x [0] a) (right : Lookahead.Run l true y [0] b) : x = y := by
  obtain ⟨p, hp, rfl⟩ := embeds rows rules sx left
  obtain ⟨q, hq, rfl⟩ := embeds rows rules sy right
  rw [unique hp hq]

end RustyLR.Suffix
