import RustyLR.Suffix.Rotation

/-! A closed graph lifts every optimized success. Its decisions can be
    recovered from the lifted path. Two distinct successes therefore
    still differ after lifting, even if pruning removed competing rules. -/
namespace RustyLR.Suffix.Refinement
open Encoding

variable {p : Model} {g : Graph} {q r : Frame} {a b : Site} {t : Symbol}
  {u d k : Nat} {xs ys zs : List Nat} {word : List Symbol} {ms : List Nat}

abbrev Stack (g : Graph) := Frames g (0, 0) [] []

private theorem top (h : Stack g q xs ys) : q ∈ tops g := by
  apply List.mem_eraseDups.mpr
  cases h with
  | bottom =>
    exact List.mem_cons_self
  | add edge =>
    exact List.mem_cons_of_mem (0, 0) (List.mem_map.mpr ⟨_, edge, rfl⟩)

private theorem action_of (ok : check p g = true) (s : Stack g q xs ys)
    (pos : b ∈ sites p.after q.2) (held : t ∈ p.tokens (token p.after b))
    (active : (findSite p q.1 b t).isSome = true) :
    ∃ a, a ∈ sites p.before q.1 ∧ token p.before a = t ∧ compatible p a b = true ∧
      ∀ o ∈ obligations p g q a b, ∃ e ∈ g, o = some e := by
  have all := List.all_eq_true.mp (Bool.and_eq_true_iff.mp ok).2
  have need (o : Option Edge) (mem : o ∈ (match findSite p q.1 b t with
      | none => []
      | some a => obligations p g q a b)) : ∃ e ∈ g, o = some e := by
    have from_top := all o (List.mem_flatMap.mpr ⟨q, top s, List.mem_flatMap.mpr
      ⟨b, pos, List.mem_flatMap.mpr ⟨t, held, mem⟩⟩⟩)
    obtain ⟨e, eq, present⟩ := (Option.any_eq_true ..).mp from_top
    exact ⟨e, List.contains_iff_mem.mp present, eq⟩
  cases e : findSite p q.1 b t with
  | none =>
    simp [e] at active
  | some a =>
    obtain ⟨mem, tok⟩ := List.mem_filter.mp (List.mem_of_find?_eq_some e)
    have found := List.find?_some e
    exact ⟨a, mem, beq_iff_eq.mp tok, found, fun o h => need o (by simpa [e])⟩

private def Shorter (p : Model) (g : Graph) (n : Nat) : Prop :=
  ∀ {q : Frame} {xs ys : List Nat} {b : Site} {t : Symbol} {word v : List Symbol} {path : List Site},
    Stack g q xs ys → b ∈ sites p.after q.2 → t ∈ p.tokens (token p.after b) →
    (findSite p q.1 b t).isSome = true → Related p word v → Run p.after b ys v path →
    path.length < n → Realizes p q.1 xs t word (decisions p.after (b :: path))

-- Both a shift and a goto can enter a list. It can start immediately,
-- or after a forced unit reduction initializing an optimized list.
private theorem entered {raw n : Nat} {v : List Symbol} {path : List Site} (s : Stack g q xs ys)
    (edge : ∃ e ∈ g, enter p q raw d = some e)
    (pos : b ∈ sites p.after d) (held : t ∈ p.tokens (token p.after b))
    (w : Related p word v) (h : Run p.after b (q.2 :: ys) v path)
    (len : path.length < n) (ih : Shorter p g n) :
    Realizes p raw (q.1 :: xs) t word (decisions p.after (b :: path)) := by
  obtain ⟨e, present, link⟩ := edge
  obtain ⟨z, found, rfl⟩ := Option.map_eq_some_iff.mp link
  have empty : Enter.Sound p (fun _ _ _ => none) n := by
    intro _ _ _ _ bad
    contradiction
  apply enterAt_sound p p.after.nonterms empty found len pos held w h
  intro c t' us vs rest le pc tc active inputs next
  exact ih (.add present s) pc tc active inputs next (by omega)

private theorem shifted {raw : Nat} {pop : Option Nat} (s : Stack g q xs ys)
    (old : op p.before a = .shift raw none) (new : op p.after b = .shift d pop)
    (ne : token p.after b ≠ eof) (step : shiftStack d pop (q.2 :: ys) = d :: zs)
    (ob : ∀ o ∈ obligations p g q a b, ∃ e ∈ g, o = some e)
    {next : Site} (pos : next ∈ sites p.after d) (held : t ∈ p.tokens (token p.after next))
    {n : Nat} {v : List Symbol} {path : List Site} (w : Related p word v)
    (h : Run p.after next zs v path)
    (len : path.length < n) (ih : Shorter p g n) :
    Realizes p raw (q.1 :: xs) t word (decisions p.after (next :: path)) := by
  simp only [obligations, old, new, beq_eq_false_iff_ne.mpr ne, Bool.false_eq_true, ite_false] at ob
  cases pop with
  | none =>
    cases step
    exact entered s (ob (enter p q raw d) List.mem_cons_self) pos held w h len ih
  | some n =>
    have all : (layer g q n).all (appendOK p g (0, 0) raw d n) = true := by
      apply Decidable.byContradiction
      intro bad
      obtain ⟨_, _, absurd⟩ := ob none (by simp [bad])
      contradiction
    apply append_sound s step (fun _ _ _ => rfl) all pos held
    intro r old _ prior eq enabled
    exact ih prior (by rwa [eq]) held enabled w h len

private theorem reduced {i j : Nat} (s : Stack g q xs ys)
    (pa : a ∈ sites p.before q.1) (pb : b ∈ sites p.after q.2)
    (old : op p.before a = .reduce i) (new : op p.after b = .reduce j)
    (width : (rule p.before i).2 = (rule p.after j).2)
    (step : reduce p.after b j ys = some (d, zs))
    (ob : ∀ o ∈ obligations p g q a b, ∃ e ∈ g, o = some e)
    {next : Site} (pos : next ∈ sites p.after d) (held : t ∈ p.tokens (token p.after next))
    {n : Nat} {v : List Symbol} {path : List Site} (w : Related p word v)
    (after : Run p.after next zs v path)
    (len : path.length < n) (ih : Shorter p g n) :
    ∃ z us, reduce p.before a i xs = some (z, us) ∧
      Realizes p z us t word (decisions p.after (next :: path)) := by
  obtain ⟨base, tail, drop, rfl, target⟩ := landing step
  rw [row_of pb] at drop
  obtain ⟨r, us, mem, rfl, before, sub⟩ := cut s drop (fun _ _ _ => rfl)
  simp only [obligations, old, new] at ob
  have candidate := ob _ (List.mem_flatMap.mpr ⟨r, mem, show
    (go p.before r.1 (rule p.before i).1).bind (fun v => enter p r v d) ∈ reduceEdges p i j r
    from by simp [reduceEdges, target]⟩)
  obtain ⟨e, edge, he⟩ := candidate
  obtain ⟨v, goA, link⟩ := Option.bind_eq_some_iff.mp he
  refine ⟨v, r.1 :: us, ?_, entered sub ⟨e, edge, link⟩ pos held w after len ih⟩
  simp only [reduce, row_of pa, width, before, goA]
  rfl

private theorem matched_shift {f : Option Nat} (ok : compatible p a b = true)
    (sh : op p.after b = .shift d f) : ∃ u, op p.before a = .shift u none := by
  cases e : op p.before a with
  | shift u k =>
    cases k
    all_goals simp_all [compatible]
  | reduce =>
    simp [compatible, e, sh] at ok

private theorem matched_reduction {j : Nat} (ok : compatible p a b = true)
    (red : op p.after b = .reduce j) :
    ∃ i, op p.before a = .reduce i ∧ (rule p.before i).2 = (rule p.after j).2 := by
  cases e : op p.before a with
  | shift _ k =>
    cases k
    all_goals simp [compatible, e, red] at ok
  | reduce i =>
    simp only [compatible, e, red, Bool.and_eq_true, beq_iff_eq] at ok
    exact ⟨i, rfl, ok.2.1⟩

private theorem run (ok : check p g = true) (n : Nat) : Shorter p g n := by
  induction n with
  | zero =>
    intro _ _ _ _ _ _ _ _ _ _ _ _ _ _ len
    omega
  | succ n ih =>
    intro q xs ys b t word v path s pos held active w h len
    obtain ⟨a, pa, ta, comp, ob⟩ := action_of ok s pos held active
    cases h with
    | finish sh endAt =>
      obtain ⟨raw, old⟩ := matched_shift comp sh
      have te : t = eof := by
        simpa [endAt, Model.tokens, eof] using held
      cases w
      exact ⟨a, [], pa, ta, .finish old (ta.trans te), prepend comp rfl⟩
    | @shift _ _ d k zs x v rest sh ne step px after =>
      obtain ⟨raw, old⟩ := matched_shift comp sh
      have real : token p.before a ≠ eof := by
        rw [ta]
        exact real_token held ne
      cases w with
      | @cons t' _ us _ next more =>
        rw [row_of pos] at step
        obtain ⟨y, path, py, ty, tail, marks⟩ :=
          shifted s old sh ne step ob px next more after (by simpa using len) ih
        refine ⟨a, y :: path, pa, ta, ?_, prepend comp marks⟩
        rw [← ty]
        exact .shift old real (by
            rw [row_of pa]
            rfl) py tail
    | @pop _ _ j d zs x v rest red step px retains after =>
      obtain ⟨i, old, width⟩ := matched_reduction comp red
      have next : t ∈ p.tokens (token p.after x) := by
        rwa [retains]
      obtain ⟨u, us, land, y, path, py, ty, tail, marks⟩ :=
        reduced s pa pos old red width step ob px next w after (by simpa using len) ih
      exact ⟨a, y :: path, pa, ta, .pop old land py (ty.trans ta.symm) tail, prepend comp marks⟩

def SameInput (p : Model) (x y : List Nat) : Prop :=
  Related p (x.map (0, ·) ++ [eof]) (y.map (0, ·) ++ [eof])

theorem represented (p : Model) (y : List Nat) : ∃ x, SameInput p x y := by
  induction y with
  | nil =>
    exact ⟨[], .cons (by simp [Model.tokens, eof]) .nil⟩
  | cons a ys ih =>
    obtain ⟨xs, rel⟩ := ih
    exact ⟨(p.classes[a]?.getD (a, [])).1 :: xs,
      .cons (by simp [Model.tokens, Model.preimages]) rel⟩

variable {s : Nat} {x y : List Nat} {l r : List Site}

/-- Lift any success, with its choices, for *every* representation of
    the same input in the old terminal partition. -/
theorem lift (ok : check p g = true) (w : SameInput p x y) (h : Accepts p.after s y l) :
    ∃ a, Accepts p.before s x a ∧ p.project a = decisions p.after l := by
  obtain ⟨b, bs, rfl, pos, start, success⟩ := h
  have member : (3, s) ∈ p.tokens (token p.after b) := by
    simp [start, Model.tokens]
  have enabled := every_at (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ok).1).2 pos member
  obtain ⟨a, rest, pa, ta, orig, marks⟩ :=
    run ok bs.length.succ .bottom pos member enabled w success (Nat.lt_succ_self bs.length)
  exact ⟨a :: rest, ⟨a, rest, rfl, pa, ta, orig⟩, marks⟩

theorem reflect_ambiguity (ok : check p g = true) (w : SameInput p x y)
    (a : Accepts p.after s y l) (b : Accepts p.after s y r) (ne : l ≠ r) :
    ∃ u v, Accepts p.before s x u ∧ Accepts p.before s x v ∧ u ≠ v := by
  obtain ⟨u, au, eu⟩ := lift ok w a
  obtain ⟨v, bv, ev⟩ := lift ok w b
  refine ⟨u, v, au, bv, ?_⟩
  intro same
  subst v
  exact ne (decisions_injective a b (eu.symm.trans ev))

theorem preserves (ok : check p g = true) (h : Unique p.before) : Unique p.after := by
  intro s w l r a b
  obtain ⟨x, rep⟩ := represented p w
  obtain ⟨u, hu, eu⟩ := lift ok rep a
  obtain ⟨v, hv, ev⟩ := lift ok rep b
  exact decisions_injective a b (eu.symm.trans (by rw [h hu hv, ev]))

end RustyLR.Suffix.Refinement
