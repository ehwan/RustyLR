import RustyLR.Grammar

/-! Position among equal productions, in one left-hand side. A pass that
    only preserves the set of alternatives can silently exchange two
    distinct occurrences. Use a single scan for wide rule families. -/
namespace RustyLR.Origins
open GrammarEvidence

deriving instance ReflBEq, LawfulBEq for Item
deriving instance ReflBEq, LawfulBEq for Production

def rank (rs : Array Production) (f : Production → Production) (i : Nat) (q : Production) :=
  (rs.toList.take i).countP fun r => f r == f q

private def scan (f : Production → Production) (seen : Std.HashMap Production Nat)
    (out : Array Nat) : List Production → Array Nat
  | [] => out
  | p :: ps =>
    let k := f p
    let n := seen.getD k 0
    scan f (seen.insert k (n + 1)) (out.push n) ps

def ranks (rs : Array Production) (f : Production → Production) : Array Nat :=
  scan f {} #[] rs.toList

private theorem scan_old {f : Production → Production} {seen : Std.HashMap Production Nat}
    {out : Array Nat} {i : Nat} (xs : List Production) (lt : i < out.size) :
    (scan f seen out xs)[i]? = out[i]? := by
  induction xs generalizing out seen with
  | nil =>
    rfl
  | cons x xs ih =>
    rw [scan, ih]
    · simp [Array.getElem?_push, lt, Nat.ne_of_lt lt]
    · simp
      omega

private theorem scan_new {f : Production → Production} {seen : Std.HashMap Production Nat}
    {out : Array Nat} {i : Nat} {q : Production} {xs : List Production} (h : xs[i]? = some q) :
    (scan f seen out xs)[out.size + i]? =
      some (seen.getD (f q) 0 + (xs.take i).countP fun r => f r == f q) := by
  induction xs generalizing i out seen with
  | nil =>
    simp at h
  | cons p ps ih =>
    cases i with
    | zero =>
      simp only [List.getElem?_cons_zero, Option.some.injEq] at h
      subst q
      rw [scan, scan_old ps (by simp)]
      simp
    | succ i =>
      rw [scan, show out.size + (i + 1) = (out.push (seen.getD (f p) 0)).size + i by
          simp
          omega, ih h]
      simp only [List.take_succ_cons, List.countP_cons, Std.HashMap.getD_insert]
      by_cases same : f p = f q
      all_goals simp [same]
      all_goals omega

theorem ranks_spec {rs : Array Production} {i : Nat} {q : Production} (atIndex : rs[i]? = some q)
    (f : Production → Production) : (ranks rs f)[i]? = some (rank rs f i q) := by
  simpa [ranks, rank] using scan_new (f := f) (seen := {}) (out := #[])
    (xs := rs.toList) (i := i) (q := q) (by simpa using atIndex)

private theorem rank_lt {rs : Array Production} {f : Production → Production} {i j : Nat}
    {p q : Production}
    (atIndex : rs[i]? = some p) (eq : f p = f q) (lt : i < j) :
    rank rs f i p < rank rs f j q := by
  have pref : rs.toList.take (i + 1) <+: rs.toList.take j := by
    simpa only [List.take_take, Nat.min_eq_left lt] using List.take_prefix (i + 1) (rs.toList.take j)
  have le := pref.countP_le (p := fun x => f x == f q)
  rw [List.take_add_one, Array.getElem?_toList, atIndex] at le
  simpa [rank, eq, Nat.lt_iff_add_one_le] using le

theorem rank_injective {rs : Array Production} {f : Production → Production} {i j : Nat}
    {p q : Production}
    (a : rs[i]? = some p) (b : rs[j]? = some q) (eq : f p = f q)
    (same : rank rs f i p = rank rs f j q) : i = j := by
  rcases Nat.lt_trichotomy i j with lt | rfl | gt
  · exact False.elim (Nat.ne_of_lt (rank_lt a eq lt) same)
  · rfl
  · exact False.elim (Nat.ne_of_lt (rank_lt b eq.symm gt) same.symm)

private def shell (p : Production) :=
  {p with rhs := p.rhs.map fun (x : Item) => {x with sym := 0}}

private theorem shell_project (f : Array Nat) (p : Production) :
    shell (key (project f p)) = shell (key p) := by
  by_cases h : p.action.startsWith "custom:" = true
  all_goals
    simp only [project, key, h, Bool.false_eq_true, ↓reduceIte, shell,
      Production.mk.injEq, and_true, Array.map_map, Function.comp_def]
    apply Array.map_congr_left
    intro a _
    split
    all_goals rfl

-- A blanked item retains every field except the symbol. Recover that
-- field at the same index from the list of child symbols.
private theorem items_eq {xs ys : Array Item}
    (items : xs.map (fun x => {x with sym := 0}) = ys.map (fun y => {y with sym := 0}))
    (syms : xs.map Item.sym = ys.map Item.sym) : xs = ys := by
  have len : xs.size = ys.size := by
    simpa using congrArg Array.size items
  apply Array.ext len
  intro i u v
  have a := congrArg (·[i]?) items
  have b := congrArg (·[i]?) syms
  simp [u, v] at a b
  revert a b
  cases xs[i]
  cases ys[i]
  simp
  grind

private theorem shell_injective {a b : Production} (header : shell a = shell b)
    (syms : a.rhs.map Item.sym = b.rhs.map Item.sym) : a = b := by
  cases a
  cases b
  simp only [shell, Production.mk.injEq] at header ⊢
  exact ⟨items_eq header.1 syms, header.2⟩

/-- Projection can erase terminal identities. Once the actual child
    symbols are known, the preimage's normalized key is unique. -/
theorem preimage_key {a b : Production} {f : Array Nat}
    (projected : key (project f a) = key (project f b))
    (syms : a.rhs.map Item.sym = b.rhs.map Item.sym) : key a = key b := by
  apply shell_injective
  · rw [← shell_project f, projected, shell_project]
  · simp only [key]
    split
    all_goals split
    all_goals simpa [Array.map_map, Function.comp_def] using syms

end RustyLR.Origins
