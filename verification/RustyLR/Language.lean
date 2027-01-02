import RustyLR.Grammar

/-! Language of the grammar before conflict resolution, over *original*
    terminal IDs. A valuation is closed when applying any production to
    words it contains cannot add a word. Quantifying over all such
    valuations gives the least solution, including for nullable cycles. -/
namespace RustyLR.Language

abbrev Word := List Nat
abbrev Val := Nat → Word → Prop

inductive Atom where
  | nt (i : Nat)
  | tokens (ids : List Nat)
  | any
  deriving DecidableEq, Repr, Inhabited, Ord, Hashable

abbrev Rhs := List Atom
abbrev Family := List Rhs
abbrev Grammar := Array Family

def rules (g : Grammar) (i : Nat) : Family := g[i]?.getD []

def atom (s : GrammarEvidence.Snapshot) (x : GrammarEvidence.Item) : Atom :=
  if x.sym % 4 == 0 then .nt (x.sym / 4)
  else if x.sym % 4 == 1 then
    .tokens (((s.classes[x.sym / 4]?).getD #[]).toList.map fun i => 4 * i + 1)
  else .tokens [x.sym]

def grammar (s : GrammarEvidence.Snapshot) : Grammar :=
  s.nts.map fun n => n.rules.toList.map fun p => p.rhs.toList.map (atom s)

def Reads (v : Val) : Atom → Word → Prop
  | .nt i, w => v i w
  | .tokens ids, w => ∃ i ∈ ids, w = [i]
  | .any, _ => True

inductive Seq (v : Val) : Rhs → Word → Prop
  | nil : Seq v [] []
  | cons {x : Atom} {xs : Rhs} {u w : Word} : Reads v x u → Seq v xs w → Seq v (x :: xs) (u ++ w)

def Holds (v : Val) (ps : Family) (w : Word) : Prop := ∃ p ∈ ps, Seq v p w

def Closed (g : Grammar) (v : Val) : Prop :=
  ∀ i w, Holds v (rules g i) w → v i w

def Derives (g : Grammar) (i : Nat) (w : Word) : Prop :=
  ∀ v, Closed g v → v i w

def Includes (a b : Grammar) (i j : Nat) : Prop :=
  ∀ w, Derives a i w → Derives b j w

def Same (a b : Grammar) (i j : Nat) : Prop :=
  ∀ w, Derives a i w ↔ Derives b j w

theorem Seq.mono {v u : Val} (le : ∀ i w, v i w → u i w)
    {xs : Rhs} {w : Word} (s : Seq v xs w) : Seq u xs w := by
  induction s with
  | nil =>
    exact .nil
  | @cons x _ _ _ read _ ih =>
    refine .cons ?_ ih
    cases x with
    | nt i =>
      exact le i _ read
    | _ =>
      exact read

theorem Holds.mono {v u : Val} (le : ∀ i w, v i w → u i w)
    {ps : Family} {w : Word} (h : Holds v ps w) : Holds u ps w :=
  let ⟨p, mem, s⟩ := h
  ⟨p, mem, s.mono le⟩

theorem least_closed (g : Grammar) : Closed g (Derives g) := by
  intro i w h v closed
  exact closed i w (h.mono fun _ _ child => child v closed)

theorem derives_iff {g : Grammar} {i : Nat} {w : Word} :
    Derives g i w ↔ Holds (Derives g) (rules g i) w := by
  refine ⟨fun h => h (fun j u => Holds (Derives g) (rules g j) u) ?_, least_closed g i w⟩
  exact fun _ _ h => h.mono (least_closed g)

/-- Explicit tree height. A derivation at height n+1 can only use
    children of height at most n. No finite height is fixed by the verifier. -/
def bounded (g : Grammar) : Nat → Val
  | 0 => fun _ _ => False
  | n + 1 => fun i => Holds (bounded g n) (rules g i)

private theorem grow {g : Grammar} {m n : Nat} (le : m ≤ n) :
    ∀ i w, bounded g m i w → bounded g n i w := by
  induction m generalizing n with
  | zero =>
    exact fun _ _ h => False.elim h
  | succ m ih =>
    cases n with
    | zero =>
      omega
    | succ n =>
      exact fun _ _ h => Holds.mono (ih (by omega)) h

private theorem finite_seq {g : Grammar} {p : Rhs} {w : Word}
    (s : Seq (fun i u => ∃ n, bounded g n i u) p w) :
    ∃ n, Seq (bounded g n) p w := by
  induction s with
  | nil =>
    exact ⟨0, .nil⟩
  | @cons x _ _ _ h _ ih =>
    obtain ⟨m, tail⟩ := ih
    cases x with
    | nt i =>
      obtain ⟨n, head⟩ := h
      exact ⟨max n m, .cons (x := .nt i) (grow (Nat.le_max_left n m) i _ head)
        (tail.mono (grow (Nat.le_max_right n m)))⟩
    | _ =>
      exact ⟨m, .cons h tail⟩

theorem finite_iff {g : Grammar} {i : Nat} {w : Word} :
    Derives g i w ↔ ∃ n, bounded g n i w := by
  constructor
  · intro d
    apply d
    rintro j u ⟨p, mem, s⟩
    obtain ⟨n, t⟩ := finite_seq s
    exact ⟨n + 1, p, mem, t⟩
  · rintro ⟨n, h⟩
    induction n generalizing i w with
    | zero =>
      contradiction
    | succ n ih =>
      exact least_closed g i w (Holds.mono (fun _ _ => ih) h)

theorem Seq.append {v : Val} {xs ys : Rhs} {u w : Word} (a : Seq v xs u) (b : Seq v ys w) :
    Seq v (xs ++ ys) (u ++ w) := by
  induction a with
  | nil =>
    exact b
  | cons read _ ih =>
    simpa only [List.cons_append, List.append_assoc] using Seq.cons read ih

theorem single {v : Val} {x : Atom} {w : Word} : Holds v [[x]] w ↔ Reads v x w := by
  constructor
  · rintro ⟨p, h, s⟩
    obtain rfl := List.mem_singleton.mp h
    cases s with
    | cons h rest =>
      cases rest
      simpa using h
  · intro h
    exact ⟨[x], by simp, by simpa using Seq.cons h .nil⟩

/- The left side can be a rectangle of terminal classes. Keep all right
   alternatives that admit the current symbol before checking the suffix.
   Group tokens by identical residual alternatives. A partition of the
   alphabet never needs the same suffix twice at a given position. -/
def suffixes (accept : Atom → Bool) (ys : Family) : Family :=
  ys.filterMap fun
    | [] => none
    | x :: xs => if accept x then some xs else none

def subsumes (x y : Atom) : Bool :=
  match x, y with
  | _, .any => true
  | .tokens a, .tokens b => a.all b.contains
  | a, b => a == b

private def residuals (x : Atom) (ys : Family) : List Family :=
  match x with
  | .tokens ids => (ids.map fun i => suffixes (subsumes (.tokens [i])) ys).eraseDups
  | _ => [suffixes (subsumes x) ys]

-- In a target grammar classes are disjoint. The lengths of distinct
-- residuals therefore sum to at most the previous family size. Share a
-- finite allowance even for overlapping sets in a malformed proposal.
private def cover : Rhs → Family → Nat → Bool
  | [], ys, _ => ys.contains []
  | x :: xs, ys, budget =>
    !ys.isEmpty && budget != 0 && (ys.contains (x :: xs) ||
      (let groups := residuals x ys
       let total := (groups.map List.length).sum
       groups.all fun zs => cover xs zs (budget * zs.length / total)))

def covers (xs : Rhs) (ys : Family) := cover xs ys (4 * ys.length)

def subset (xs ys : Family) : Bool :=
  xs == ys || xs.all fun x => covers x ys

private theorem subsumes_sound {v : Val} {x y : Atom} {w : Word}
    (ok : subsumes x y = true) (h : Reads v x w) : Reads v y w := by
  cases y with
  | any =>
    trivial
  | nt j =>
    cases x
    all_goals simp_all [subsumes, Reads]
  | tokens ids =>
    cases x
    all_goals simp [subsumes, Reads] at ok h ⊢
    obtain ⟨i, hi, rfl⟩ := h
    exact ⟨i, ok i hi, rfl⟩

private theorem suffixes_sound {v : Val} {x : Atom} {xs : Rhs} {ys : Family} {u w : Word}
    (read : Reads v x u) (mem : xs ∈ suffixes (subsumes x) ys) (more : Seq v xs w) :
    Holds v ys (u ++ w) := by
  obtain ⟨_ | ⟨y, ys'⟩, h, eq⟩ := List.mem_filterMap.mp mem
  · contradiction
  simp only at eq
  split at eq
  · cases eq
    exact ⟨(y :: xs), h, .cons (subsumes_sound (by assumption) read) more⟩
  · contradiction

private theorem cover_sound {v : Val} {p : Rhs} {ys : Family} {w : Word} {n : Nat}
    (ok : cover p ys n = true)
    (s : Seq v p w) : Holds v ys w := by
  induction s generalizing ys n with
  | nil =>
    exact ⟨[], List.contains_iff_mem.mp ok, .nil⟩
  | @cons x xs u w read more ih =>
    simp only [cover, Bool.and_eq_true, Bool.or_eq_true, List.contains_iff_mem] at ok
    rcases ok.2 with mem | h
    · exact ⟨(x :: xs), mem, .cons read more⟩
    have one {y : Atom} (hit : suffixes (subsumes y) ys ∈ residuals x ys)
        (rd : Reads v y u) : Holds v ys (u ++ w) := by
      obtain ⟨_, mem, tail⟩ := ih (List.all_eq_true.mp h (suffixes (subsumes y) ys) hit)
      exact suffixes_sound rd mem tail
    cases x with
    | tokens ids =>
      obtain ⟨i, hi, rfl⟩ := read
      exact one (y := .tokens [i]) (List.mem_eraseDups.mpr
        (List.mem_map.mpr ⟨i, hi, rfl⟩)) ⟨i, by simp, rfl⟩
    | nt i =>
      exact one (y := .nt i) (by simp [residuals]) read
    | any =>
      exact one (y := .any) (by simp [residuals]) read

theorem covers_sound {v : Val} {p : Rhs} {ys : Family} {w : Word} (ok : covers p ys = true)
    (s : Seq v p w) :
    Holds v ys w := cover_sound ok s

theorem subset_sound {v : Val} {xs ys : Family} {w : Word} (ok : subset xs ys = true)
    (h : Holds v xs w) : Holds v ys w := by
  rcases Bool.or_eq_true_iff.mp ok with same | valid
  · rwa [← eq_of_beq same]
  obtain ⟨p, mem, s⟩ := h
  exact covers_sound (List.all_eq_true.mp valid p mem) s

end RustyLR.Language
