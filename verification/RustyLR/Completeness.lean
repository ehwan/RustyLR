import RustyLR.Handles
import RustyLR.LR

/-! Completeness of an LR table for finite grammar derivations.
    A demand (caller, nonterminal, lookahead set) is a promise to parse
    any word of that nonterminal and return to the caller's goto. Check
    all promises simultaneously, using FIRST sets only as upper bounds. -/
namespace RustyLR.Completeness
open DFS Language

structure First where
  terms : List Nat := []
  empty : Bool := false
  deriving Inhabited, BEq

def First.extend (f : First) (us : List Nat) :=
  if f.empty then f.terms ++ us else f.terms

def First.thenDo (f g : First) : First :=
  ⟨f.extend g.terms, f.empty && g.empty⟩

def First.begins (f : First) : List Nat → Prop
  | [] => f.empty = true
  | a :: _ => a ∈ f.terms

def First.below (f g : First) : Bool :=
  (!f.empty || g.empty) && f.terms.all g.terms.contains

theorem First.below_sound {a b : First} {xs : List Nat} (ok : a.below b = true)
    (h : a.begins xs) : b.begins xs := by
  simp only [below, Bool.and_eq_true, Bool.or_eq_true, List.all_eq_true, List.contains_iff_mem] at ok
  cases xs with
  | nil =>
    have ha : a.empty = true := by
      exact h
    simpa [ha, begins] using ok.1
  | cons x xs =>
    exact ok.2 x h

private theorem First.concat {a b : First} {xs ys : List Nat}
    (u : a.begins xs) (v : b.begins ys) : (a.thenDo b).begins (xs ++ ys) := by
  cases xs with
  | nil =>
    have h : a.empty = true := by
      exact u
    cases ys with
    | nil =>
      simpa [begins, thenDo, h] using v
    | cons =>
      simp [begins, thenDo, extend, h]
      exact .inr v
  | cons x xs =>
    change x ∈ a.extend b.terms
    unfold extend
    split
    · exact List.mem_append_left b.terms u
    · exact u

private theorem First.next {a : First} {xs us : List Nat} {y : Nat} {ys : List Nat}
    (u : a.begins xs)
    (v : y ∈ us) :
    ∃ t tail, xs ++ y :: ys = t :: tail ∧ t ∈ a.extend us := by
  cases xs with
  | nil =>
    have h : a.empty = true := by
      exact u
    exact ⟨y, ys, rfl, by simp [extend, h, v]⟩
  | cons x xs =>
    refine ⟨x, _, rfl, ?_⟩
    unfold extend
    split
    · exact List.mem_append_left us u
    · exact u

abbrev Requests := List (Nat × List Nat)

structure Chart where
  code : Nat → Nat
  first : Array First
  callers : Array Requests
  vetoes : Std.HashSet LR.Veto := ∅

namespace Chart

def head (c : Chart) (i : Nat) := c.first[i]?.getD {}
def sites (c : Chart) (i : Nat) := c.callers[i]?.getD []

def start (c : Chart) : Atom → First
  | .tokens ids => ⟨(ids.map c.code).eraseDups, false⟩
  | .nt i => c.head i
  | .any => {}

def suffix (c : Chart) : Rhs → First
  | [] => ⟨[], true⟩
  | x :: xs => (c.start x).thenDo (c.suffix xs)

def promises (c : Chart) (q i : Nat) (us : List Nat) :=
  us.isEmpty || (c.sites i).any fun (b, vs) => q == b && us.all vs.contains

end Chart

def ready (t : Machine) (q a : Nat) := order (t.lookup (q, 0) a).plan

def moveOf : Option Nat → Move
  | some id => .reduce id
  | none => .shift

/-- The prefix is fixed by this derivation. A veto on a different branch,
    symbol or production cannot explain the first missing transition. -/
inductive Blocked (t : Machine) (vs : Std.HashSet LR.Veto) : Config → Trace → Prop where
  | here {q a : Nat} {qs : List Position} {tail : List Nat} {h : Trace} {r : Option Nat}
      {tr : List Move} : LR.Veto.mk q a r ∈ vs → moveOf r ∉ ready t q a →
      Blocked t vs ⟨(q, 0) :: qs, a :: tail, h⟩ (moveOf r :: tr)
  | prior {c : Config} {m : Move} {tr : Trace} :
      m ∈ order (moves t c) → Blocked t vs (child t c m) tr →
      Blocked t vs c (m :: tr)

theorem Blocked.nonempty {t : Machine} {vs : List LR.Veto} {c : Config} {tr : Trace}
    (h : Blocked t (.ofList vs) c tr) : vs ≠ [] := by
  induction h with
  | here hit _ =>
    exact List.ne_nil_of_mem (List.contains_iff_mem.mp (Std.HashSet.mem_ofList.mp hit))
  | prior _ _ ih =>
    exact ih

theorem Blocked.excludes {t : Machine} {vs : Std.HashSet LR.Veto} {c : Config} {tr : Trace}
    (h : Blocked t vs c tr) :
    ¬Exec t c tr := by
  induction h with
  | here _ absent =>
    intro run
    cases run with
    | step hit =>
      exact absent hit
  | prior _ _ ih =>
    intro run
    cases run with
    | step _ next =>
      exact ih next

def Explained (t : Machine) (vs : Std.HashSet LR.Veto) (start : Config) (tr : Trace) : Prop :=
  Exec t start tr ∨ Blocked t vs start tr

/-- The continuation may already have failed later in the same tree.
    Prefixing an enabled move preserves that exact explanation. -/
def Live (t : Machine) (c : Chart) (stack : List Position) (input : List Nat) (tr : Trace) : Prop :=
  ∀ hist, Explained t c.vetoes ⟨stack, input, hist⟩ tr

variable {t : Machine} {c : Chart}

private theorem go {q : Nat} {qs : List Position} {a : Nat} {as : List Nat} {m : Move}
    {stack : List Position} {input : List Nat} {tr : Trace}
    (hit : m ∈ ready t q a)
    (next : ∀ h, child t ⟨(q, 0) :: qs, a :: as, h⟩ m = ⟨stack, input, m :: h⟩)
    (live : Live t c stack input tr) : Live t c ((q, 0) :: qs) (a :: as) (m :: tr) := by
  intro h
  rcases live (m :: h) with run | blocked
  · refine .inl (.step hit ?_)
    rw [next]
    exact run
  · refine .inr (.prior hit ?_)
    rw [next]
    exact blocked

def shift (t : Machine) (q a : Nat) : Option Nat :=
  match (t.lookup (q, 0) a).edge with
  | some e =>
    if (ready t q a).contains .shift && e.append.isNone && e.target.2 == 0 then some e.target.1
    else none
  | none => none

private theorem shift_live {q a d : Nat} {qs : List Position} {tail : List Nat} {tr : Trace}
    (ok : shift t q a = some d)
    (next : Live t c ((d, 0) :: (q, 0) :: qs) tail tr) :
    Live t c ((q, 0) :: qs) (a :: tail) (.shift :: tr) := by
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
  refine go hit ?_ next
  intro h
  simp [child, transition, edge, no]
  exact Prod.ext rfl off

def denied (t : Machine) (c : Chart) (q a : Nat) (id : Option Nat) : Bool :=
  c.vetoes.contains ⟨q, a, id⟩ && !(ready t q a).contains (moveOf id)

private theorem veto {q a : Nat} {qs : List Position} {tail : List Nat} {id : Option Nat}
    {tr : List Move} (h : denied t c q a id = true) :
    Live t c ((q, 0) :: qs) (a :: tail) (moveOf id :: tr) := by
  simp only [denied, Bool.and_eq_true, Std.HashSet.contains_iff_mem, Bool.not_eq_true'] at h
  exact fun _ => .inr (.here h.1 (by simpa using h.2))

def reduces (t : Machine) (c : Chart) (q id lhs len a : Nat) : Bool :=
  ((ready t q a).contains (.reduce id) && t.rule id == some (lhs, len)) ||
    denied t c q a (some id)

def path (t : Machine) (c : Chart) (id lhs len : Nat) (us : List Nat) :
    Nat → Rhs → Bool
  | q, [] => us.all (reduces t c q id lhs len)
  | q, .tokens (x :: xs) :: rest =>
    xs.all (fun y => c.code y == c.code x) &&
    match shift t q (c.code x) with
    | none => denied t c q (c.code x) none
    | some d => path t c id lhs len us d rest
  | q, .nt i :: rest =>
    c.promises q i ((c.suffix rest).extend us) &&
    match t.goto q i with
    | none => false
    | some d => path t c id lhs len us d rest
  | _, _ => false

def equation (t : Machine) (c : Chart) (id i : Nat) (p : Rhs) : Bool :=
  !p.contains Atom.any && (c.suffix p).below (c.head i) &&
    (c.sites i).all fun (q, us) => path t c id i p.length us q p

def complete (t : Machine) (c : Chart) (g : Grammar) : Bool :=
  let rs := catalog g
  (List.range rs.size).all fun id =>
    match rs[id]? with
    | none => false
    | some (i, p) => equation t c id i p

private theorem checked {g : Grammar} {id : Nat} {i : Nat} {p : Rhs} (ok : complete t c g = true)
    (slot : (catalog g)[id]? = some (i, p)) :
    Atom.any ∉ p ∧ (c.suffix p).below (c.head i) = true ∧
      ∀ entry ∈ c.sites i, path t c id i p.length entry.2 entry.1 p = true := by
  have checked := List.all_eq_true.mp ok id
    (List.mem_range.mpr (Array.getElem?_eq_some_iff.mp slot).choose)
  simp only [slot, equation, Bool.and_eq_true, Bool.not_eq_true', List.all_eq_true] at checked
  exact ⟨by simpa using checked.1.1, checked.1.2, fun pair => checked.2 pair⟩

theorem plain {g : Grammar} (ok : complete t c g = true) : Plain g := by
  intro i p h
  obtain ⟨id, slot⟩ := catalog_iff.mpr h
  exact (checked ok slot).1

/-- The stack can already contain a recognized prefix of the production.
    The hypothesis about dropping that prefix fixes its true caller. -/
def Walk (t : Machine) (c : Chart) (p : Rhs) (w : Word) (tr : Trace) : Prop :=
  (c.suffix p).begins (w.map c.code) ∧
  ∀ {id lhs len us q b dest qs bs a tail more},
    path t c id lhs len us q p = true →
    p.length ≤ len → ((q, 0) :: qs).drop (len - p.length) = (b, 0) :: bs →
    t.goto b lhs = some dest → a ∈ us →
    Live t c ((dest, 0) :: (b, 0) :: bs) (a :: tail) more →
    Live t c ((q, 0) :: qs) (w.map c.code ++ a :: tail) (tr ++ .reduce id :: more)

def Returns (t : Machine) (c : Chart) (i : Nat) (w : Word) (tr : Trace) : Prop :=
  (c.head i).begins (w.map c.code) ∧
  ∀ {q d us a stack tail more}, c.promises q i us = true → t.goto q i = some d → a ∈ us →
    Live t c ((d, 0) :: (q, 0) :: stack) (a :: tail) more →
    Live t c ((q, 0) :: stack) (w.map c.code ++ a :: tail) (tr ++ more)

private theorem returns {g : Grammar} {id : Nat} {i : Nat} {p : Rhs} {w : Word} {tr : Trace}
    (ok : complete t c g = true) (slot : (catalog g)[id]? = some (i, p))
    (walk : Walk t c p w tr) : Returns t c i w (tr ++ [.reduce id]) := by
  obtain ⟨_, head, all⟩ := checked ok slot
  refine ⟨First.below_sound head walk.1, ?_⟩
  intro q d us a stack tail more promised edge hit next
  simp only [Chart.promises, Bool.or_eq_true, List.isEmpty_iff, List.any_eq_true,
    Bool.and_eq_true, beq_iff_eq, List.all_eq_true, List.contains_iff_mem] at promised
  rcases promised with rfl | ⟨⟨b, vs⟩, h, rfl, subset⟩
  · contradiction
  · simp only [List.append_assoc, List.cons_append, List.nil_append]
    exact walk.2 (all (q, vs) h) (Nat.le_refl (List.length p)) (by simp) edge (subset a hit) next

private theorem pushed {xs : Rhs} {w : Word} {tr : Trace} {id lhs len : Nat} {us : List Nat}
    {q d b dest : Nat} {qs bs : List (Nat × Nat)} {a : Nat} {tail : List Nat} {more : Trace}
    (walk : Walk t c xs w tr)
    (ok : path t c id lhs len us d xs = true)
    (enough : xs.length + 1 ≤ len)
    (pop : ((q, 0) :: qs).drop (len - (xs.length + 1)) = (b, 0) :: bs)
    (resume : t.goto b lhs = some dest) (input : a ∈ us)
    (next : Live t c ((dest, 0) :: (b, 0) :: bs) (a :: tail) more) :
    Live t c ((d, 0) :: (q, 0) :: qs) (w.map c.code ++ a :: tail) (tr ++ .reduce id :: more) := by
  refine walk.2 ok (by omega) ?_ resume input next
  rw [show len - xs.length = len - (xs.length + 1) + 1 by omega, List.drop_succ_cons]
  exact pop

theorem walk {g : Grammar} (all : complete t c g = true) {p : Rhs} {w : Word} {tr : Trace}
    (tree : Postorder g p w tr) : Walk t c p w tr := by
  induction tree with
  | nil =>
    refine ⟨rfl, ?_⟩
    intro id lhs len us q b dest qs bs a tail more ok _ pop resume input next
    rcases Bool.or_eq_true_iff.mp (List.all_eq_true.mp ok a input) with enabled | cut
    · obtain ⟨yes, size⟩ := Bool.and_eq_true_iff.mp enabled
      simp only [List.length_nil, Nat.sub_zero] at pop
      refine go (List.contains_iff_mem.mp yes) ?_ next
      intro h
      simp [child, transition, eq_of_beq size, pop, resume]
    · exact veto cut
  | @token y ids xs w tr mem _ ih =>
    refine ⟨?_, ?_⟩
    · exact List.mem_eraseDups.mpr (List.mem_map.mpr ⟨y, mem, rfl⟩)
    intro id lhs len us q b dest qs bs a tail more ok enough pop resume input next
    cases ids with
    | nil =>
      contradiction
    | cons x rest =>
      obtain ⟨same, test⟩ := Bool.and_eq_true_iff.mp ok
      have eq : c.code y = c.code x := by
        rcases List.mem_cons.mp mem with rfl | later
        · rfl
        exact eq_of_beq (List.all_eq_true.mp same y later)
      simp only [List.map_cons, List.cons_append, eq]
      split at test
      · exact veto test
      · rename_i d edge
        exact shift_live edge (pushed ih test enough pop resume input next)
  | @node i p rule xs u w trace tr slot _ _ first ih =>
    have child := returns all slot first
    refine ⟨?_, ?_⟩
    · rw [Chart.suffix, List.map_append]
      exact First.concat child.1 ih.1
    intro id lhs len us q b dest qs bs a tail more ok enough pop resume input next
    obtain ⟨yes, test⟩ := Bool.and_eq_true_iff.mp ok
    split at test
    · contradiction
    rename_i d edge
    have after := pushed ih test enough pop resume input next
    obtain ⟨z, zs, head, hit⟩ := First.next (ys := tail) ih.1 input
    rw [List.map_append, List.append_assoc, head]
    rw [head] at after
    simpa [List.append_assoc] using child.2 yes edge hit after

def entry (t : Machine) (c : Chart) (eof first i : Nat) : Bool :=
  match shift t 0 first with
  | none => false
  | some q =>
    match t.goto q i with
    | none => false
    | some d => c.promises q i [eof] && (shift t d eof).isSome

theorem entry_sound {g : Grammar} {i first eof : Nat} {w : Word} {tr : Trace}
    (ok : complete t c g = true) (enabled : entry t c eof first i = true)
    (tree : Postorder g [.nt i] w tr) :
    Explained t c.vetoes ⟨[(0, 0)], first :: (w.map c.code ++ [eof]), []⟩
      (.shift :: (tr ++ [.shift])) := by
  unfold entry at enabled
  split at enabled
  · contradiction
  rename_i q beginStep
  split at enabled
  · contradiction
  rename_i dest resume
  obtain ⟨ask, endStep⟩ := Bool.and_eq_true_iff.mp enabled
  obtain ⟨final, finish⟩ := Option.isSome_iff_exists.mp endStep
  have last : Live t c [(final, 0), (dest, 0), (q, 0), (0, 0)] [] [] := by
    intro _
    exact .inl (.done rfl)
  cases tree with
  | node slot rhs empty =>
    cases empty
    have ret := (returns ok slot (walk ok rhs)).2 ask resume (by simp) (shift_live finish last)
    simp only [List.append_nil]
    exact shift_live beginStep ret []

end RustyLR.Completeness
