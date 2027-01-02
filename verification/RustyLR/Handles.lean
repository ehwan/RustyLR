import RustyLR.Shortcut
import RustyLR.Postorder
import RustyLR.Early

/-! Relate completed LR handles to finite derivations over the original
    token identities. A stack invariant records the suffix forced by each
    kernel. Check the suffix on every push, including every possible goto.
    Neither the invariant nor the LR construction is assumed correct. -/
namespace RustyLR.Handles
open DFS Language

abbrev Labels := List (Option Atom)

structure Model where
  parser : Machine
  body : Grammar
  starts : Array Nat
  productions : Array (Nat × Rhs)
  tokens : Nat → List Nat
  eof : Nat
  columns : Nat
  required : Array Labels

namespace Model

def req (m : Model) (q : Nat) := m.required[q]?.getD []

def entry (i : Nat) : Nat := 4 * i + 6

/-- The caller supplies the concrete identity of each token, not just
    a representative of its class. EOF is separate. -/
inductive Input (m : Model) : List Nat → Word → Prop where
  | nil : Input m [] []
  | cons {a x : Nat} {as : List Nat} {xs : Word} : a < m.columns → a ≠ m.eof → x ∈ m.tokens a →
      Input m as xs → Input m (a :: as) (x :: xs)

def push (m : Model) (q : Nat) (x : Atom) (to : Position) : Bool :=
  to.2 == 0 && to.1 < m.required.size && (m.req to.1).isPrefixOf (some x :: m.req q)

def finish (m : Model) (q : Nat) : Bool :=
  (List.range m.starts.size).any fun i =>
    match m.starts[i]? with
    | none => false
    | some x =>
      [some (.nt x), some (.tokens [entry i]), none].isPrefixOf (m.req q)

def action (m : Model) (q a : Nat) : Move → Bool
  | .shift =>
    match (m.parser.lookup (q, 0) a).edge with
    | none => false
    | some e => e.append.isNone &&
      if a == m.eof then m.finish q else m.push q (.tokens (m.tokens a)) e.target
  | .reduce i =>
    match m.productions[i]? with
    | none => false
    | some (lhs, p) =>
      lhs < m.body.size &&
      m.parser.rule i == some (lhs, p.length) &&
      (p.reverse.map some).isPrefixOf (m.req q)

def validRow (m : Model) (q : Nat) : Bool :=
  (List.range m.columns).all (fun a =>
    (order (m.parser.lookup (q, 0) a).plan).all (m.action q a)) &&
  (List.range m.body.size).all (fun i =>
    match m.parser.goto q i with
    | none => true
    | some dest => m.push q (.nt i) (dest, 0))

def check (m : Model) : Bool :=
  m.productions == catalog m.body && 0 < m.required.size && m.eof < m.columns && (m.req 0).isPrefixOf [none] &&
    (List.range m.required.size).all m.validRow

/-- The implicit bottom has no label and produces no word. Each pushed
    frame remembers the derivation of its part of the consumed prefix.
    The left-to-right word order is opposite to stack order. -/
inductive Stack (m : Model) : List Position → Labels → Word → DFS.Trace → Prop where
  | bottom : Stack m [(0, 0)] [none] [] []
  | frame {d : Nat} {qs : List Position} {tags : Labels} {x : Atom} {u w : Word} {hist tr : Trace} :
      Stack m qs tags u hist → Postorder m.body [x] w tr →
      d < m.required.size → m.req d <+: some x :: tags →
      Stack m ((d, 0) :: qs) (some x :: tags) (u ++ w) (hist ++ tr)

variable {m : Model}

theorem top {q : Position} {qs : List Position} {tags : Labels} {u : Word} {hist : Trace}
    (ok : m.check = true)
    (stack : m.Stack (q :: qs) tags u hist) :
    q.2 = 0 ∧ q.1 < m.required.size ∧ m.req q.1 <+: tags := by
  cases stack with
  | bottom =>
    simp only [check, Bool.and_eq_true, decide_eq_true_eq, List.isPrefixOf_iff_prefix] at ok
    exact ⟨rfl, ok.1.1.1.2, ok.1.2⟩
  | frame _ _ lt req =>
    exact ⟨rfl, lt, req⟩

private theorem pushed {q : Nat} {qs : List Position} {tags : Labels} {x : Atom} {u w : Word}
    {d : Position} {hist tr : Trace}
    (ok : m.check = true) (stack : m.Stack ((q, 0) :: qs) tags u hist)
    (read : Postorder m.body [x] w tr) (edge : m.push q x d = true) :
    m.Stack (d :: (q, 0) :: qs) (some x :: tags) (u ++ w) (hist ++ tr) := by
  obtain ⟨d, j⟩ := d
  simp only [push, Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq, List.isPrefixOf_iff_prefix] at edge
  obtain ⟨⟨rfl, lt⟩, req⟩ := edge
  exact .frame stack read lt (req.trans (List.prefix_cons_inj (some x) |>.mpr (top ok stack).2.2))

private theorem pop {stack : List Position} {tags : Labels} {u : Word} {hist : Trace}
    (valid : m.Stack stack tags u hist)
    {xs : Rhs} (fits : xs.map some <+: tags) :
    ∃ b bs tail w v log tr, stack.drop xs.length = (b, 0) :: bs ∧
      m.Stack ((b, 0) :: bs) tail w log ∧ u = w ++ v ∧ hist = log ++ tr ∧
      Postorder m.body xs.reverse v tr := by
  induction xs generalizing stack tags u hist with
  | nil =>
    cases valid with
    | bottom =>
      exact ⟨0, [], [none], [], [], [], [], rfl, .bottom, rfl, rfl, .nil⟩
    | frame prior read lt req =>
      exact ⟨_, _, _, _, [], _, [], rfl, .frame prior read lt req, (List.append_nil _).symm,
        (List.append_nil _).symm, .nil⟩
  | cons x xs ih =>
    cases valid with
    | bottom =>
      simp [List.cons_prefix_cons] at fits
    | @frame d rest ys y u w hist tr base read _ _ =>
      simp only [List.map_cons, List.cons_prefix_cons, Option.some.injEq] at fits
      obtain ⟨rfl, h⟩ := fits
      obtain ⟨b, bs, tail, z, v, log, t, drop, s, rfl, rfl, p⟩ := ih base h
      refine ⟨b, bs, tail, z, v ++ w, log, t ++ tr, ?_, s, List.append_assoc .., List.append_assoc .., ?_⟩
      · simpa using drop
      rw [List.reverse_cons]
      exact p.append read

private theorem finished {q : Nat} {qs : List Position} {tags : Labels} {u : Word}
    {hist : Trace} (ok : m.check = true)
    (stack : m.Stack ((q, 0) :: qs) tags u hist) (finishOK : m.finish q = true) :
    ∃ j start w tr, m.starts[j]? = some start ∧ u = entry j :: w ∧
      hist = Move.shift :: tr ∧ Postorder m.body [.nt start] w tr := by
  obtain ⟨j, _, test⟩ := List.any_eq_true.mp finishOK
  split at test
  · contradiction
  rename_i x root
  have fit := (List.isPrefixOf_iff_prefix.mp test).trans (top ok stack).2.2
  cases stack with
  | bottom =>
    simp [List.cons_prefix_cons] at fit
  | frame prev child _ _ =>
    cases prev with
    | bottom =>
      simp [List.cons_prefix_cons] at fit
    | frame first token _ _ =>
      cases first with
      | frame =>
        simp [List.cons_prefix_cons] at fit
      | bottom =>
        simp only [List.cons_prefix_cons, Option.some.injEq] at fit
        obtain ⟨rfl, rfl, _⟩ := fit
        cases token with
        | token mem rest =>
          cases rest
          obtain rfl := List.mem_singleton.mp mem
          exact ⟨j, x, _, _, root, rfl, rfl, child⟩

private theorem empty_stack {t : Machine} {input : List Nat} {h tr : Trace} :
    ¬Exec t ⟨[], input, h⟩ tr := by
  intro live
  cases live with
  | done endOK =>
    simp [accepted] at endOK
  | step hit =>
    simp [moves, order] at hit

private theorem no_more {t : Machine} {q : List Position} {hist tr : Trace}
    (h : Exec t ⟨q, [], hist⟩ tr) : tr = [] := by
  cases h with
  | done =>
    rfl
  | step hit =>
    cases q
    all_goals simp [moves, order] at hit

/-- An enabled reduction has its exact right side at the top of the
    stack. A successful EOF shift can only finish the chosen start. -/
private theorem sound_from (ok : m.check = true) {q : Nat} {qs : List Position}
    {tags : Labels} {u : Word} {ks : List Nat} {xs : Word} {h hist log : Trace}
    (stack : m.Stack ((q, 0) :: qs) tags u hist) (spell : m.Input ks xs)
    (live : Exec m.parser ⟨(q, 0) :: qs, ks ++ [m.eof], h⟩ log) :
    ∃ j start w tr, m.starts[j]? = some start ∧ u ++ xs = entry j :: w ∧
      hist ++ log = Move.shift :: (tr ++ [.shift]) ∧ Postorder m.body [.nt start] w tr := by
  have all := ok
  simp only [check, Bool.and_eq_true, decide_eq_true_eq, List.all_eq_true, List.mem_range] at all
  induction log generalizing q qs tags u ks xs h hist with
  | nil =>
    cases live with
    | done endOK =>
      simp [accepted] at endOK
  | cons move log ih =>
    have front : ∃ a tail, ks ++ [m.eof] = a :: tail ∧ a < m.columns := by
      cases spell with
      | nil =>
        exact ⟨m.eof, [], rfl, all.1.1.2⟩
      | cons lt _ _ _ =>
        exact ⟨_, _, rfl, lt⟩
    obtain ⟨a, tail, input, lt⟩ := front
    rw [input] at live
    cases live with
    | step mem next =>
      have row := all.2 q (top ok stack).2.1
      have act := List.all_eq_true.mp (List.all_eq_true.mp
        (Bool.and_eq_true_iff.mp row).1 a (List.mem_range.mpr lt)) move mem
      cases move with
      | shift =>
        simp only [action] at act
        split at act
        · contradiction
        rename_i e edge
        obtain ⟨plain, go⟩ := Bool.and_eq_true_iff.mp act
        simp [child, transition, edge, Option.isNone_iff_eq_none.mp plain] at next
        cases spell with
        | nil =>
          simp only [List.nil_append, List.cons.injEq] at input
          obtain ⟨rfl, rfl⟩ := input
          obtain rfl := no_more next
          simp only [beq_self_eq_true, ↓reduceIte] at go
          obtain ⟨j, x, w, tr, root, eq, histEq, tree⟩ := finished ok stack go
          exact ⟨j, x, w, tr, root, by simpa using eq, by simp [histEq], tree⟩
        | @cons symbol x as rest _ ne valid more =>
          simp only [List.cons_append, List.cons.injEq] at input
          obtain ⟨rfl, rfl⟩ := input
          simp only [beq_iff_eq, ne, ↓reduceIte] at go
          have pushOk := pushed ok stack (.token valid .nil) go
          obtain ⟨off, _⟩ := Bool.and_eq_true_iff.mp go
          have eq : e.target = (e.target.1, 0) := by
            exact Prod.ext rfl (eq_of_beq (Bool.and_eq_true_iff.mp off).1)
          rw [eq] at next pushOk
          simpa [List.append_assoc] using ih pushOk more next
      | reduce id =>
        simp only [action] at act
        split at act
        · contradiction
        rename_i lhs p rule
        rw [eq_of_beq all.1.1.1.1] at rule
        simp only [Bool.and_eq_true, beq_iff_eq, decide_eq_true_eq,
          List.isPrefixOf_iff_prefix] at act
        obtain ⟨⟨lhsOK, size⟩, fit⟩ := act
        obtain ⟨b, bs, labels, w, v, past, tr, drop, base, word, mark, rhs⟩ :=
          pop stack (fit.trans (top ok stack).2.2)
        simp only [List.length_reverse, List.reverse_reverse] at drop rhs
        have go := List.all_eq_true.mp (Bool.and_eq_true_iff.mp (all.2 b (top ok base).2.1)).2
          lhs (List.mem_range.mpr lhsOK)
        cases edge : m.parser.goto b lhs with
        | none =>
          simp [child, transition, size, drop, edge] at next
          exact False.elim (empty_stack next)
        | some dest =>
          simp only [edge] at go
          have pushOk := pushed ok base (.node rule rhs .nil) go
          simp [child, transition, size, drop, edge] at next
          rw [← input] at next
          rw [word, mark]
          simpa [List.append_assoc] using ih pushOk spell next

theorem sound (ok : m.check = true) {ks xs : List Nat} {i : Nat} {log : Trace}
    (spell : m.Input ks (entry i :: xs))
    (run : Exec m.parser ⟨[(0, 0)], ks ++ [m.eof], []⟩ log) :
    ∃ start tr, m.starts[i]? = some start ∧ Postorder m.body [.nt start] xs tr ∧
      log = .shift :: (tr ++ [.shift]) := by
  obtain ⟨j, start, w, tr, declared, eq, order, tree⟩ := sound_from ok .bottom spell run
  simp only [List.nil_append, List.cons.injEq, entry] at eq
  obtain ⟨same, rfl⟩ := eq
  have : i = j := by
    omega
  subst j
  exact ⟨start, tr, declared, tree, order⟩

end Model

open Normalization

/-- The longest visible item supplies a candidate suffix. Augmented
    items also require that the stack below the virtual start is empty.
    Nothing in Model.sound assumes that these are genuine LR items. -/
private def suffixes (g : Values.Snapshot) (rs : Array (Nat × Rhs)) (items : Items) : Labels :=
  items.foldl (fun best (id, dot) =>
    match rs[id]? with
    | none => best
    | some (lhs, p) =>
      let bottom := if (g.ir.nts[lhs]?).any (·.name == "Augmented") then [none] else []
      let labels := (p.take dot).reverse.map some ++ bottom
      if labels.length > best.length then labels else best) []

def identities (g : Values.Snapshot) (s : Encoding.Source) (a : Nat) : List Nat :=
  if a < s.terminals then ((g.ir.classes[a]?).getD #[]).toList.map (fun i => 4 * i + 1)
  else if a == s.terminals then [2]
  else if a == s.terminals + 1 then [3]
  else [Model.entry (a - (s.terminals + 2))]

def fromBuilder (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) : Model :=
  let rs := (productions g.ir).map fun (i, p) => (i, p.rhs.toList.map (atom g.ir))
  ⟨control s raw.states, grammar g.ir, g.starts, rs, identities g s,
    s.terminals + 1, letters s, raw.items.map (suffixes g rs)⟩

def classify (g : Values.Snapshot) (x : Nat) : Nat := g.ir.owners[x]?.getD g.ir.other

def ordinary (g : Values.Snapshot) (xs : List Nat) := xs.map (classify g)
def spelled (xs : List Nat) : Word := xs.map fun x => 4 * x + 1

def partition (g : Values.Snapshot) (s : Encoding.Source) : Bool :=
  s.starts == g.starts.size && (List.range g.ir.owners.size).all fun i =>
    classify g i < s.terminals && (identities g s (classify g i)).contains (4 * i + 1)

def framed (g : Values.Snapshot) (s : Encoding.Source) (branch : Nat) (xs : List Nat) : Config :=
  ⟨[(0, 0)], (s.terminals + 2 + branch) :: (ordinary g xs ++ [s.terminals + 1]), []⟩

def ValidTokens (g : Values.Snapshot) (xs : List Nat) : Prop :=
  ∀ i ∈ xs, i < g.ir.owners.size

theorem classify_sound {g : Values.Snapshot} {s : Encoding.Source} {raw : Early.Raw}
    (ok : partition g s = true) {i : Nat} {xs : List Nat}
    (start : i < g.starts.size) (valid : ValidTokens g xs) :
    initial s i (ordinary g xs) = some (framed g s i xs) ∧
      (fromBuilder g s raw).Input ((s.terminals + 2 + i) :: ordinary g xs) (Model.entry i :: spelled xs) := by
  simp only [partition, Bool.and_eq_true, beq_iff_eq, List.all_eq_true, List.mem_range,
    decide_eq_true_eq, List.contains_iff_mem] at ok
  have cols : (ordinary g xs).all (· < s.terminals) = true := by
    apply List.all_eq_true.mpr
    intro a ha
    obtain ⟨x, hx, rfl⟩ := List.mem_map.mp ha
    exact decide_eq_true (ok.2 x (valid x hx)).1
  constructor
  · simp [initial, cols, ok.1, start, framed]
  · apply Model.Input.cons
    · change s.terminals + 2 + i < letters s
      unfold letters
      omega
    · change s.terminals + 2 + i ≠ s.terminals + 1
      omega
    · change Model.entry i ∈ identities g s (s.terminals + 2 + i)
      simp [identities, show ¬s.terminals + 2 + i < s.terminals by omega,
        show s.terminals + 2 + i ≠ s.terminals by omega, show s.terminals + 2 + i ≠ s.terminals + 1 by omega]
    clear cols
    induction xs with
    | nil =>
      exact .nil
    | cons x xs ih =>
      have hit := ok.2 x (valid x (by simp))
      apply Model.Input.cons
      · change classify g x < letters s
        unfold letters
        omega
      · change classify g x ≠ s.terminals + 1
        omega
      · exact hit.2
      exact ih fun y hy => valid y (by simp [hy])

def Valid (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) : Prop :=
  ∀ i xs, i < g.starts.size → ValidTokens g xs →
    let c := framed g s i xs
    initial s i (ordinary g xs) = some c ∧
      ∀ log, Exec (control s raw.states) c log →
        ∃ start tr, g.starts[i]? = some start ∧
          Postorder (grammar g.ir) [.nt start] (spelled xs) tr ∧ log = .shift :: (tr ++ [.shift])

def verify (g : Values.Snapshot) (s : Encoding.Source) (raw : Early.Raw) : Bool :=
  partition g s && (fromBuilder g s raw).check

theorem verify_sound {g : Values.Snapshot} {s : Encoding.Source} {raw : Early.Raw}
    (ok : verify g s raw = true) : Valid g s raw := by
  obtain ⟨owners, checked⟩ := Bool.and_eq_true_iff.mp ok
  intro i xs start valid
  obtain ⟨first, spell⟩ := classify_sound (raw := raw) owners start valid
  exact ⟨first, fun _ run => Model.sound checked spell run⟩

end RustyLR.Handles
