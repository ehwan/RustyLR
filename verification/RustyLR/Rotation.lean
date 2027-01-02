import RustyLR.Interpretation

/-! Moving recursion from the right end of a repetition to the left
    changes the height of derivations and can change infinitely many
    stack shapes. Relate both grammars through their nonempty lists. -/
namespace RustyLR.Language

structure Repeat where
  item : Atom
  separator : Rhs

def Repeat.left (r : Repeat) (i : Nat) : Family :=
  [[r.item], .nt i :: (r.separator ++ [r.item])]

def Repeat.right (r : Repeat) (i : Nat) : Family :=
  [[r.item], r.item :: (r.separator ++ [.nt i])]

def Repeat.matches (r : Repeat) (i : Nat) (ps : Family) : Bool :=
  ps == r.left i || ps == r.right i

inductive Chain (v : Val) (r : Repeat) : Word → Prop where
  | one {w : Word} : Reads v r.item w → Chain v r w
  | snoc {u s w : Word} : Chain v r u → Seq v r.separator s → Reads v r.item w →
      Chain v r (u ++ (s ++ w))

theorem Chain.prepend {v : Val} {r : Repeat} {x s w : Word}
    (item : Reads v r.item x) (sep : Seq v r.separator s) (tail : Chain v r w) :
    Chain v r (x ++ (s ++ w)) := by
  induction tail with
  | one last =>
    exact .snoc (.one item) sep last
  | snoc _ mid last ih =>
    simpa only [List.append_assoc] using Chain.snoc ih mid last

private theorem singleton_seq {v : Val} {x : Atom} {w : Word} :
    Seq v [x] w ↔ Reads v x w := by
  simpa [Holds] using (single (v := v) (x := x) (w := w))

private theorem chain_le {v : Val} {r : Repeat} {g : Grammar} {i : Nat}
    (closed : Closed g v) (matchRule : r.matches i (rules g i) = true) :
    ∀ w, Chain v r w → v i w := by
  simp only [Repeat.matches, Bool.or_eq_true, beq_iff_eq] at matchRule
  have one {w} (rd : Reads v r.item w) : v i w := by
    apply closed
    exact ⟨[r.item], by
        rcases matchRule with h | h
        all_goals simp [h, Repeat.left, Repeat.right],
      singleton_seq.mpr rd⟩
  intro w chain
  rcases matchRule with left | right
  · induction chain with
    | one item =>
      exact one item
    | snoc _ sep last ih =>
      apply closed
      rw [left]
      exact ⟨_, List.mem_cons_of_mem [r.item] (List.mem_singleton_self _),
        .cons (x := .nt i) ih (sep.append (singleton_seq.mpr last))⟩
  · have step {u s z} (hd : Reads v r.item u) (sep : Seq v r.separator s)
        (rest : v i z) : v i (u ++ (s ++ z)) := by
      apply closed
      rw [right]
      exact ⟨_, List.mem_cons_of_mem [r.item] (List.mem_singleton_self _),
        .cons hd (sep.append ((singleton_seq (x := .nt i) (v := v)).mpr rest))⟩

    -- Induct on the prefix, retaining the right to attach a continuation.
    suffices v i w ∧ ∀ s z, Seq v r.separator s → v i z → v i (w ++ (s ++ z)) from this.1
    induction chain with
    | one item =>
      exact ⟨one item, fun _ _ => step item⟩
    | @snoc u s w _ sep item ih =>
      constructor
      · exact ih.2 s w sep (one item)
      · intro t z mid tail
        have rest := step item mid tail
        simpa only [List.append_assoc] using ih.2 s (w ++ (t ++ z)) sep rest

def tighten (v : Val) (rs : Nat → Option Repeat) (i : Nat) : Word → Prop :=
  match rs i with
  | some r => Chain v r
  | none => v i

private theorem read_mono {u v : Val} (le : ∀ i w, u i w → v i w)
    {x : Atom} {w : Word} (read : Reads u x w) : Reads v x w := by
  cases x with
  | nt i =>
    exact le i w read
  | _ =>
    exact read

private theorem chain_closed {u v : Val} {i : Nat} {r : Repeat} {ps : Family}
    (le : ∀ j w, u j w → v j w) (here : u i = Chain v r)
    (matchRule : r.matches i ps = true) {w : Word} (h : Holds u ps w) : u i w := by
  rw [here]
  obtain ⟨p, hp, s⟩ := h
  simp only [Repeat.matches, Bool.or_eq_true, beq_iff_eq] at matchRule
  rcases matchRule with rfl | rfl
  all_goals simp only [Repeat.left, Repeat.right, List.mem_cons, List.not_mem_nil, or_false] at hp
  all_goals rcases hp with rfl | rfl
  · exact .one (read_mono le (singleton_seq.mp s))
  · cases s with
    | cons front tail =>
      obtain ⟨_, _, rfl, mid, last⟩ := split_seq tail
      refine .snoc ?_ (mid.mono le) (read_mono le (singleton_seq.mp last))
      rw [← here]
      exact front
  · exact .one (read_mono le (singleton_seq.mp s))
  · cases s with
    | cons first tail =>
      obtain ⟨_, _, rfl, mid, last⟩ := split_seq tail
      exact .prepend (read_mono le first) (mid.mono le)
        (by
            rw [← here]
            exact singleton_seq.mp last)

def rotated (a b : Grammar) (rs : Nat → Option Repeat) (i : Nat) : Bool :=
  match rs i with
  | none => rules a i == rules b i
  | some r => r.matches i (rules a i) && r.matches i (rules b i)

private theorem transfer {a b : Grammar} {rs : Nat → Option Repeat}
    (ok : ∀ i, rotated a b rs i = true) {v : Val} (c : Closed b v) :
    Closed a (tighten v rs) ∧ ∀ i w, tighten v rs i w → v i w := by
  have le : ∀ i w, tighten v rs i w → v i w := by
    intro i
    have row_ok := ok i
    cases eq : rs i with
    | none =>
      simp [tighten, eq]
    | some r =>
      simp only [rotated, eq, Bool.and_eq_true] at row_ok
      simp only [tighten, eq]
      exact chain_le c row_ok.2
  refine ⟨?_, le⟩
  intro i w word
  have row_ok := ok i
  cases eq : rs i with
  | none =>
    simp only [rotated, eq, beq_iff_eq] at row_ok
    rw [row_ok] at word
    simpa only [tighten, eq] using c i w (word.mono le)
  | some r =>
    simp only [rotated, eq, Bool.and_eq_true] at row_ok
    exact chain_closed le (by simp [tighten, eq]) row_ok.1 word

/-- Each changed slot must be exactly one orientation of the same list.
    The item can itself use other rotated variables. -/
def rotation (a b : Grammar) (rs : Array (Option Repeat)) : Bool :=
  rs.size == a.size && a.size == b.size &&
    (List.range a.size).all (rotated a b fun i => rs[i]?.join)

theorem rotation_sound {a b : Grammar} {rs : Array (Option Repeat)}
    (ok : rotation a b rs = true) (i : Nat) : Same a b i i := by
  simp only [rotation, Bool.and_eq_true, beq_iff_eq, List.all_eq_true, List.mem_range] at ok
  have forward : ∀ j, rotated a b (fun k => rs[k]?.join) j = true := by
    intro j
    by_cases dom : j < a.size
    · exact ok.2 j dom
    simp [rotated, rules, Array.getElem?_eq_none (show rs.size ≤ j by omega),
      Array.getElem?_eq_none (show a.size ≤ j by omega),
      Array.getElem?_eq_none (show b.size ≤ j by omega)]
  have backward : ∀ j, rotated b a (fun k => rs[k]?.join) j = true := by
    intro j
    have mapped_rule := forward j
    cases eq : rs[j]?.join
    all_goals simp only [rotated, eq, beq_iff_eq, Bool.and_eq_true] at mapped_rule ⊢
    · exact mapped_rule.symm
    · exact mapped_rule.symm
  intro w
  constructor
  · intro d v c
    obtain ⟨closed, le⟩ := transfer forward c
    exact le i w (d _ closed)
  · intro d v c
    obtain ⟨closed, le⟩ := transfer backward c
    exact le i w (d _ closed)

end RustyLR.Language
