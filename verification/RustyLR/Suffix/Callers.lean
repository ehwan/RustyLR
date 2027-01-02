import RustyLR.Suffix.Search

/-! Refine the regular product when a shared subgrammar returns to
    different callers. Below the explicitly paired frames the two stacks
    still agree, with no bound on the depth of that common tail. -/
namespace RustyLR.Suffix.Callers
open Encoding

abbrev Frames := List (Nat × Nat)
abbrev Entry := Pair × Frames

private inductive Under : Frames → List Nat → List Nat → Prop
  | same {xs : List Nat} : Under [] xs xs
  | push {q r : Nat} {fs : Frames} {xs ys : List Nat} :
      Under fs xs ys → Under ((q, r) :: fs) (q :: xs) (r :: ys)

private theorem Under.drop {fs : Frames} {xs ys : List Nat} (h : Under fs xs ys) (n : Nat) :
    Under (fs.drop n) (xs.drop n) (ys.drop n) := by
  induction n generalizing fs xs ys with
  | zero =>
    exact h
  | succ n ih =>
    cases h with
    | same =>
      exact .same
    | push rest =>
      exact ih rest

private def bases (m : Source) : Frames → Frames
  | [] => (List.range m.states.size).map fun q => (q, q)
  | p :: _ => [p]

private theorem Under.base {m : Source} {fs : Frames} {x : Nat} {xs : List Nat} {y : Nat}
    {ys : List Nat} (h : Under fs (x :: xs) (y :: ys))
    (valid : x < m.states.size) : (x, y) ∈ bases m fs := by
  cases h with
  | same =>
    exact List.mem_map.mpr ⟨x, List.mem_range.mpr valid, rfl⟩
  | push =>
    exact List.mem_cons_self

-- Equal-width pops may reach into the unknown common tail. Within the
-- recorded frames they must expose the exact pair, even for width zero.
def step (m : Source) (entry : Entry) : Option (List Entry) :=
  let ((a, b), fs) := entry
  let stack := (a.1, b.1) :: fs
  match op m a, op m b with
  | .shift _ none, .shift _ none =>
    if token m a == eof then none
    else some ((successors m (a, b)).map (·, stack))
  | .reduce i, .reduce j =>
    if (rule m i).2 == (rule m j).2 then
      let rest := stack.drop (rule m i).2
      some ((bases m rest).flatMap fun base =>
        (follow m a i base.1).flatMap fun x =>
          (follow m b j base.2).map fun y => ((x, y), rest))
    else none
  | _, _ => none

private def checked (m : Source) (entries : List Entry) : Bool :=
  entries.all fun e => (step m e).any fun ys => ys.all entries.contains

private theorem disjoint {m : Source} {entries : List Entry} {a b : Site} {fs : Frames}
    {xs ys : List Nat} {w : List Symbol} {as bs : List Site}
    (ok : checked m entries = true) (h : ((a, b), fs) ∈ entries)
    (stacks : Under fs xs ys) (eq : token m a = token m b)
    (left : Run m a xs w as) (right : Run m b ys w bs) : False := by
  suffices ∀ n, as.length < n → False from this as.length.succ (Nat.lt_succ_self as.length)
  intro n
  induction n generalizing a b fs xs ys w as bs with
  | zero =>
    omega
  | succ n ih =>
    intro len
    have linked := List.all_eq_true.mp ok ((a, b), fs) h
    have pushed : Under ((a.1, b.1) :: fs) (a.1 :: xs) (b.1 :: ys) := by
      exact .push stacks
    cases left with
    | @finish _ _ _ f opA endA =>
      cases right with
      | @finish _ _ _ g opB =>
        cases f
        all_goals cases g
        all_goals simp [step, opA, opB, endA] at linked
      | pop opB =>
        simp [step, opA, opB] at linked
    | @shift _ _ d f _ x ws _ opA more afterX posX tailX =>
      generalize input : token m x :: ws = word at right
      cases right with
      | finish =>
        contradiction
      | pop opB =>
        simp [step, opA, opB] at linked
      | @shift _ _ e g _ y _ _ opB _ afterY posY tailY =>
        obtain ⟨ht, rfl⟩ := List.cons.inj input
        cases f
        all_goals cases g
        all_goals simp only [step, opA, opB, beq_iff_eq, ite_eq_right more] at linked
        all_goals try contradiction
        cases afterX
        cases afterY
        refine ih ?_ pushed ht tailX tailY (by simpa using len)
        apply List.contains_iff_mem.mp
        apply List.all_eq_true.mp linked
        apply List.mem_map.mpr
        refine ⟨(x, y), ?_, rfl⟩
        simp only [successors, opA, opB]
        exact List.mem_flatMap.mpr ⟨x, posX, List.mem_filterMap.mpr ⟨y, posY, by simp [ht]⟩⟩
    | @pop _ _ i _ _ x _ _ opA landX posX heldX tailX =>
      cases right with
      | finish opB | shift opB =>
        simp [step, opA, opB] at linked
      | @pop _ _ j _ _ y _ _ opB landY posY heldY tailY =>
        simp only [step, opA, opB, beq_iff_eq] at linked
        split at linked
        case isFalse =>
          contradiction
        rename_i width
        obtain ⟨p, _, dropX, rfl, valid, memX⟩ := exposed landX posX heldX
        obtain ⟨q, _, dropY, rfl, _, memY⟩ := exposed landY posY heldY
        have rest := pushed.drop (rule m i).2
        rw [← width] at dropY
        rw [dropX, dropY] at rest
        refine ih ?_ rest (heldX.trans (eq.trans heldY.symm)) tailX tailY (by simpa using len)
        exact List.contains_iff_mem.mp (List.all_eq_true.mp linked _
          (List.mem_flatMap.mpr ⟨(p, q), rest.base valid,
            List.mem_flatMap.mpr ⟨x, memX, List.mem_map.mpr ⟨y, memY, rfl⟩⟩⟩))

def check (m : Source) (c : Certificate) (entries : List Entry) : Bool :=
  if entries.isEmpty then replay m c
  else
    (validSites m c && c.apart.isEmpty && c.shared.isEmpty &&
      entries.all (fun ((a, b), fs) => c.live.contains a && c.live.contains b &&
        token m a == token m b && fs.all (fun (p, q) => p < m.states.size && q < m.states.size))) &&
    (sites m 0).all c.live.contains &&
    (c.live.all fun a => (next m a).all c.live.contains) &&
    (forks m c.live).all (fun p => entries.contains (p, [])) &&
    checked m entries

theorem check_sound {m : Source} {c : Certificate} {entries : List Entry}
    (ok : check m c entries = true) : Unique m := by
  unfold check at ok
  split at ok
  · exact replay_sound ok
  simp only [Bool.and_eq_true] at ok
  refine unique_of_forks (live := c.live) ok.1.1.1.2 ok.1.1.2 ?_
  rintro ⟨a, b⟩ mem _ _ _ _ eq left right
  exact disjoint ok.2 (List.contains_iff_mem.mp (List.all_eq_true.mp ok.1.2 (a, b) mem))
    .same eq left right

-- Search bounds only affect whether we find a proof. Replay checks
-- every successor without truncation, including the last recorded frame.
def propose (m : Source) : Certificate × List Entry :=
  let c := Suffix.propose m true
  if replay m c then (c, []) else
    let width := m.rules.foldl (fun n r => max n (r.2 + 1)) 1
    let seeds := (forks m c.live).map (·, [])
    let expand := fun e : Entry => if e.2.length > width then [] else (step m e).getD []
    (⟨c.live, [], []⟩, closure seeds expand 1024)

end RustyLR.Suffix.Callers
