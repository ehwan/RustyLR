import RustyLR.Postorder

/-! Research probe for one accepting occurrence on a supplied DFS machine.
    Framing the input and checking the machine are separate obligations.
    This file is independent of the production certificate format. -/
namespace RustyLR.DFS.ResultProbe

-- The index is into the full cell, including a delayed shift.
def pick (ms : List Move) (slots : List Nat) : Option (Move × List Nat) :=
  match ms, slots with
  | [], _ => none
  | [m], js => some (m, js)
  | _ :: _ :: _, [] => none
  | _ :: _ :: _, i :: js => ms[i]?.map (fun m => (m, js))

theorem pick_mem {ms : List Move} {slots : List Nat} {m : Move} {rest : List Nat}
    (ok : pick ms slots = some (m, rest)) :
    m ∈ ms := by
  unfold pick at ok
  split at ok
  · contradiction
  · simp at ok
    simp [ok.1]
  · contradiction
  · simp only [Option.map_eq_some_iff] at ok
    obtain ⟨a, ha, eq⟩ := ok
    cases eq
    exact List.mem_of_getElem? ha

-- Only "some" is evidence. Failure here must never prove rejection.
def replay (t : Machine) : Nat → Config → List Nat → Option Trace
  | 0, _, _ => none
  | n + 1, c, js =>
    if accepted c then if js.isEmpty then some [] else none
    else match pick (order (moves t c)) js with
      | none => none
      | some (m, rest) =>
        match transition t c m with
        | none => none
        | some d => (replay t n d rest).map (m :: ·)

theorem replay_sound {t : Machine} {n : Nat} {c : Config} {js : List Nat} {tr : Trace}
    (ok : replay t n c js = some tr) :
    Exec t c tr := by
  induction n generalizing c js tr with
  | zero =>
    simp [replay] at ok
  | succ n ih =>
    rw [replay] at ok
    split at ok
    next done =>
      split at ok
      · cases ok
        exact .done done
      · contradiction
    split at ok
    · contradiction
    next m rest choice =>
      split at ok
      · contradiction
      next d step =>
        obtain ⟨tail, h, eq⟩ := Option.map_eq_some_iff.mp ok
        subst tr
        exact .step (pick_mem choice) (by simpa [child, step] using ih h)

-- A suffix with two occurrences of the same epsilon reduction before EOF.
def suffix : Machine where
  lookup q _ :=
    if q.1 == 0 then { plan := { rules := [7, 7] } }
    else { plan := { shift := true }, edge := some ⟨(2, 0), none⟩ }
  rule _ := some (0, 0)
  goto _ _ := some 1

def atEOF : Config := ⟨[(0, 0)], [1], []⟩
example : replay suffix 3 atEOF [0] = some [.reduce 7, .shift] := by
  decide
example : replay suffix 3 atEOF [1] = some [.reduce 7, .shift] := by
  decide
example : paths suffix 3 atEOF = [[.reduce 7, .shift], [.reduce 7, .shift]] := by
  decide
example : replay suffix 3 atEOF [] = none := by
  decide
example : replay suffix 3 atEOF [2] = none := by
  decide
example : replay suffix 3 atEOF [0, 1] = none := by
  decide
example : replay suffix 2 atEOF [1] = none := by
  decide

#print axioms replay_sound
end RustyLR.DFS.ResultProbe
