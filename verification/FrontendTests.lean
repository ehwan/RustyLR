import RustyLR.Frontend

/-! Isolate the policy from the LR answer. An LR-legal token can be the
    wrong fallback, and a policy-consistent negative answer can be false. -/
namespace RustyLR.Frontend.Tests
open DFS

private def classifier : Classifier.Evidence :=
  ⟨#[], #[], #[], (Array.range 44).map (fun k => (k, k)), 44, none⟩

private def machine : Machine where
  lookup _ k := if k == 21 then {} else ⟨{shift := true}, some ⟨(1, 0), none⟩⟩
  rule _ := none
  goto _ _ := none

private def row (offered token : Nat) (answer : Bool) : Row :=
  ⟨token, token, (1, 0), some offered, some (offered, answer)⟩

private def check (r : Row) := walk machine classifier 44 45 [r] [(0, 0)]

#guard check (row 21 24 false)
#guard !(check {row 21 24 false with probe := none})
#guard !(check {row 21 24 false with probe := none, candidate := none})
#guard !(check (row 21 0 false))
#guard (row 32 0 false).consistent classifier
#guard !(check (row 32 0 false))
#guard check (row 32 32 true)
#guard !(check (row 21 21 true))
#guard (row 44 26 false).decision
#guard (row 23 22 false).decision
#guard !(row 23 24 false).decision
#guard !(check {row 32 32 true with state := (1, 1)})
#guard !(check {row 32 32 true with column := 0})
#guard !(check {row 32 32 true with candidate := some 33})

end RustyLR.Frontend.Tests
