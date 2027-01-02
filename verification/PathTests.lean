import RustyLR.Enumeration

namespace PathTests
open RustyLR.DFS RustyLR.Path

-- Two copies of the same reduction on the last symbol. The histories
-- agree, but only the slot sequence identifies each occurrence.
def suffix : Machine where
  lookup q _ :=
    if q.1 == 0 then { plan := { rules := [7, 7] } }
    else { plan := { shift := true }, edge := some ⟨(2, 0), none⟩ }
  rule _ := some (0, 0)
  goto _ _ := some 1

def atEOF : Config := ⟨[(0, 0)], [1], []⟩

example : replay suffix 3 atEOF [0] = .ok [.reduce 7, .shift] := rfl
example : replay suffix 3 atEOF [1] = .ok [.reduce 7, .shift] := rfl
example : paths suffix 3 atEOF = [[.reduce 7, .shift], [.reduce 7, .shift]] := by
  decide
example : (replay suffix 3 atEOF []).toOption = none := rfl
example : (replay suffix 3 atEOF [2]).toOption = none := rfl
example : (replay suffix 3 atEOF [0, 1]).toOption = none := rfl
example : replay suffix 2 atEOF [1] = .error "step limit reached" := rfl
example : pick (order ⟨[2, 3], true, false⟩) [2, 4] = some (.shift, [4]) := rfl
example : pick (order ⟨[2, 3], true, true⟩) [0] = some (.shift, []) := rfl

open RustyLR.Enumeration
def address (a : Answer) := some a.slots

example : scan suffix address 3 (some 1) [⟨atEOF, []⟩] [] = .ok [[0]] := rfl
example : scan suffix address 4 none [⟨atEOF, []⟩] [] = .error "search step limit reached" := rfl
example : scan suffix address 5 none [⟨atEOF, []⟩] [] = .ok [[0], [1]] := rfl
example : scan suffix (fun a => if a.slots == [0] then none else address a) 5
    (some 1) [⟨atEOF, []⟩] [] = .ok [[1]] := rfl

end PathTests
