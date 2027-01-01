import RustyLR.Correspondence

namespace CorrespondenceTests
open RustyLR.DFS (Move)
open RustyLR.Correspondence

def entry (i : Nat) (m : Move) : Entry :=
  ⟨⟨1,0,[i]⟩,[.shift,m,.shift],⟨1,0,[],[i]⟩⟩

def a := entry 0 (.reduce 4)
def b := entry 1 (.reduce 7)
def c := entry 1 .shift

example : ordered false [b,a] [⟨a,a⟩,⟨b,b⟩] = false := by decide
example : ordered true [b,a] [⟨a,a⟩,⟨b,b⟩] = true := by decide
example : ordered true [b,a] [⟨a,a⟩,⟨c,b⟩] = false := by decide
example : ordered true [c,a] [⟨a,a⟩,⟨b,c⟩] = false := by decide
example : ordered true [a,a] [⟨a,a⟩,⟨b,b⟩] = false := by decide

end CorrespondenceTests
