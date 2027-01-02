import RustyLR.Correspondence

namespace CorrespondenceTests
open RustyLR.DFS (Move)
open RustyLR.Correspondence

def entry (i : Nat) (m : Move) : Entry :=
  ⟨⟨1, 0, [i]⟩, [.shift, m, .shift], ⟨1, 0, [], [i]⟩⟩

def a := entry 0 (.reduce 4)
def b := entry 1 (.reduce 7)
def c := entry 1 .shift

example : ordered false [b, a] [⟨a, a⟩, ⟨b, b⟩] = false := by
  decide
example : ordered true [b, a] [⟨a, a⟩, ⟨b, b⟩] = true := by
  decide
example : ordered true [b, a] [⟨a, a⟩, ⟨c, b⟩] = false := by
  decide
example : ordered true [c, a] [⟨a, a⟩, ⟨b, c⟩] = false := by
  decide
example : ordered true [a, a] [⟨a, a⟩, ⟨b, b⟩] = false := by
  decide

-- Stable duplicate matching and crossed identities use the actual proposal.
def a' : Entry := {a with path := {a.path with slots := [2]}}
#guard (propose [a, b, a'] [b, a', a]).map (·.right) == [a', b, a]
#guard ordered true [b, a] (propose [a, b] [b, a])
#guard !ordered false [b, a] (propose [a, b] [b, a])
#guard !ordered true [c, a] (propose [a, c] [c, a])

end CorrespondenceTests

-- The optimizer guards competing unit substitutions. Exercise actual DFS
-- traces by permuting the fully checked results at the matching boundary.
open RustyLR RustyLR.Correspondence in
def main (args : List String) : IO Unit := do
  let [path] := args | throw (IO.userError "expected a test certificate")
  let doc ← IO.ofExcept (Generator.decode (← IO.ofExcept (Lean.Json.parse (← IO.FS.readFile path))))
  for (i, word, ties) in [(0, "x", true), (1, "xy", false)] do
    let input : Path.Input := ⟨i, "char", word.toList.map Char.toNat⟩
    let session ← IO.ofExcept (Path.load doc input)
    let xs ← IO.ofExcept (all session input 10000)
    let ys := xs.reverse
    let pairs := propose xs ys
    unless xs.length == 2 && pairs.map Pair.right == xs && !ordered false ys pairs &&
        ordered true ys pairs == ties do
      throw (IO.userError s!"wrong crossing policy for {word}")
