import RustyLR.OrderedComparison

namespace OrderedTests
open RustyLR.DFS RustyLR.OrderedGraph

-- One shift, two competing reductions, then an accepting shift.
-- Optional rule 2 is an extra forced unary wrapper.
def small (choices : List Nat) (wrap : Bool := false) : Side :=
  let lookup : Position → Nat → Cell := fun (q, _) x =>
    match q, x with
    | 0, 0 => ⟨{shift := true}, some ⟨(1, 0), none⟩⟩
    | 1, 1 => ⟨{rules := if wrap then [2] else choices}, none⟩
    | 2, 1 => ⟨{rules := choices}, none⟩
    | 3, 1 => ⟨{shift := true}, some ⟨(4, 0), none⟩⟩
    | _, _ => {}
  let goto := fun q n => if q == 0 then some (if n == 0 then 3 else 2) else none
  let rule := fun i => some (if i == 2 then 1 else 0, 1)
  ⟨⟨lookup, rule, goto⟩, fun i => if i == 2 then none else some ("S", i, []),
    fun i => i == 2, fun i => [(i, [])]⟩

def pair (x y : Side) : Model := ⟨x, y, [(0, 0), (1, 1)], [(0, 0)]⟩
def plain := small [0, 1]
def wrapped := small [0, 1] true
def both := pair plain plain
def passes (m : Model) := m.propose.any m.check
def graph := both.propose.getD {}

#guard passes both
#guard passes (pair wrapped plain)
#guard passes (pair plain wrapped)
#guard passes (pair wrapped wrapped)
#guard !passes (pair plain (small [1, 0]))
#guard !passes (pair plain (small [0]))
#guard !passes (pair (small [0, 0]) (small [0]))
#guard !passes (pair (small [2, 0]) plain)
#guard !passes (pair plain {plain with family := fun _ => [(3, [])]})
#guard !passes (pair wrapped {wrapped with hidden := fun _ => false})
#guard !both.check (graph.erase (root, root))
#guard !both.check (graph.erase ((1, 1), root))
#guard !both.check (graph.erase ((3, 3), root))
#guard (both.propose 1).isNone

end OrderedTests
