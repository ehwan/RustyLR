import RustyLR.MergeResults

namespace MergeTests
open RustyLR.Merging

def empty : Shape := ⟨none, []⟩
def key : Key := ⟨[], 0, 1, none, some empty⟩
def sample (p : Nat) : Sample := ⟨p, empty⟩

def packed : Except String Graph := do
  let (_, a) ← intern {} key (sample 0)
  let (_, b) ← intern a key (sample 1)
  return b.finish [0, 0]

#guard match packed with
  | .ok g => g.nodes == #[⟨key, [sample 0, sample 1]⟩] &&
      lookup g (index g) 0 key empty == some 0 && lookup g (index g) 2 key empty == none
  | _ => false

#guard match (do
    let (_, a) ← intern {} key (sample 3)
    intern a key (sample 3)) with
  | .error "recursive merge on the same range" => true
  | _ => false

#guard increasing 5 0 [sample 0, sample 3, sample 4]
#guard !increasing 5 0 [sample 2, sample 2]
#guard !increasing 5 0 [sample 3, sample 1]
#guard !increasing 5 0 [sample 5]

def pair : Node := ⟨key, [sample 0, sample 1]⟩
def visited : List Hit := [(0, sample 0), (0, sample 1)]
def covered (nodes : Array Node) (hits : List Hit) :=
  let g : Graph := ⟨nodes, [0, 0]⟩
  covers g (index g) hits

#guard covered #[pair] visited
#guard !covered #[pair] visited.tail
#guard !covered #[pair] [(0, sample 0), (0, ⟨1, ⟨some 9, [1]⟩⟩)]
#guard !covered #[pair, ⟨{key with right := 2}, []⟩] visited
#guard !covered #[pair, pair] (visited ++ [(1, sample 0), (1, sample 1)])
#guard !covered #[⟨key, [sample 0, sample 1, sample 2]⟩] visited

def cyclic : Graph := ⟨#[⟨{key with base := [0]}, [sample 0]⟩], [0]⟩
def unused : Plan := ⟨⟨#[], 0, ⟨[], [], 0⟩⟩, #[]⟩

#guard match solve unused cyclic 1 [] with
  | .error "cyclic merge dependencies" => true
  | _ => false

end MergeTests
