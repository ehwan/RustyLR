import RustyLR.Suffix

namespace RustyLR.Suffix
open Encoding

def validSites (m : Source) (c : Certificate) : Bool :=
  let valid := fun a => (sites m a.1).contains a
  c.live.all valid && (c.apart ++ c.shared).all (fun (a, b) => valid a && valid b)

def replay (m : Source) (c : Certificate) := validSites m c && check m c

theorem replay_sound {m : Source} {c : Certificate} (ok : replay m c = true) : Unique m :=
  fun l r => check_sound (Bool.and_eq_true_iff.mp ok).2 l r

-- Untrusted search. Even a truncated worklist must pass the full check.
def closure {α : Type} [BEq α] [Inhabited α] (seeds : List α) (step : α → List α)
    (limit : Nat) : List α := Id.run do
  let mut seen := seeds.eraseDups.toArray
  for i in [:limit] do
    if i >= seen.size then break
    for b in step seen[i]! do
      unless seen.contains b do seen := seen.push b
  return seen.toList

def propose (m : Source) (refineCallers : Bool) : Certificate :=
  let n := (List.range m.states.size).foldl (fun k q => k + (sites m q).length) 0
  let live := closure (sites m 0) (next m) n
  let seeds := forks m live
  let plain : Certificate := ⟨live, closure seeds (successors m) (n * n), []⟩
  if !refineCallers || check m plain then plain else
    let linked := closure seeds (fun p => (sharedNext m p).getD []) (n * n)
    let (shared, other) := linked.partition fun p => (sharedNext m p).isSome
    ⟨live, closure other (successors m) (n * n), shared⟩

end RustyLR.Suffix
