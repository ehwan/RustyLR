import RustyLR.Origins

/-! Mutate the inverse itself. Comparing a tree against an output generated
    by the same inverse would miss swapped but otherwise legal parses. -/
namespace RustyLR.Origins.Tests
open GrammarEvidence

private def rule (k : Nat) : Production :=
  ⟨#[⟨k, none, #[]⟩], "None", #[], #[], false, none, none, none, none⟩

private def snapshot (rs : Array Production) : Snapshot :=
  ⟨#[⟨"S", none, true, none, none, false, rs⟩], #[], #[#[0], #[1]], #[0, 1], 0⟩

private def change (a b : Snapshot) (how : Language.Rewrite) :=
  prepare a [0] ⟨"test", .unchanged, ⟨Language.grammar b, [0]⟩, how, b⟩

private def pruned := change (snapshot #[rule 5, rule 1, rule 1])
  (snapshot #[rule 1, rule 1]) .prune

#guard pruned.check
#guard pruned.retained 0 == [1, 2]
#guard !({pruned with families := #[#[#[2], #[1]]]}.check)
#guard !({pruned with families := #[#[#[1], #[1]]]}.check)
#guard !({pruned with families := #[#[#[0], #[2]]]}.check)

private def merged := change (snapshot #[rule 1, rule 5])
  {snapshot #[rule 1] with classes := #[#[0, 1]], owners := #[0, 0]} .quotient
#guard merged.check
#guard !({merged with families := #[#[#[0]]]}.check)
#guard !({merged with families := #[#[#[0, 0]]]}.check)

private def same := change (snapshot #[rule 1, rule 1]) (snapshot #[rule 1, rule 1]) .quotient
#guard same.check
#guard !({same with families := #[#[#[1], #[0]]]}.check)

#guard !({pruned with bases := #[1]}.check)
#guard !({pruned with rules := pruned.rules.reverse}.check)

private def act (name : String) := {rule 1 with action := "custom:" ++ name, required := true}
private def actions := snapshot #[act "a", act "b"]
private def swapped := snapshot #[act "b", act "a"]
#guard (change actions actions .same).check
#guard !(change actions swapped .same).check
#guard !(change actions swapped .units).check
#guard !(change actions swapped .compact).check
#guard !(change actions swapped (.markers 1)).check
#guard !(change actions swapped .rotation).check

private def empty := {rule 1 with rhs := #[]}
private def double := {rule 4 with rhs := #[⟨4, none, #[]⟩, ⟨4, none, #[]⟩]}
private def option (ps os : Array Production) : Snapshot :=
  {snapshot ps with nts := #[(snapshot ps).nts[0]!, ⟨"O", some "Optional", false, none, none, false, os⟩]}
private def split := change (option #[double] #[rule 1, empty])
  (option #[empty, rule 1, rule 1, {double with rhs := #[⟨1, none, #[]⟩, ⟨1, none, #[]⟩]}] #[]) (.optional 1)

#guard split.check
#guard split.variant ⟨0, 1, 1⟩ == some (0, some 1)
#guard split.variant ⟨0, 2, 1⟩ == some (0, some 2)
#guard !({split with slots := split.slots.modify 0 (·.swapIfInBounds 1 2)}.check)

end RustyLR.Origins.Tests
