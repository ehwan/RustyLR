import RustyLR.QueryTransport
import RustyLR.TablePath

/-! Ordinary quotients and compressed chains. DFS alignment checks the
    effects of moves. Queries additionally observe gotos which no reduction
    necessarily follows, so compare every visible nonterminal column. -/
namespace RustyLR.Queries
open DFS

def Outcome.rename (f : Position → Position) : Outcome → Outcome
  | .visit s => .visit (s.map f)
  | .shifted s => .shifted (s.map f)

namespace Aligned
variable {r : Alignment} {d : Symbols} {s : Stack} {a : Nat}

private theorem cell (ok : r.check = true) (stack : r.d.Valid s) (lt : a < r.d.letters) :
    choices r.src s a = choices r.dst (s.map r.rename) a ∧
    ∀ m ∈ choices r.src s a, r.d.Valid (next r.src s a m) ∧
      (next r.src s a m).map r.rename = next r.dst (s.map r.rename) a m := by
  cases s with
  | nil =>
    exact ⟨rfl, by simp [choices, moves, order]⟩
  | cons q qs =>
    have input : Alphabet r.d.letters [a] := by
      simp [Alphabet, lt]
    have checked := Domain.all_sound (Bool.and_eq_true_iff.mp ok).2 stack input
    obtain ⟨same, actions⟩ := Bool.and_eq_true_iff.mp checked
    refine ⟨eq_of_beq same, ?_⟩
    intro m hit
    obtain ⟨valid, _, mapped⟩ := Alignment.step (h := []) stack input
      (List.all_eq_true.mp actions m hit)
    exact ⟨valid, (congrArg Config.stack mapped).symm⟩

private theorem valid (ok : r.check = true) (h : Origin r.src r.d.letters s) : r.d.Valid s := by
  induction h with
  | root =>
    have bound := (Bool.and_eq_true_iff.mp (Bool.and_eq_true_iff.mp ok).2).1
    exact Domain.root (of_decide_eq_true bound)
  | step _ lt hit ih =>
    exact ((cell ok ih lt).2 _ hit).1
  | pop _ ih =>
    refine ⟨?_, (List.forall_mem_cons.mp ih.2).2⟩
    cases ih.1 with
    | push rest =>
      exact rest

private theorem forward (ok : r.check = true) (h : Origin r.src r.d.letters s)
    (lt : a < r.d.letters) {v : Outcome} (run : Path r.src a s v) :
    Path r.dst a (s.map r.rename) (v.rename r.rename) := by
  induction run with
  | here =>
    exact .here _
  | shift hit =>
    obtain ⟨same, act⟩ := cell ok (valid ok h) lt
    simp only [Outcome.rename, (act Move.shift hit).2]
    exact .shift (same ▸ hit)
  | reduce hit _ ih =>
    obtain ⟨same, act⟩ := cell ok (valid ok h) lt
    have rest := ih (.step h lt hit)
    rw [(act _ hit).2] at rest
    exact .reduce (same ▸ hit) rest

private theorem reflect (ok : r.check = true) (h : Origin r.src r.d.letters s)
    (lt : a < r.d.letters) {v : Outcome} (run : Path r.dst a (s.map r.rename) v) :
    ∃ w, Path r.src a s w ∧ w.rename r.rename = v := by
  generalize eq : s.map r.rename = u at run
  induction run generalizing s with
  | here =>
    exact ⟨(Outcome.visit s), .here s, congrArg Outcome.visit eq⟩
  | shift hit =>
    obtain rfl := eq
    obtain ⟨same, act⟩ := cell ok (valid ok h) lt
    rw [← same] at hit
    exact ⟨_, .shift hit, congrArg Outcome.shifted (act Move.shift hit).2⟩
  | reduce hit _ ih =>
    obtain rfl := eq
    obtain ⟨same, act⟩ := cell ok (valid ok h) lt
    rw [← same] at hit
    obtain ⟨w, rest, mapped⟩ := ih (.step h lt hit) (act _ hit).2
    exact ⟨w, .reduce hit rest, mapped⟩

private theorem selected (ok : r.check = true) (h : Origin r.src r.d.letters s)
    (lt : a < r.d.letters) (ms : List Move) :
    Maps r.rename (Selected r.src s a ms) (Selected r.dst (s.map r.rename) a ms) := by
  obtain ⟨same, act⟩ := cell ok (valid ok h) lt
  intro v
  constructor
  · rintro ⟨m, mem, hit, via⟩
    rw [← same] at hit
    cases m with
    | shift =>
      obtain rfl := Outcome.shifted.inj via
      exact ⟨_, ⟨Move.shift, mem, hit, rfl⟩, (act Move.shift hit).2⟩
    | reduce i =>
      simp only [Via, ← (act (Move.reduce i) hit).2] at via
      obtain ⟨w, path, eq⟩ := reflect ok (.step h lt hit) lt via
      cases w with
      | visit =>
        contradiction
      | shifted =>
        exact ⟨_, ⟨(Move.reduce i), mem, hit, path⟩, Outcome.shifted.inj eq⟩
  · rintro ⟨_, ⟨m, mem, hit, via⟩, rfl⟩
    refine ⟨m, mem, same ▸ hit, ?_⟩
    cases m with
    | shift =>
      obtain rfl := Outcome.shifted.inj via
      exact congrArg Outcome.shifted (act Move.shift hit).2
    | reduce i =>
      simp only [Via, ← (act (Move.reduce i) hit).2]
      exact forward ok (.step h lt hit) lt via

private theorem goto (ok : r.check = true) (extra : r.observes d.terms d.nts = true)
    (h : Origin r.src r.d.letters s) {k : Nat} (nt : k < d.nts) :
    offers r.dst (s.map r.rename) k = offers r.src s k := by
  cases s with
  | nil =>
    rfl
  | cons q qs =>
    have input : Alphabet d.nts [k] := by
      simp [Alphabet, nt]
    have all := (Bool.and_eq_true_iff.mp extra).2
    exact (eq_of_beq (Domain.all_sound (d := {r.d with letters := d.nts})
      all (valid ok h) input)).symm

theorem sound (ok : r.check = true) (extra : r.observes d.terms d.nts = true) :
    Preserves r.src r.dst r.d.letters d r.rename where
  root := eq_of_beq (Bool.and_eq_true_iff.mp ok).1
  step := by
    intro s a m h lt hit
    obtain ⟨same, act⟩ := cell ok (valid ok h) lt
    exact ⟨same ▸ hit, (act m hit).2⟩
  selected h lt := selected ok h lt
  reports := by
    intro s h k nt
    have bound := of_decide_eq_true (Bool.and_eq_true_iff.mp extra).1
    constructor
    · rintro ⟨a, lt, u, path, offer⟩
      have inside := Nat.lt_of_lt_of_le lt bound
      obtain ⟨w, run, eq⟩ := reflect ok h inside path
      cases w with
      | shifted =>
        contradiction
      | visit v =>
        obtain rfl := Outcome.visit.inj eq
        exact ⟨a, lt, v, run, (goto ok extra (h.path inside run) nt).symm.trans offer⟩
    · rintro ⟨a, lt, u, path, offer⟩
      have inside := Nat.lt_of_lt_of_le lt bound
      refine ⟨a, lt, u.map r.rename, forward ok h inside path, ?_⟩
      exact (goto ok extra (h.path inside path) nt).trans offer

end Aligned
end RustyLR.Queries
