import RustyLR.Generator
import Merge

/-! Bind the semantic table to a complete generator emission. A suffix
    proof may use the final rows or the checked input of a lookahead
    merge. Both choices conclude a property of the same final table. -/
namespace RustyLR.Suffix
open Lean Generator Encoding

structure Input where
  out : Emission
  final : Source

def load (records : Records) : Except String Input := do
  let out ← validatedPayload records
  out.check
  return ⟨out, ← expandSource out.payload.source⟩

def mergeImage (records : Records) : Except String (Tables.Witness × Tables.Image) := do
  let #[_, _, mw, cw] := records.filter (fun p => p.1 == "table")
    | throw "expected a lookahead merge and compression"
  let w : Tables.Witness ← decode mw.2
  let c : Tables.Witness ← decode cw.2
  unless w.pass == "Merge" && c.pass == "Compress" do throw "wrong table passes"
  let (_, _, g) ← Tables.prepare c
  return (w, w.image.map fun q => q.bind fun (i, _) => g[i]?.join)

def stage (records : Records) (m : Source) (beforeMerge : Bool) : Except String Source :=
  if beforeMerge then
    match mergeImage records with
    | .error e => .error e
    | .ok (w, f) =>
      match Lookahead.check m.rules w, Lookahead.prepare m.rules w with
      | .ok (), .ok l =>
        if Merge.connected m l f then .ok (Merge.old m l) else .error "unproven merge image"
      | _, _ => .error "invalid lookahead merge"
  else .ok m

-- A function back to the final path prevents two different final
-- occurrences from sharing the very same earlier witness.
def Projects (a b : Source) : Prop :=
  ∃ f : List Site → List Site, ∀ {s w y}, Accepts b s w y →
    ∃ x, Accepts a s w x ∧ f x = y

theorem stage_sound {records : Records} {m : Source} {before : Bool} {prior : Source}
    (ok : stage records m before = .ok prior) :
    Projects prior m := by
  unfold stage at ok
  split at ok
  · split at ok
    · contradiction
    · rename_i w f _
      split at ok
      · rename_i l checked prepared
        split at ok
        · rename_i link
          cases Except.ok.inj ok
          obtain ⟨model, h, _, plans, _⟩ := Lookahead.check_sound checked
          cases Except.ok.inj (h.symm.trans prepared)
          exact ⟨fun x => (x.map (Merge.send m l)).map (Transport.site f),
            fun a => Merge.recover (fun _ _ _ _ _ => (plans ..).mpr) link a⟩
        · contradiction
      · contradiction
  · cases Except.ok.inj ok
    exact ⟨id, fun h => ⟨_, h, rfl⟩⟩

theorem Projects.preserves {a b : Source} (proj : Projects a b) (h : Unique a) : Unique b := by
  obtain ⟨f, lift⟩ := proj
  intro s w x y ax ay
  obtain ⟨u, hu, rfl⟩ := lift ax
  obtain ⟨v, hv, rfl⟩ := lift ay
  rw [h hu hv]

def certify (records : Records) (i : Input) (c : Certificate) (before : Bool) :
    Except String Unit :=
  match stage records i.final before with
  | .error e => .error e
  | .ok m => if replay m c then .ok () else .error "incomplete suffix certificate"

theorem certify_sound {records : Records} {i : Input} {c : Certificate} {before : Bool}
    (ok : certify records i c before = .ok ()) :
    Unique i.final := by
  unfold certify at ok
  split at ok
  · contradiction
  · rename_i m prior
    split at ok
    · exact (stage_sound prior).preserves (replay_sound (by assumption))
    · contradiction

end RustyLR.Suffix
