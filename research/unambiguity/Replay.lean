import Lean
import Expanded

/-! Audit the suffix proofs used by the experiment. Decode each source,
    then replay a supplied certificate or propose one for the verifier. -/
open RustyLR

open Lean RustyLR.Encoding Suffix

run_cmd do
  for name in [``Suffix.check_sound, ``Suffix.disjoint] do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"

def decode {α : Type} [FromJson α] [ToJson α] (v : Json) : Except String α := do
  let a : α ← fromJson? v
  unless toJson a == v do throw "missing or unexpected fields"
  return a

-- Separate modes. Replay cannot synthesize missing evidence.
def evaluate (mode : String) (v : Json) : Except String Json := do
  let (m, c) ← if mode != "replay" then do
      let m ← expandSource (← decode v)
      pure (m, propose m (mode == "propose"))
    else do
      let (s, c) ← decode (α := Source × Certificate) v
      pure (← expandSource s, c)
  let status := if replay m c then "Certified" else "Unknown"
  return Json.mkObj [("status", toJson status), ("forks", toJson (forks m c.live)),
    ("certificate", toJson c)]

def main (args : List String) : IO Unit := do
  let [mode] := args | throw (IO.userError "expected one mode")
  unless ["propose", "plain", "replay"].contains mode do
    throw (IO.userError "expected propose, plain or replay")
  let input ← IO.getStdin
  repeat
    let line ← input.getLine
    if line.isEmpty then break
    match Json.parse line >>= evaluate mode with
    | .ok result => IO.println result.compress
    | .error e => IO.println (Json.mkObj [("status", "Unknown"), ("reason", toJson e)]).compress
