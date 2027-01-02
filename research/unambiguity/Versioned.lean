import Lean
import Evidence

/-! Batch adapter for the research driver's replay and deletion tests. -/
namespace RustyLR.Suffix
open Lean RustyLR.Generator

structure Earlier where
  beforeMerge : Certificate
  deriving FromJson, ToJson

def verifyLine (line : String) : Except String Unit := do
  let (records, v) ← decode (α := Records × Json) (← Json.parse line)
  let i ← load records
  if let .ok c := decode (α := Earlier) v then certify records i c.beforeMerge true
  else certify records i (← decode v) false

-- This emits a candidate only. Verification always takes the separate
-- replay path and never repairs an incomplete candidate.
def candidate (line : String) : Except String Json := do
  let records : Records ← decode (← Json.parse line)
  let out ← validatedPayload records
  let m ← expandSource out.payload.source
  let c := propose m true
  if !replay m c then
    if let .ok (w, _) := mergeImage records then
      let prior := {m with states := w.input}
      if supported prior then return toJson (records, Earlier.mk (propose prior true))
  return toJson (records, c)

-- Read each batch once, keeping unknown results in the original order.
#eval show IO Unit from do
  match ← IO.getEnv "SUFFIX_REPLAY", ← IO.getEnv "SUFFIX_PROPOSE" with
  | none, none => return
  | some _, some _ => throw (IO.userError "select one mode")
  | some path, none =>
    for line in (← IO.FS.lines path) do
      let result := match verifyLine line with
        | .ok () => Json.mkObj [("status", "Certified")]
        | .error e => Json.mkObj [("status", "Unknown"), ("reason", toJson e)]
      IO.println result.compress
  | none, some path =>
    for line in (← IO.FS.lines path) do
      match candidate line with
      | .ok result => IO.println result.compress
      | .error e => IO.println (Json.mkObj [("status", "Unknown"), ("reason", toJson e)]).compress

end RustyLR.Suffix
