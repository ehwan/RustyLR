import RustyLR.Classifier

namespace RustyLR

/-- Complete certificates and stack-plan fixtures round-trip the same
    generator record, including fields a particular check may not use. -/
structure GeneratorHeader where
  optimized : Bool
  final : Values.Snapshot
  used : Array Bool
  lr : LR.Policy
  classifier : Classifier.Evidence
  deriving Lean.FromJson, Lean.ToJson

end RustyLR
