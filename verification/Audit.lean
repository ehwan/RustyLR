import Lean
import Main

open Lean

-- Audit the public results in the actual imported artifacts. In particular,
-- a proof containing a hole would introduce sorryAx.
run_cmd do
  let proofs := #[``RustyLR.Tables.check_sound, ``RustyLR.Early.permits_sound,
    ``RustyLR.Lookahead.check_sound, ``RustyLR.Lookahead.same_plans,
    ``RustyLR.Lookahead.same_reports, ``RustyLR.Lookahead.same_runs,
    ``RustyLR.Lookahead.same_language, ``RustyLR.Lookahead.same_choices,
    ``RustyLR.Early.native_preference, ``RustyLR.Early.priority_agreement,
    ``RustyLR.Early.continuation_sound, ``RustyLR.Shortcuts.unit_sound,
    ``RustyLR.Shortcuts.fold_sound, ``RustyLR.Shortcuts.append_extent, ``RustyLR.Values.demandSteps_sound,
    ``RustyLR.Values.helpers_sound,
    ``RustyLR.Values.action_sound, ``RustyLR.Values.reduction_sound,
    ``RustyLR.Semantics.embed, ``RustyLR.Semantics.extent_append, ``RustyLR.Semantics.empty_reduction,
    ``RustyLR.Semantics.fixed_order, ``RustyLR.Semantics.same_results,
    ``RustyLR.Normalization.no_infinite_path,
    ``RustyLR.Semantics.child_rejection, ``RustyLR.Normalization.marker_choice,
    ``RustyLR.GrammarEvidence.expand_execution, ``RustyLR.GrammarEvidence.splice_execution,
    ``RustyLR.Encoding.target_fields, ``RustyLR.Encoding.fold_fields,
    ``RustyLR.Encoding.shift_fields, ``RustyLR.Encoding.reduction_fields,
    ``RustyLR.Encoding.class_fields, ``RustyLR.Encoding.continuation_fields,
    ``RustyLR.Encoding.conflict_preference,
    ``RustyLR.Counted.probe_sound, ``RustyLR.Counted.miss_sound,
    ``RustyLR.Counted.advance_sound, ``RustyLR.Counted.resume_sound,
    ``RustyLR.Counted.walk_sound, ``RustyLR.Counted.check_sound,
    ``RustyLR.Counted.projection_sound, ``RustyLR.Counted.verify_sound,
    ``RustyLR.Counted.skip_counter, ``RustyLR.Counted.skip_sound,
    ``RustyLR.Counted.handoff_value, ``RustyLR.Counted.stored_step, ``RustyLR.Counted.stored_exit, ``validate_sound]
  for name in proofs do
    for ax in ← collectAxioms name do
      unless #[``propext, ``Classical.choice, ``Quot.sound].contains ax do
        throwError "{name} depends on unexpected axiom {ax}"
  logInfo m!"Checked axiom dependencies of {proofs.size} results"
