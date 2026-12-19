//// Goldens for the ledger-output-proof yield's rejection path. A refusing
//// stage yields a one-byte failure class, never a reason; each of the two
//// dispatchers that delegate to the yield maps (class, its own coordinates)
//// to one exact `RejectionReasonV1` and checks the rejected successor itself.
//// These pin all eight mappings byte for byte and refuse a marker outside the
//// four classes.
////
//// The ResolveInputs mapping writes `input_index` as the interim -1: the
//// resolution schedule does not carry the input's field item ordinal yet.

use aiken/cbor
use fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1 as resolve_inputs
use fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1 as output_proof
use midgard/ledger_output_proof_yield

fn class_of(marker: ByteArray) -> Int {
  expect Some(class) = ledger_output_proof_yield.rejection_class_of(marker)
  class
}

fn own_output_reason_cbor(marker: ByteArray, output_index: Int) -> ByteArray {
  cbor.serialise(
    output_proof.own_output_rejection(class_of(marker), output_index),
  )
}

fn resolved_reason_cbor(marker: ByteArray, source_kind: Int) -> ByteArray {
  cbor.serialise(
    resolve_inputs.resolved_output_rejection(class_of(marker), source_kind),
  )
}

/// Arms 25-28 (tags 1298-1301), naming the output under the cursor.
test own_output_yield_reasons_are_pinned() {
  and {
    own_output_reason_cbor(#"00", 2) == #"d905129f02ff",
    own_output_reason_cbor(#"01", 2) == #"d905139f02ff",
    own_output_reason_cbor(#"02", 2) == #"d905149f02ff",
    own_output_reason_cbor(#"03", 2) == #"d905159f02ff",
  }
}

/// Arms 19-22 (tags 1292-1295), naming the source field and the interim -1.
test resolved_output_yield_reasons_are_pinned() {
  and {
    resolved_reason_cbor(#"00", 0) == #"d9050c9f0020ff",
    resolved_reason_cbor(#"01", 0) == #"d9050d9f0020ff",
    resolved_reason_cbor(#"02", 1) == #"d9050e9f0120ff",
    resolved_reason_cbor(#"03", 1) == #"d9050f9f0120ff",
  }
}

/// A one-byte successor control is a class marker; a marker beyond the four
/// classes is refused rather than read as a successor.
test yield_refuses_a_marker_outside_the_four_classes() fail {
  class_of(#"04") >= 0
}

/// A longer successor control is an advance, not a rejection.
test yield_reads_a_successor_control_as_no_class() {
  ledger_output_proof_yield.rejection_class_of(#"8000") == None
}
