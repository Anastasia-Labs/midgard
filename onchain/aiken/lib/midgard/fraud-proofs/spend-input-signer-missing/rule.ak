//// Narrow semantic and state wire for `spendInputSignerMissing`.

use aiken/primitive/bytearray
use midgard/fraud_proofs/proof_thread_substrate_v1 as substrate
use midgard/fraud_proofs/signer_witness_scan_v1/state.{
  VerdictV1, direct_verdict,
}
use midgard/rejection_reason_v1.{SpendInputSignerMissing}

/// Step 01's output: the subject and coordinate, before the ledger the input
/// resolves against is opened.
pub type PendingSpendInputV1 {
  subject: substrate.VerdictSubjectV1,
  input_index: Int,
  witness_set_hash: ByteArray,
}

pub type BoundSpendInputV1 {
  subject: substrate.VerdictSubjectV1,
  input_index: Int,
  prior_root: ByteArray,
  witness_set_hash: ByteArray,
}

/// `subject` is the value `open_subject_v1` returned in this Step 01 run, so it
/// is canonical by construction (see `substrate.opened_rejection_reason_v1`).
///
/// `input_index` may be negative: such a coordinate names no spend input, and
/// step 02 sends it to `direct_verdict_v1`, which accepts it only for a
/// wrongful forced rejection.
pub fn pend_spend_input_v1(
  subject: substrate.VerdictSubjectV1,
  input_index: Int,
  witness_set_hash: ByteArray,
) -> PendingSpendInputV1 {
  expect _reason = if subject.direction == substrate.direction_wrongful_rejection {
    Some(
      substrate.bind_opened_rejection_reason_v1(
        subject,
        SpendInputSignerMissing { input_index },
      ),
    )
  } else {
    None
  }
  PendingSpendInputV1 { subject, input_index, witness_set_hash }
}

/// `prior_root` is the UTxO root before the subject's own event
/// (`substrate.subject_event_pre_root_v1`), so an input created earlier in
/// the same block resolves in it.
pub fn bind_spend_input_v1(
  pending: PendingSpendInputV1,
  prior_root: ByteArray,
) -> BoundSpendInputV1 {
  expect bytearray.length(prior_root) == 32
  let PendingSpendInputV1 { subject, input_index, witness_set_hash } = pending
  BoundSpendInputV1 { subject, input_index, prior_root, witness_set_hash }
}

/// The verdict step 02 writes straight to the terminal when canonical
/// validation requires no signer at the bound coordinate. Only a wrongful
/// forced rejection can be contradicted this way: an accepted subject has no
/// fault to close on, so the direct exit is refused for it.
pub fn direct_verdict_v1(bound: BoundSpendInputV1) -> VerdictV1 {
  expect bound.subject.direction == substrate.direction_wrongful_rejection
  direct_verdict(bound.subject, False, False)
}
