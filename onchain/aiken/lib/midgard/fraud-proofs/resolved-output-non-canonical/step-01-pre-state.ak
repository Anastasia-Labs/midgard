use midgard/computation_thread as ct
use midgard/fraud_proofs/resolved_output_non_canonical/rule.{PendingInputV1}
use midgard/ledger_state
use midgard/transition_trace

/// `header` is the challenged header; the two memberships open the subject's
/// own event and its transition step under that header's roots.
pub type Args {
  input_index: Int,
  output_index: Int,
  header: ledger_state.HeaderV1,
  event_membership: transition_trace.RootMembershipProof<
    ledger_state.EventKey,
    ledger_state.EventToStepValue,
  >,
  step_membership: transition_trace.RootMembershipProof<
    Int,
    ledger_state.TransitionStep,
  >,
}

pub type Datum =
  ct.StepDatum<PendingInputV1>

pub type SpendRedeemer =
  ct.StepRedeemer<Args>
