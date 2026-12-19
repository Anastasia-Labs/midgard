use cardano/address.{Address, Script}
use cardano/assets.{PolicyId}
use cardano/transaction.{OutputReference, Transaction, find_input}
use midgard/availability_challenge as availability
use midgard/availability_challenge_validation as validation
use midgard/availability_challenge_yield as yielding
use midgard/state_queue_yield

fn script_hash(address: Address) -> PolicyId {
  expect Script(hash) = address.payment_credential
  hash
}

validator availability_challenge(
  reference_script_auth_policy_id: PolicyId,
  parameters: availability.ParametersV1,
) {
  mint(
    redeemer: availability.MintRedeemerV1,
    _own_policy_id: PolicyId,
    tx: Transaction,
  ) {
    let Pair(role, yield_to_ref_input_index) = when redeemer is {
      availability.OpenChallenge { yield_to_ref_input_index, .. } ->
        Pair(yielding.open_role, yield_to_ref_input_index)
      availability.SettleTranche { yield_to_ref_input_index, .. } ->
        Pair(yielding.settle_role, yield_to_ref_input_index)
      availability.CloseChallenge { yield_to_ref_input_index, .. } ->
        Pair(yielding.close_role, yield_to_ref_input_index)
      availability.TimeoutChallenge { yield_to_ref_input_index, .. } ->
        Pair(yielding.timeout_role, yield_to_ref_input_index)
    }
    expect _yield_script_hash = state_queue_yield.require_authenticated_zero_yield(
      tx.reference_inputs,
      tx.withdrawals,
      tx.redeemers,
      reference_script_auth_policy_id,
      role,
      yield_to_ref_input_index,
    )
    True
  }

  spend(
    datum: Option<Data>,
    redeemer: availability.SpendRedeemerV1,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    when redeemer is {
      availability.AdvanceTranche {
        thread_output_index,
        carrier_output_index,
        m_previous_carrier_input_index,
      } -> {
        expect Some(datum_data) = datum
        expect current_datum: availability.TrancheDatumV1 = datum_data
        expect Some(own_input) = find_input(tx.inputs, own_ref)
        validation.validate_advance_tranche(
          parameters,
          script_hash(own_input.output.address),
          current_datum,
          own_input,
          thread_output_index,
          carrier_output_index,
          m_previous_carrier_input_index,
          tx,
        )
      }
      availability.ConsumeCarrier {
        thread_input_index,
        thread_spend_redeemer_index,
      } ->
        validation.validate_consume_carrier(
          own_ref,
          thread_input_index,
          thread_spend_redeemer_index,
          tx,
        )
      availability.DetachTerminal {
        hub_oracle_ref_input_index,
        terminal_output_index,
      } -> {
        expect Some(raw) = datum
        expect terminal: availability.TerminalAccumulatorDatumV1 = raw
        expect Some(own_input) = find_input(tx.inputs, own_ref)
        validation.validate_detach_terminal(
          script_hash(own_input.output.address),
          terminal,
          own_input.output,
          tx,
          hub_oracle_ref_input_index,
          terminal_output_index,
        )
      }
      availability.Coordinate { mint_redeemer_index } -> {
        expect Some(own_input) = find_input(tx.inputs, own_ref)
        validation.validate_coordinate_spend(
          script_hash(own_input.output.address),
          own_ref,
          mint_redeemer_index,
          tx,
        )
      }
    }
  }

  else(_) {
    fail
  }
}
