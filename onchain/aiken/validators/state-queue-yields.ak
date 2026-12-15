use cardano/address.{Credential}
use cardano/assets.{PolicyId}
use cardano/transaction.{Transaction}
use midgard/common/utils
use midgard/script_context_v1.{L1SlotConfigV1}
use midgard/state_queue.{
  CommitBlockHeader, MergeToConfirmedStateV1, MintRedeemer,
  RemoveFraudulentBlockHeader, RemoveUnavailableBlockAfterTimeout,
  YieldRedeemerV1,
}
use state_queue as state_queue_validator

validator commit(
  state_queue_policy_id: PolicyId,
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  active_operators_policy_id: PolicyId,
  scheduler_script_hash: PolicyId,
  da_verifier_script_hash: PolicyId,
  l1_slot_config: L1SlotConfigV1,
) {
  withdraw(
    _yield_redeemer: YieldRedeemerV1,
    _credential: Credential,
    tx: Transaction,
  ) {
    expect
        CommitBlockHeader {
          new_block_output_index,
          continued_latest_block_output_index,
          operator,
          scheduler_ref_input_index,
          active_operator_ref_input_index,
          ..
        }: MintRedeemer
      = utils.get_unique_mint_redeemer(tx.redeemers, state_queue_policy_id)
    state_queue_validator.validate_commit_block_header_v1(
      hub_oracle_script_hash,
      correction_lock_script_hash,
      active_operators_policy_id,
      scheduler_script_hash,
      da_verifier_script_hash,
      state_queue_policy_id,
      tx,
      new_block_output_index,
      continued_latest_block_output_index,
      operator,
      scheduler_ref_input_index,
      active_operator_ref_input_index,
      l1_slot_config,
    )
  }

  else(_) {
    fail
  }
}

validator remove_unavailable(
  state_queue_policy_id: PolicyId,
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  m_availability_policy_id: Option<PolicyId>,
) {
  withdraw(
    _yield_redeemer: YieldRedeemerV1,
    _credential: Credential,
    tx: Transaction,
  ) {
    expect
        RemoveUnavailableBlockAfterTimeout {
          unavailable_header_hash,
          challenge_asset_name,
          removal_approach,
          ..
        }: MintRedeemer
      = utils.get_unique_mint_redeemer(tx.redeemers, state_queue_policy_id)
    state_queue_validator.validate_remove_unavailable_v1(
      hub_oracle_script_hash,
      correction_lock_script_hash,
      m_availability_policy_id,
      state_queue_policy_id,
      tx,
      unavailable_header_hash,
      challenge_asset_name,
      removal_approach,
    )
  }

  else(_) {
    fail
  }
}

validator remove_fraudulent(
  state_queue_policy_id: PolicyId,
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  active_operators_script_hash: PolicyId,
  retired_operators_script_hash: PolicyId,
  fraud_proof_script_hash: PolicyId,
  m_availability_policy_id: Option<PolicyId>,
) {
  withdraw(
    _yield_redeemer: YieldRedeemerV1,
    _credential: Credential,
    tx: Transaction,
  ) {
    expect
        RemoveFraudulentBlockHeader {
          fraudulent_operator,
          fraudulent_blocks_header_hash,
          slashing_approach,
          fraud_proof_ref_input_index,
          block_removal_approach,
          ..
        }: MintRedeemer
      = utils.get_unique_mint_redeemer(tx.redeemers, state_queue_policy_id)
    state_queue_validator.validate_remove_fraudulent_v1(
      hub_oracle_script_hash,
      correction_lock_script_hash,
      active_operators_script_hash,
      retired_operators_script_hash,
      fraud_proof_script_hash,
      m_availability_policy_id,
      state_queue_policy_id,
      tx,
      fraudulent_operator,
      fraudulent_blocks_header_hash,
      slashing_approach,
      fraud_proof_ref_input_index,
      block_removal_approach,
    )
  }

  else(_) {
    fail
  }
}

validator merge(
  state_queue_policy_id: PolicyId,
  hub_oracle_script_hash: PolicyId,
  correction_lock_script_hash: ByteArray,
  fee_accounts_policy_id: PolicyId,
) {
  withdraw(
    _yield_redeemer: YieldRedeemerV1,
    _credential: Credential,
    tx: Transaction,
  ) {
    expect
        MergeToConfirmedStateV1 {
          header_input_indices,
          confirmed_state_input_index,
          confirmed_state_output_index,
          mmr_append_witness,
          fee_credits,
          ..
        }: MintRedeemer
      = utils.get_unique_mint_redeemer(tx.redeemers, state_queue_policy_id)
    state_queue_validator.validate_merge_v1(
      hub_oracle_script_hash,
      correction_lock_script_hash,
      fee_accounts_policy_id,
      state_queue_policy_id,
      tx,
      header_input_indices,
      confirmed_state_input_index,
      confirmed_state_output_index,
      mmr_append_witness,
      fee_credits,
    )
  }

  else(_) {
    fail
  }
}
