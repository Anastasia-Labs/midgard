//// Per-operator L2 fee account ordered linked list.
////
//// Each operator has at most one node keyed by `operator_vkey`, holding their
//// accrued L2 transaction fees (`NodeData { accrued_lovelace }`).
////
//// - `MergeToConfirmedStateV1` credits `header.total_fees` (when > 0) via
////   either `spend / CreditFees` (existing node) or `mint / CreateAndCredit`
////   (lazy first-time creation, zero activation coupling and zero spam).
//// - `reserve_observer / ClaimL2Fees` pairs with `spend / ClaimFees` (signed
////   by `operator`, full sweep to `accrued_lovelace == 0`, empty `tx.mint`) to
////   pay out accrued ADA from L1 `reserve_addr` without touching native tokens.
//// - `mint / CloseEmptyAccount` lets an operator remove a zero-balance node
////   and reclaim its min-ADA (also enabling clean protocol `Deinit`).

use aiken/builtin
use aiken/collection/list
use aiken/crypto.{ScriptHash}
use aiken_design_patterns/linked_list
use aiken_design_patterns/linked_list/advanced as linked_list_advanced
use cardano/address.{Address, Script}
use cardano/assets.{PolicyId}
use cardano/transaction.{Mint, OutputReference, Transaction}
use env
use midgard/common/utils
use midgard/common/value_data
use midgard/fee_accounts.{
  ClaimFees, CloseEmptyAccount, CreateAndCredit, CreditFees, Deinit, Init,
  ListStateTransition, MintRedeemer, NodeData, SpendRedeemer,
  element_output_has_no_reference_script, finalize_linked_list, root_asset_name,
}
use midgard/hub_oracle as hub
use midgard/reserve
use midgard/state_queue

validator spend(
  fee_accounts_policy_id: PolicyId,
  state_queue_policy_id: PolicyId,
  reserve_observer_script_hash: ScriptHash,
) {
  spend(
    _m_datum: Option<Data>,
    redeemer: SpendRedeemer,
    own_out_ref: OutputReference,
    self: Transaction,
  ) {
    when redeemer is {
      ListStateTransition ->
        linked_list.spend_for_adding_or_removing_an_element(
          fee_accounts_policy_id,
          self.mint,
        )
      CreditFees {
        credited_amount,
        fee_account_output_index,
        state_queue_mint_redeemer_index,
      } -> {
        let Transaction { inputs, outputs, mint, redeemers, .. } = self

        // 1. Authorized exclusively by `state_queue` `MergeToConfirmedStateV1`
        //    targeting `fee_account_input_index` (whose NFT & `credited_amount
        //    == producer fee sum > 0` are verified by `state_queue`).
        expect state_queue.MergeToConfirmedStateV1 { fee_credits, .. } = redeemers
          |> utils.get_redeemer_at(
              expected_purpose: Mint(state_queue_policy_id),
              redeemer_index: state_queue_mint_redeemer_index,
            )

        expect
            Some(state_queue.CreditExistingFeeAccount {
              fee_account_input_index,
              ..
            })
          = list.find(
          fee_credits,
          fn(credit) {
            when credit is {
              state_queue.CreditExistingFeeAccount {
                fee_account_input_index: index,
                ..
              } ->
                builtin.head_list(builtin.drop_list(index, inputs)).output_reference == own_out_ref
              _ -> False
            }
          },
        )

        // 2. Linked-list node update binds `fee_account_input_index` to
        //    `own_out_ref`, preserves key, link, NFT, address, and ADA,
        //    rejects reference scripts, and adds `credited_amount`.
        {
          let
              _address,
              lovelace_change,
              _m_key,
              input_data,
              _old_ref_script,
              output_data,
              new_ref_script,
              _link
            <- linked_list_advanced.spend_for_updating_elements_data(
            element_input_index: fee_account_input_index,
            continued_element_output_index: fee_account_output_index,
            element_input_outref: own_out_ref,
            inputs: inputs,
            outputs: outputs,
            tx_mint: mint,
          )
          expect lovelace_change >= 0
          expect new_ref_script == None
          expect NodeData { accrued_lovelace: old_accrued } = input_data
          let expected_output_data: Data = NodeData {
            accrued_lovelace: old_accrued + credited_amount,
          }
          output_data == expected_output_data
        }
          |> finalize_linked_list(fee_accounts_policy_id)
      }
      ClaimFees { fee_account_output_index } -> {
        let
            Transaction {
              inputs,
              outputs,
              mint,
              redeemers,
              extra_signatories,
              ..
            }
          = self

        // 1. Authorized exclusively by `reserve_observer` `ClaimL2Fees` bound
        //    to `fee_account_input_index` and `authorized_fee_lovelace` (which
        //    enforces empty `tx.mint` and `in_count >= 1`, forcing
        //    `reserve.spend` to enforce the zero withdrawal).
        let reserve_cred_data = value_data.script_credential_data(
          builtin.b_data(reserve_observer_script_hash),
        )
        expect
            reserve.ClaimL2Fees {
              fee_account_input_index,
              authorized_fee_lovelace,
              ..
            }: reserve.ObserverRedeemer
          = value_data.lookup_withdraw_redeemer_data(
          redeemers,
          reserve_cred_data,
        )

        // 2. Full sweep: authentic non-root operator node signed by its owner,
        //    resetting `accrued_lovelace` from `authorized_fee_lovelace > 0`
        //    to `0`, preventing repeated merge-contention griefing.
        {
          let
              _address,
              lovelace_change,
              m_key,
              input_data,
              _old_ref_script,
              output_data,
              new_ref_script,
              _link
            <- linked_list_advanced.spend_for_updating_elements_data(
            element_input_index: fee_account_input_index,
            continued_element_output_index: fee_account_output_index,
            element_input_outref: own_out_ref,
            inputs: inputs,
            outputs: outputs,
            tx_mint: mint,
          )
          expect lovelace_change >= 0
          expect new_ref_script == None
          expect Some(operator) = m_key
          expect operator |> utils.has_signed(extra_signatories)
          expect NodeData { accrued_lovelace: old_accrued } = input_data
          expect old_accrued > 0
          expect authorized_fee_lovelace == old_accrued
          let expected_output_data: Data = NodeData { accrued_lovelace: 0 }
          output_data == expected_output_data
        }
          |> finalize_linked_list(fee_accounts_policy_id)
      }
    }
  }

  else(_) {
    fail
  }
}

validator mint(
  hub_oracle_script_hash: PolicyId,
  state_queue_policy_id: PolicyId,
) {
  mint(redeemer: MintRedeemer, own_policy_id: PolicyId, self: Transaction) {
    when redeemer is {
      Init { output_index } -> {
        let Transaction { outputs, mint, .. } = self
        expect Some(root_output) = outputs |> list.at(output_index)
        expect element_output_has_no_reference_script(root_output)
        linked_list.init(
          nonce_validated: assets.quantity_of(
            mint,
            hub_oracle_script_hash,
            hub.asset_name,
          ) == 1,
          produced_element_output: root_output,
          tx_mint: mint,
          root_validator: fn(root_address, _, root_data: Data) -> Bool {
            // Enterprise script-address base case: by induction with
            // `CreateAndCredit`'s `inserted_output.address == anchor_output.address`,
            // every `fee_accounts` NFT stays pinned to an unstaked script address.
            expect
                Address {
                  payment_credential: Script(_),
                  stake_credential: None,
                }
              = root_address
            root_data == env.empty_data
          },
        )
          |> linked_list.run_root_with(own_policy_id, root_asset_name)
      }
      Deinit -> {
        let Transaction { inputs, mint, .. } = self
        expect
          assets.quantity_of(mint, hub_oracle_script_hash, hub.asset_name) == -1
        linked_list.deinit(
          inputs: inputs,
          tx_mint: mint,
          root_validator: fn(_, _, _) -> Bool { True },
        )
          |> linked_list.run_root_with(own_policy_id, root_asset_name)
      }
      CreateAndCredit {
        operator,
        credited_amount,
        anchor_element_output_index,
        inserted_node_output_index,
        state_queue_mint_redeemer_index,
      } -> {
        let Transaction { inputs, outputs, mint, redeemers, .. } = self

        // 1. Authorized exclusively by `state_queue` `MergeToConfirmedStateV1`
        //    with `CreateAndCreditFeeAccount` (which verifies `operator` and
        //    `credited_amount == producer fee sum > 0`).
        expect
            state_queue.MergeToConfirmedStateV1 {
              fee_credits: [state_queue.CreateAndCreditFeeAccount { .. }],
              ..
            }
          = redeemers
          |> utils.get_redeemer_at(
              expected_purpose: Mint(state_queue_policy_id),
              redeemer_index: state_queue_mint_redeemer_index,
            )

        expect Some(anchor_output) = outputs
          |> list.at(anchor_element_output_index)
        expect Some(inserted_output) = outputs
          |> list.at(inserted_node_output_index)
        expect element_output_has_no_reference_script(anchor_output)
        expect element_output_has_no_reference_script(inserted_output)
        // Pin full address (including `stake_credential == None`) to the
        // existing list address; `linked_list.insert_ascending` only checks
        // payment-credential equality on `new_node_output`.
        expect inserted_output.address == anchor_output.address

        // 2. Ascending linked-list insert guarantees at most one fee account
        //    per operator key and initializes `accrued_lovelace = credited_amount`.
        {
          let
              _anchor_input,
              anchor_lovelace_change,
              _m_anchor_key,
              _anchor_data,
              _inserted_lovelace,
              inserted_key,
              inserted_data,
              _inserted_link
            <- linked_list.insert_ascending(
            continued_anchor_element_output: anchor_output,
            new_node_output: inserted_output,
            inputs: inputs,
            tx_mint: mint,
          )
          expect anchor_lovelace_change >= 0
          expect inserted_key == operator
          let expected_data: Data = NodeData {
            accrued_lovelace: credited_amount,
          }
          inserted_data == expected_data
        }
          |> finalize_linked_list(own_policy_id)
      }
      CloseEmptyAccount {
        anchor_element_input_outref,
        anchor_element_output_index,
      } -> {
        let Transaction { inputs, outputs, mint, extra_signatories, .. } = self
        expect Some(anchor_output) = outputs
          |> list.at(anchor_element_output_index)
        expect element_output_has_no_reference_script(anchor_output)

        {
          let
              _anchor_input,
              anchor_lovelace_change,
              _m_anchor_key,
              _anchor_data,
              _removed_input,
              _removed_lovelace,
              removed_key,
              removed_data,
              _removed_link
            <- linked_list.remove(
            anchor_input_outref: anchor_element_input_outref,
            continued_anchor_element_output: anchor_output,
            inputs: inputs,
            tx_mint: mint,
          )
          expect anchor_lovelace_change >= 0
          expect removed_key |> utils.has_signed(extra_signatories)
          expect NodeData { accrued_lovelace: 0 } = removed_data
          True
        }
          |> finalize_linked_list(own_policy_id)
      }
    }
  }

  else(_) {
    fail
  }
}
