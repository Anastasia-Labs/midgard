use aiken/collection/list
use aiken/crypto.{VerificationKeyHash}
use aiken/math.{max}
use aiken_design_patterns/linked_list
use cardano/assets.{PolicyId}
use cardano/transaction.{
  Input, Mint, Output, OutputReference, Redeemer, ScriptPurpose, Transaction,
  ValidityRange,
}
use env
use midgard/common/types.{PosixTime}
use midgard/common/utils
use midgard/hub_oracle as hub
use midgard/ledger_state
use midgard/operator_directory.{
  ActiveOperatorsDirectory, deinit, init, other_directory_is_untouched_v1,
  slash_fraudulent_operator_and_get_info,
  validate_transferred_operator_insertion,
}
use midgard/operator_directory/active_operators.{
  ActivateOperator, Datum, Deinit, Init, ListStateTransition, MintRedeemer,
  NodeData, OperatorRemovalSchedulerSync, RetireOperator, ShowOperatorIsInactive,
  ShowSchedulerIsAdvancing, SlashOperator, SpendRedeemer, StrikeForInactivity,
  UpdateBondHoldNewDefense, UpdateBondHoldNewState, finalize_linked_list,
  root_asset_name,
}
use midgard/operator_directory/registered_operators
use midgard/operator_directory/retired_operators
use midgard/scheduler
use midgard/state_queue

validator spend(
  active_operators_mint_script_hash: PolicyId,
  hub_oracle_script_hash: PolicyId,
) {
  spend(
    _datum: Option<Datum>,
    redeemer: SpendRedeemer,
    own_out_ref: OutputReference,
    self: Transaction,
  ) {
    when redeemer is {
      ListStateTransition ->
        linked_list.spend_for_adding_or_removing_an_element(
          active_operators_mint_script_hash,
          self.mint,
        )
      UpdateBondHoldNewState {
        active_operator,
        active_node_input_index,
        active_node_output_index,
        hub_oracle_ref_input_index,
        state_queue_redeemer_index,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              reference_inputs,
              redeemers,
              mint,
              validity_range,
              ..
            }
          = self

        // 1. Spend and reproduce the active operator node without altering the
        //    linked list structure, preserving bond lovelace and inactivity
        //    strikes while advancing `bond_unlock_time` monotonically.
        {
          let
              _active_node_address,
              lovelace_change,
              m_operator,
              active_node_input_data,
              active_node_output_data,
              _active_node_link
            <- linked_list.spend_for_updating_elements_data(
            element_input_index: active_node_input_index,
            continued_element_output_index: active_node_output_index,
            element_input_outref: own_out_ref,
            inputs: inputs,
            outputs: outputs,
            tx_mint: mint,
          )
          expect lovelace_change >= 0
          expect Some(active_operator) == m_operator
          expect
              NodeData {
                inactivity_strikes,
                bond_unlock_time: old_bond_unlock_time,
              }
            = active_node_input_data
          let valid_to = utils.get_inclusive_upper_bound_of_interval(
            validity_range,
          )
          let new_bond_unlock_time = valid_to + ledger_state.block_maturity_duration_v1
          let expected_active_node_output_data: Data = NodeData {
            bond_unlock_time: Some(
              max_bond_unlock_time(new_bond_unlock_time, old_bond_unlock_time),
            ),
            inactivity_strikes,
          }
          expect active_node_output_data == expected_active_node_output_data

          // 2. Transaction must mint a block node at state queue with the
          //    CommitBlockHeader redeemer for this operator.
          let hub_datum = hub.get_datum(
            reference_inputs,
            hub_oracle_script_hash,
            hub_oracle_ref_input_index,
          )
          expect
              state_queue.CommitBlockHeader {
                operator: state_queue_redeemer_operator,
                ..
              }
            = redeemers
            |> utils.get_redeemer_at(
                expected_purpose: Mint(hub_datum.state_queue),
                redeemer_index: state_queue_redeemer_index,
              )
          expect state_queue_redeemer_operator == active_operator
          True
        }
          |> finalize_linked_list(active_operators_mint_script_hash)
      }
      UpdateBondHoldNewDefense {
        active_operator,
        active_node_input_index,
        active_node_output_index,
      } -> {
        let Transaction { inputs, outputs, mint, extra_signatories, .. } = self
        {
          let
              _active_node_address,
              lovelace_change,
              m_operator,
              active_node_input_data,
              active_node_output_data,
              _active_node_link
            <- linked_list.spend_for_updating_elements_data(
            element_input_index: active_node_input_index,
            continued_element_output_index: active_node_output_index,
            element_input_outref: own_out_ref,
            inputs: inputs,
            outputs: outputs,
            tx_mint: mint,
          )

          // 1. The node keeps its lovelace exactly: the bond is never a fee
          //    source.
          expect lovelace_change == 0

          // 2. The node is the signing operator's.
          expect Some(active_operator) == m_operator
          expect list.has(extra_signatories, active_operator)

          // 3. Only the hold changes, and it never shortens.
          expect
              NodeData {
                inactivity_strikes,
                bond_unlock_time: old_bond_unlock_time,
              }
            = active_node_input_data
          expect
              NodeData {
                inactivity_strikes: output_inactivity_strikes,
                bond_unlock_time: Some(new_bond_unlock_time),
              }
            = active_node_output_data
          expect output_inactivity_strikes == inactivity_strikes
          expect
            max_bond_unlock_time(new_bond_unlock_time, old_bond_unlock_time) == new_bond_unlock_time

          // Done.
          True
        }
          |> finalize_linked_list(active_operators_mint_script_hash)
      }
      StrikeForInactivity {
        active_node_input_index,
        active_node_output_index,
        operator,
        active_node_link: active_node_link_from_redeemer,
        scheduler_input_index,
        scheduler_redeemer_index,
        hub_oracle_ref_input_index,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              mint,
              reference_inputs,
              redeemers,
              ..
            }
          = self

        // Validate the scheduler UTxO is updated accordingly.
        // 1. The authentic hub oracle UTxO must be provided as a reference
        //    input.
        let hub_datum = hub.get_datum(
          reference_inputs,
          hub_oracle_script_hash,
          hub_oracle_ref_input_index,
        )

        // 2. The skipped node index in the scheduler's spending redeemer must
        //    match the active node index here.
        expect
            scheduler.SpendRedeemer {
              advancing_approach: scheduler_advancing_approach,
              ..
            }
          = utils.get_spending_redeemer_data_at(
          hub_datum.scheduler_addr,
          scheduler_input_index,
          scheduler_redeemer_index,
          inputs,
          redeemers,
        )
        expect
          when scheduler_advancing_approach is {
            scheduler.RewindDueToSkippedOperator {
              skipped_operator_node_input_index,
              ..
            } |
            scheduler.GoToNextDueToSkippedOperator {
              skipped_operator_node_input_index,
              ..
            } -> active_node_input_index == skipped_operator_node_input_index
            _ -> False
          }

        // Validate inactive operator's strike count is incremented properly.
        // 3. Spending and reproducing the linked list node must be proper.
        {
          let
              _active_node_address,
              lovelace_change,
              m_operator,
              active_node_input_data,
              active_node_output_data,
              correct_active_node_link
            <- linked_list.spend_for_updating_elements_data(
            element_input_index: active_node_input_index,
            continued_element_output_index: active_node_output_index,
            element_input_outref: own_out_ref,
            inputs: inputs,
            outputs: outputs,
            tx_mint: mint,
          )

          // 4. ADA of the node must be preserved.
          expect lovelace_change >= 0

          // 5. The indicated operator in redeemer must match the key of the
          //    spent node.
          expect Some(operator) == m_operator

          // 6. The active node's link specified in the redeemer must be
          //    correct for other contracts to use.
          expect active_node_link_from_redeemer == correct_active_node_link

          // 7. The underlying data must only have its strike counts
          //    incremented.
          expect
              NodeData {
                inactivity_strikes: input_strikes,
                bond_unlock_time: input_bond_unlock_time,
              }
            = active_node_input_data
          let new_inactivity_strikes = input_strikes + 1
          let expected_output_node_data: Data = NodeData {
            inactivity_strikes: new_inactivity_strikes,
            bond_unlock_time: input_bond_unlock_time,
          }
          expect active_node_output_data == expected_output_node_data

          // 8. The new strikes count must not exceed the maximum allowed. This
          //    is there to cover one specific edge case: If the appointed
          //    operator is the only member of the active operators set,
          //    inactivity causes the scheduler to rewind back to the same
          //    operator. Allowing this to happen indefinitely, gives an
          //    attacker the opportunity to constantly spend the operator's node
          //    UTxO and prevent the retirement transaction to go through.
          //
          //    With this check in place, the operator's UTxO cannot be spent
          //    for strikes any further, and the node will be free for transfer
          //    to the retired set.
          expect new_inactivity_strikes <= env.max_inactivity_strikes

          // Done.
          True
        }
          |> finalize_linked_list(active_operators_mint_script_hash)
      }
    }
  }

  else(_) {
    fail
  }
}

validator mint(
  hub_oracle_script_hash: PolicyId,
  registered_operators_policy_id: PolicyId,
  retired_operators_policy_id: PolicyId,
  lost_defense_receipt_policy_id: PolicyId,
) {
  mint(redeemer: MintRedeemer, own_policy_id: PolicyId, self: Transaction) {
    when redeemer is {
      Init { output_index } ->
        init(
          hub_oracle_script_hash,
          own_policy_id,
          root_asset_name,
          output_index,
          self,
        )
      Deinit ->
        deinit(hub_oracle_script_hash, own_policy_id, root_asset_name, self)
      ActivateOperator {
        new_active_operator_key,
        active_operator_anchor_element_output_index,
        active_operator_inserted_node_output_index,
        registered_operators_redeemer_index,
        active_operators_set_was_empty,
      } -> {
        let Transaction { inputs, outputs, mint, redeemers, .. } = self

        // 1. Generic validations for operator transfer must pass.
        {
          let
              inserted_node_data,
              m_active_operator_anchor_key,
              inserted_active_operator_link
            <- validate_transferred_operator_insertion(
            new_active_operator_key,
            registered_operators_policy_id,
            registered_operators_redeemer_index,
            fn(registered_operators_redeemer_data) -> (
              VerificationKeyHash,
              Bool,
            ) {
              expect
                  registered_operators.ActivateOperator {
                    activating_operator,
                    ..
                  }
                = registered_operators_redeemer_data
              (activating_operator, False)
            },
            active_operator_anchor_element_output_index,
            active_operator_inserted_node_output_index,
            inputs,
            outputs,
            mint,
            redeemers,
          )

          // 2. Newly activated operator must not have any outstanding bond hold.
          let expected_inserted_node_data: Data = NodeData {
            bond_unlock_time: None,
            inactivity_strikes: 0,
          }
          expect inserted_node_data == expected_inserted_node_data

          // 3. Signal whether the active operators set was empty before the
          //    insertion, so the registered operators set can rely on it
          //    without re-validating active elements.
          expect active_operators_set_was_empty == and {
              m_active_operator_anchor_key == None,
              inserted_active_operator_link == None,
            }

          // Done.
          True
        }
          |> finalize_linked_list(own_policy_id)
      }
      RetireOperator {
        active_operator_key,
        hub_oracle_ref_input_index,
        active_operator_anchor_element_input_outref,
        active_operator_anchor_element_output_index,
        retired_operators_redeemer_index,
        penalize_for_inactivity,
        operator_removal_scheduler_sync,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              mint,
              reference_inputs,
              redeemers,
              extra_signatories,
              ..
            }
          = self

        // 1. Retired operators directory must insert a new node via the
        //    `RetireOperator` redeemer, with a matching operator key.
        expect
            retired_operators.RetireOperator {
              new_retired_operator_key,
              bond_unlock_time: retired_operators_redeemer_bond_unlock_time,
              ..
            }
          = redeemers
          |> utils.get_redeemer_at(
              expected_purpose: Mint(retired_operators_policy_id),
              redeemer_index: retired_operators_redeemer_index,
            )
        expect active_operator_key == new_retired_operator_key

        // 2. Transaction must refer to the authentic hub oracle UTxO.
        let hub_datum = hub.get_datum(
          reference_inputs,
          hub_oracle_script_hash,
          hub_oracle_ref_input_index,
        )

        // 3. Specified output for removal of the active operator's node from
        //    the linked list must exist at its index.
        expect Some(active_operator_anchor_element_output) = outputs
          |> list.at(active_operator_anchor_element_output_index)

        // 4. Linked list's removal logic must be valid for the specified
        //    anchor outref and output.
        {
          let
              _anchor_input,
              anchor_lovelace_change,
              m_anchor_key,
              _anchor_data,
              _active_operator_removed_node_input,
              _active_operator_lovelace,
              active_operator_node_key,
              active_operator_node_data,
              active_operator_node_link
            <- linked_list.remove(
            anchor_input_outref: active_operator_anchor_element_input_outref,
            continued_anchor_element_output: active_operator_anchor_element_output,
            inputs: inputs,
            tx_mint: mint,
          )

          // 5. Anchor element's ADA must be preserved.
          expect anchor_lovelace_change >= 0

          // 6. Key of the removing node must match the operator key specified
          //    via the redeemer.
          expect active_operator_key == active_operator_node_key

          // 7. Ensure scheduler datum is getting updated if needed, or show
          //    that it doesn't need to.
          expect
            operator_removal_scheduler_sync
              |> validate_scheduler_syncs_with_operator_removal(
                  active_operator_key,
                  m_anchor_key,
                  active_operator_node_link,
                  hub_datum,
                  inputs,
                  reference_inputs,
                  redeemers,
                )

          expect
              NodeData {
                inactivity_strikes,
                bond_unlock_time: removing_nodes_bond_unlock_time,
              }
            = active_operator_node_data

          // 8. The `bond_unlock_time` redeemer argument from the retired
          //    operators directory must match the removing node's datum. This
          //    allows the minting of the retired operator's node to be able to
          //    rely on its correctness.
          expect
            removing_nodes_bond_unlock_time == retired_operators_redeemer_bond_unlock_time

          if penalize_for_inactivity {
            // 9a. Since retired operators minting script relies on the penalty
            //     flag here, its correctness must be verified.
            expect inactivity_strikes >= env.max_inactivity_strikes

            // 10a. With enough strikes, anyone can partially slash the
            //      operator,
            expect self.fee == env.inactivity_slashing_penalty

            // Done.
            True
          } else {
            // 9b. The penalty flag must be valid.
            expect inactivity_strikes < env.max_inactivity_strikes

            // 10b. The retiring operator must consent to the transaction.
            expect active_operator_key |> utils.has_signed(extra_signatories)

            // Done.
            True
          }
        }
          |> finalize_linked_list(own_policy_id)
      }
      SlashOperator { slashing_arguments, operator_removal_scheduler_sync } -> {
        // 0. Allow one operator slash per transaction: no other operator
        //    directory may mint or burn alongside this one.
        let mint = self.mint
        expect and {
            other_directory_is_untouched_v1(
              mint,
              registered_operators_policy_id,
            ),
            other_directory_is_untouched_v1(mint, retired_operators_policy_id),
          }

        {
          let
              slashed_operator_from_redeemer,
              m_anchor_key,
              slashed_operator_node_link,
              hub_datum,
              inputs,
              reference_inputs,
              redeemers
            <- slash_fraudulent_operator_and_get_info(
            hub_oracle_script_hash,
            lost_defense_receipt_policy_id,
            ActiveOperatorsDirectory,
            slashing_arguments,
            self,
          )

          // 1. If operator is currently active, validate scheduler datum is
          //    getting updated. Otherwise, show the currently appointed
          //    operator is different from the slashing operator.
          expect
            operator_removal_scheduler_sync
              |> validate_scheduler_syncs_with_operator_removal(
                  slashed_operator_from_redeemer,
                  m_anchor_key,
                  slashed_operator_node_link,
                  hub_datum,
                  inputs,
                  reference_inputs,
                  redeemers,
                )

          // Done.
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

fn max_bond_unlock_time(
  new_bond_unlock_time: PosixTime,
  old_bond_unlock_time: Option<PosixTime>,
) -> PosixTime {
  when old_bond_unlock_time is {
    None -> new_bond_unlock_time
    Some(old_bond_unlock_time) ->
      max(new_bond_unlock_time, old_bond_unlock_time)
  }
}

/// If the subject operator is currently appointed active, this function
/// validates scheduler UTxO is spent. Otherwise, shows that the currently
/// appointed operator is different from the subject operator.
fn validate_scheduler_syncs_with_operator_removal(
  operator_removal_scheduler_sync: OperatorRemovalSchedulerSync,
  subject_operator: VerificationKeyHash,
  subject_operators_anchor_key: Option<linked_list.NodeKey>,
  subject_operators_link: linked_list.Link,
  hub_datum: hub.Datum,
  inputs: List<Input>,
  reference_inputs: List<Input>,
  redeemers: Pairs<ScriptPurpose, Redeemer>,
) -> Bool {
  when operator_removal_scheduler_sync is {
    ShowOperatorIsInactive { scheduler_ref_input_index } -> {
      let scheduler_datum = reference_inputs
        |> scheduler.get_datum(hub_datum.scheduler, scheduler_ref_input_index)
      when scheduler_datum is {
        scheduler.NoActiveOperators -> True
        scheduler.ActiveOperator { operator, .. } ->
          operator != subject_operator
      }
    }
    ShowSchedulerIsAdvancing {
      scheduler_input_index,
      scheduler_redeemer_index,
      removing_operators_anchor_element_key,
      removing_operator_is_the_last_member,
    } -> {
      // Redeemer arguments must be validated for scheduler to use.
      expect
        removing_operators_anchor_element_key == subject_operators_anchor_key

      let (scheduler_datum_data, scheduler_redeemer_data) = utils.get_inline_datum_and_spending_redeemer_data_at(
        hub_datum.scheduler_addr,
        scheduler_input_index,
        scheduler_redeemer_index,
        inputs,
        redeemers,
      )
      expect scheduler.ActiveOperator { operator, .. } = scheduler_datum_data
      expect scheduler.SpendRedeemer { advancing_approach, .. } = scheduler_redeemer_data
      expect operator == subject_operator
      expect
        when advancing_approach is {
          scheduler.GoToNextDueToOperatorRemoval { .. } |
          scheduler.RewindDueToOperatorRemoval { .. } -> True
          _ -> False
        }
      when subject_operators_link is {
        None -> removing_operator_is_the_last_member == True
        Some(_) -> removing_operator_is_the_last_member == False
      }
    }
  }
}
