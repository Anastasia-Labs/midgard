use aiken/collection/list
use aiken/crypto.{VerificationKeyHash}
use aiken/interval
use aiken_design_patterns/linked_list
use cardano/assets.{PolicyId, Value}
use cardano/transaction.{
  Input, Mint, Output, OutputReference, Redeemer, Transaction,
}
use env
use midgard/common/allow_list
use midgard/common/utils
use midgard/hub_oracle as hub
use midgard/operator_directory.{
  bounty_address_v1, bounty_routing_is_exact_v1, deinit, init,
  operator_is_not_a_member, other_directory_is_untouched_v1,
}
use midgard/operator_directory/active_operators
use midgard/operator_directory/registered_operators.{
  ActivateOperator, Datum, Deinit, DeregisterOperator, DuplicateIsActive,
  DuplicateIsRegistered, DuplicateIsRetired, Init, MintRedeemer, NodeData,
  RegisterOperator, SlashDuplicateOperator, activation_time_to_node_key,
  finalize_linked_list, node_key_to_activation_time, root_asset_name,
}
use midgard/operator_directory/retired_operators

validator spend(registered_operators_mint_script_hash: ByteArray) {
  spend(
    _m_datum: Option<Data>,
    _redeemer: Redeemer,
    _own_out_ref: OutputReference,
    self: Transaction,
  ) {
    linked_list.spend_for_adding_or_removing_an_element(
      registered_operators_mint_script_hash,
      self.mint,
    )
  }

  else(_) {
    fail
  }
}

validator mint(
  retired_operators_mint_script_hash: PolicyId,
  hub_oracle_script_hash: PolicyId,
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
      RegisterOperator {
        registering_operator,
        root_output_index,
        registered_node_output_index,
        hub_oracle_ref_input_index,
        active_operators_element_ref_input_index,
        retired_operators_element_ref_input_index,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              reference_inputs,
              mint,
              validity_range,
              extra_signatories,
              ..
            }
          = self

        // 1. Transaction must be signed by the registering operator, and the
        //    deployment's operator allow-list must admit it.
        expect registering_operator |> utils.has_signed(extra_signatories)
        expect allow_list.admits(env.operator_allow_list, registering_operator)

        // 2. Transaction must refer to hub oracle's authentic UTxO.
        let
            hub.Datum {
              active_operators: active_operators_mint_script_hash,
              ..
            }
          = hub.get_datum(
          reference_inputs,
          hub_oracle_script_hash,
          hub_oracle_ref_input_index,
        )

        // 3. Registering operator must not be present in the active operators
        //    set.
        expect
          registering_operator
            |> operator_is_not_a_member(
                reference_inputs: reference_inputs,
                element_ref_input_index: active_operators_element_ref_input_index,
              )
            |> active_operators.finalize_linked_list(
                active_operators_mint_script_hash,
              )

        // 4. Linked list insertion outputs must exist at specified indices.
        expect Some(root_output) = outputs |> list.at(root_output_index)
        expect Some(registered_node_output) = outputs
          |> list.at(registered_node_output_index)

        // 5. Inserting the new node into the linked list must be proper.
        //
        //    NOTE: "Prepending" is the *intended* scenario. However, since the
        //          upper bound of the transaction's validity range determines
        //          the operator's activation time (which is also the new node's
        //          key), it is possible for it to be much larger than what it
        //          should be. Requiring the new nodes to be prepended (i.e.
        //          expecting their anchors to be root elements) would cause
        //          registered operators after such badly formed nodes to wait
        //          unnecessarily longer.
        {
          let
              _anchor_input,
              anchor_lovelace_change,
              _m_anchor_key,
              _anchor_data,
              registered_node_lovelace,
              registered_node_key,
              registered_node_data,
              _registered_node_link
            <- linked_list.insert_descending(
            continued_anchor_element_output: root_output,
            new_node_output: registered_node_output,
            inputs: inputs,
            tx_mint: mint,
          )

          // 6. Anchor's Lovelace must be preserved.
          expect anchor_lovelace_change >= 0

          // 7. The Lovelace in the registered node must equal the
          //    `required_bond` Midgard parameter.
          expect registered_node_lovelace == env.required_bond

          // 8. Let `activation_time` be equal to the sum of the Midgard
          //    `registration_duration` protocol parameter and the inclusive
          //    upper bound of the transaction's validity interval.
          let activation_time = env.registration_duration + utils.get_inclusive_upper_bound_of_interval(
            validity_range,
          )

          // 9. The key of registered node must match the big-endian encoding of
          //    `activation_time`
          expect
            registered_node_key == activation_time_to_node_key(activation_time)

          // 10. Registering operator must not be present in the retired
          //     operators set.
          expect
            registering_operator
              |> operator_is_not_a_member(
                  reference_inputs: reference_inputs,
                  element_ref_input_index: retired_operators_element_ref_input_index,
                )
              |> retired_operators.finalize_linked_list(
                  retired_operators_mint_script_hash,
                )

          // 11. Registered node's data must carry the registering operator.
          let expected_node_data: Data = NodeData {
            operator: registering_operator,
          }
          expect registered_node_data == expected_node_data

          // Done.
          True
        }
          |> finalize_linked_list(own_policy_id)
      }
      ActivateOperator {
        activating_operator,
        anchor_element_input_outref,
        anchor_element_output_index,
        hub_oracle_ref_input_index,
        retired_operators_element_ref_input_index,
        active_operators_redeemer_index,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              reference_inputs,
              mint,
              redeemers,
              validity_range,
              ..
            }
          = self

        // 1. Transaction must refer to hub oracle's authentic UTxO.
        let
            hub.Datum {
              active_operators: active_operators_mint_script_hash,
              ..
            }
          = hub.get_datum(
          reference_inputs,
          hub_oracle_script_hash,
          hub_oracle_ref_input_index,
        )

        // 2. `ActivateOperator` minting redeemer of the active operators script
        //    must be invoked with a matching operator pub key hash.
        expect
            active_operators.ActivateOperator {
              new_active_operator_key,
              active_operators_set_was_empty,
              ..
            }
          = redeemers
          |> utils.get_redeemer_at(
              expected_purpose: Mint(active_operators_mint_script_hash),
              redeemer_index: active_operators_redeemer_index,
            )
        expect new_active_operator_key == activating_operator

        // 3. Activating operator must not have been retired.
        expect
          activating_operator
            |> operator_is_not_a_member(
                reference_inputs: reference_inputs,
                element_ref_input_index: retired_operators_element_ref_input_index,
              )
            |> retired_operators.finalize_linked_list(
                retired_operators_mint_script_hash,
              )

        // 4. Removal of the activating node from the registered operator set
        //    must be valid.
        let removed_node_key, removed_node_link <- remove_operator_and_get_node_info(
          own_policy_id,
          activating_operator,
          anchor_element_input_outref,
          anchor_element_output_index,
          inputs,
          outputs,
          mint,
        )

        // 5. The `activation_time` of the removed node (retrieved from its
        //    key) must be in the past. If the active operators set is empty,
        //    the earliest registered operator can activate immediately to
        //    restore liveness.
        let activation_time = node_key_to_activation_time(removed_node_key)
        expect or {
            validity_range |> interval.is_entirely_after(activation_time),
            and {
              // The registered operators list is ordered descending by
              // activation time, so a node with no link is the earliest one.
              removed_node_link == None,
              active_operators_set_was_empty,
            },
          }

        // Done.
        True
      }
      DeregisterOperator {
        deregistering_operator,
        anchor_element_input_outref,
        anchor_element_output_index,
      } -> {
        let Transaction { inputs, outputs, mint, extra_signatories, .. } = self

        // 1. Transaction must be signed by the deregistering operator.
        expect deregistering_operator |> utils.has_signed(extra_signatories)

        // 2. Removal of the deregistering operator's node from the registered
        //    operator set must be valid.
        let _removed_node_key, _removed_node_link <- remove_operator_and_get_node_info(
          own_policy_id,
          deregistering_operator,
          anchor_element_input_outref,
          anchor_element_output_index,
          inputs,
          outputs,
          mint,
        )

        // Done.
        True
      }
      SlashDuplicateOperator {
        duplicate_operator,
        anchor_element_input_outref,
        anchor_element_output_index,
        duplicate_node_ref_input_index,
        duplicate_operator_status,
        bounty_claimant,
      } -> {
        let
            Transaction {
              inputs,
              outputs,
              reference_inputs,
              mint,
              fee,
              extra_signatories,
              ..
            }
          = self

        // The proof node is read from `reference_inputs` and is not compared
        // with the node being removed: the ledger requires a transaction's
        // reference inputs to be disjoint from its inputs (for PlutusV3
        // contexts from protocol version 11), so a node can never serve as
        // its own proof and a lone honest registration cannot be slashed.
        // 1. `slashing_penalty` must be paid via the transaction fee, which is
        //    the pinned destination of the penalty (decision 0002 §2.3).
        expect fee == env.slashing_penalty

        // 1a. The bounty claimant named in the redeemer must sign: nothing
        //     earlier in a duplicate-registration slash authenticates it.
        expect bounty_claimant |> utils.has_signed(extra_signatories)

        // 1b. The rest of the removed bond, exactly `env.fraud_prover_reward`,
        //     must reach the claimant (decision 0002 §2.3).
        expect
          bounty_routing_is_exact_v1(
            outputs,
            bounty_address_v1(bounty_claimant),
            env.fraud_prover_reward,
          )

        // 1c. Allow one operator slash per transaction: the retired-operators
        //     policy may not mint or burn alongside this slash, and an
        //     active-operators slash refuses this one. With 1 and 1b, the fee
        //     and the bounty then account for this registered bond alone.
        expect
          other_directory_is_untouched_v1(
            mint,
            retired_operators_mint_script_hash,
          )

        // 2. Removal of the duplicate operator's node from the registered
        //    operator set must be valid.
        let _removed_node_key, _removed_node_link <- remove_operator_and_get_node_info(
          own_policy_id,
          duplicate_operator,
          anchor_element_input_outref,
          anchor_element_output_index,
          inputs,
          outputs,
          mint,
        )

        // 3. A reference input must exist at the specified index.
        expect Some(Input { output: duplicate_node_ref_utxo, .. }) = reference_inputs
          |> list.at(duplicate_node_ref_input_index)

        // Depending on where the existing duplicate operator resides, it must
        // be shown that the referenced input is a member of an associated
        // operator set, with a matching operator pub key hash.
        when duplicate_operator_status is {
          DuplicateIsRegistered ->
            // 4a. Referenced element must be a node in the registered operators
            //     set with an operator key that matches the removed operator.
            {
              let _node_address, _node_lovelace, _m_key, node_data, _node_link
                <- linked_list.get_element_info(duplicate_node_ref_utxo)
              expect NodeData { operator: node_operator } = node_data
              expect node_operator == duplicate_operator

              // Done.
              True
            }
              |> finalize_linked_list(own_policy_id)
          DuplicateIsActive { hub_oracle_ref_input_index } -> {
            // 4b. Since the active operators policy ID is not a parameter here,
            //     the transaction must refer to hub oracle's authentic UTxO for
            //     retrieval of the policy ID.
            let hub_datum = hub.get_datum(
              reference_inputs,
              hub_oracle_script_hash,
              hub_oracle_ref_input_index,
            )

            // 5b. Referenced element must be a node in the active operators
            //     set, with a key that matches the removed node.
            {
              let _node_address, _node_lovelace, m_key, _node_data, _node_link
                <- linked_list.get_element_info(duplicate_node_ref_utxo)
              expect Some(active_operator) = m_key
              expect active_operator == duplicate_operator

              // Done.
              True
            }
              |> active_operators.finalize_linked_list(
                  hub_datum.active_operators,
                )
          }
          DuplicateIsRetired ->
            // 4c. Referenced element must be a node in the retired operators
            //     set, with a key that matches the removed node.
            {
              let _node_address, _node_lovelace, m_key, _node_data, _node_link
                <- linked_list.get_element_info(duplicate_node_ref_utxo)
              expect Some(retired_operator) = m_key
              expect retired_operator == duplicate_operator

              // Done.
              True
            }
              |> retired_operators.finalize_linked_list(
                  retired_operators_mint_script_hash,
                )
        }
      }
    }
  }

  else(_) {
    fail
  }
}

fn remove_operator_and_get_node_info(
  own_policy_id: PolicyId,
  removed_operator: VerificationKeyHash,
  anchor_element_input_outref: OutputReference,
  anchor_element_output_index: Int,
  inputs: List<Input>,
  outputs: List<Output>,
  mint: Value,
  custom_validator: fn(linked_list.NodeKey, linked_list.Link) -> Bool,
) -> Bool {
  // 1. Linked list output for removal must exist at specified index.
  expect Some(anchor_element_output) = outputs
    |> list.at(anchor_element_output_index)

  // 2. Removal of the operator node from the registered operator set must be
  //    valid.
  {
    let
        _anchor_input,
        anchor_lovelace_change,
        _m_anchor_key,
        _anchor_data,
        _removed_node_input,
        _removed_node_lovelace,
        removed_node_key,
        removed_node_data,
        removed_node_link
      <- linked_list.remove(
      anchor_input_outref: anchor_element_input_outref,
      continued_anchor_element_output: anchor_element_output,
      inputs: inputs,
      tx_mint: mint,
    )

    // 3. ADA bond of the anchor node (or min required ADA if anchor is root)
    //    must be preserved.
    expect anchor_lovelace_change >= 0

    // 4. The operator of removed node must match the provided
    //    `removed_operator`.
    expect NodeData { operator } = removed_node_data
    expect removed_operator == operator

    // 5.  The custom validation must pass.
    expect custom_validator(removed_node_key, removed_node_link)

    // Done.
    True
  }
    |> finalize_linked_list(own_policy_id)
}
