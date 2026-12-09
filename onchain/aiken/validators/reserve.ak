//// Withdraw-zero reserve spending & observer validators.
////
//// Design & ExUnit tradeoffs (`onchain/aiken/AGENTS.md`):
//// - `spend(reserve_observer)` delegates every reserve UTxO spend to the
////   rewarding `withdraw` observer via zero withdrawal (`NoDatum` required).
//// - `withdraw(hub_oracle, withdrawal_retirement_observer)` uses:
////   1. A hand-rolled single-pass `tx.inputs` traversal (typed `let Output`
////      destructuring + inlined ADA-only fast path) matching every input with
////      `payment_credential == reserve_addr.payment_credential`. This makes
////      omitting a reserve input or bypassing via a staked address impossible,
////      adds zero input indices to the redeemer, and cuts ExUnits 2.6x-3.0x
////      vs stdlib on 35-input `ConsolidateReserve`.
////   2. A fixed 40-byte zero mask (`zero_mask_40`, 320 bits — fail-closed
////      above index 319) with `write_bits`/`count_set_bits` plus 8x-unrolled
////      `at_8x` for arbitrary-order reserve outputs and payout-index
////      disjointness (2.7x-3.7x cheaper than full output scan).
////   3. Direct 2-pointer sorted `tokens_gte` (zero `assets.negate`/flatten).

use aiken/builtin
use aiken/crypto.{ScriptHash}
use aiken/primitive/bytearray
use cardano/address.{Address, Credential, Inline, Script, VerificationKey}
use cardano/assets.{AssetName, PolicyId, Value}
use cardano/certificate.{Certificate, RegisterCredential, UnregisterCredential}
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction, Withdraw,
}
use cardano/transaction as tx
use midgard/common/utils
use midgard/common/value_data
use midgard/event_history/mutation.{RemovalSegment}
use midgard/event_history/retirement
use midgard/fee_accounts
use midgard/hub_oracle as hub
use midgard/ledger_state
use midgard/reserve

/// Threshold above which a single over-packed multi-asset reserve UTxO may be
/// split `1 -> 2` into two strictly smaller UTxOs (less than half of Cardano's
/// 5,000 B `maxValSize`, so any two UTxOs `<= 2,400 B` already fit in one).
const overpacked_split_threshold_bytes: Int = 2_400

fn collect_reserve_inputs_go(
  inputs: List<Input>,
  reserve_payment_cred_data: Data,
  count: Int,
  acc_ada: Int,
  acc_tokens: Pairs<Data, Data>,
  first_val_data: Data,
) -> (Int, Int, Pairs<Data, Data>, Data) {
  when inputs is {
    [] -> (count, acc_ada, acc_tokens, first_val_data)
    [inp, ..rest] -> {
      let Output { address, value, reference_script, .. } = inp.output
      let pay_cred_data: Data = address.payment_credential
      if builtin.equals_data(pay_cred_data, reserve_payment_cred_data) {
        // `reserve.spend` already enforces `datum == None` (`NoDatum`) on every
        // spent reserve input; only `reference_script == None` needs checking here.
        let ref_data: Data = reference_script
        expect builtin.equals_data(ref_data, value_data.none_ref_data)
        let val_data: Data = value
        let next_first = if count == 0 {
          val_data
        } else {
          first_val_data
        }
        // Inlined ADA-only fast path avoids `split_ada_and_tokens` 2-tuple boxing.
        when builtin.un_map_data(val_data) is {
          [only] ->
            if builtin.equals_data(
              builtin.fst_pair(only),
              value_data.ada_policy_data,
            ) {
              let ada = builtin.un_i_data(
                builtin.snd_pair(
                  builtin.head_list(builtin.un_map_data(builtin.snd_pair(only))),
                ),
              )
              collect_reserve_inputs_go(
                rest,
                reserve_payment_cred_data,
                count + 1,
                acc_ada + ada,
                acc_tokens,
                next_first,
              )
            } else {
              collect_reserve_inputs_go(
                rest,
                reserve_payment_cred_data,
                count + 1,
                acc_ada,
                value_data.merge_token_maps_opt(acc_tokens, [only]),
                next_first,
              )
            }
          _ -> {
            let (ada, toks) = value_data.split_ada_and_tokens(val_data)
            collect_reserve_inputs_go(
              rest,
              reserve_payment_cred_data,
              count + 1,
              acc_ada + ada,
              value_data.merge_token_maps_opt(acc_tokens, toks),
              next_first,
            )
          }
        }
      } else {
        collect_reserve_inputs_go(
          rest,
          reserve_payment_cred_data,
          count,
          acc_ada,
          acc_tokens,
          first_val_data,
        )
      }
    }
  }
}

fn collect_reserve_outputs_go(
  indices: List<Int>,
  outputs: List<Output>,
  reserve_addr_data: Data,
  count: Int,
  acc_ada: Int,
  acc_tokens: Pairs<Data, Data>,
  val0: Data,
  val1: Data,
) -> (Int, Int, Pairs<Data, Data>, Data, Data) {
  when indices is {
    [] -> (count, acc_ada, acc_tokens, val0, val1)
    [idx, ..rest] -> {
      let Output { address, value, datum, reference_script } = value_data.at_8x(
        outputs,
        idx,
      )
      let addr_data: Data = address
      expect builtin.equals_data(addr_data, reserve_addr_data)
      let datum_data: Data = datum
      expect builtin.equals_data(datum_data, value_data.no_datum_data)
      let ref_data: Data = reference_script
      expect builtin.equals_data(ref_data, value_data.none_ref_data)
      let val_data: Data = value
      let next_val0 = if count == 0 {
        val_data
      } else {
        val0
      }
      let next_val1 = if count == 1 {
        val_data
      } else {
        val1
      }
      // Inlined ADA-only fast path avoids `split_ada_and_tokens` 2-tuple boxing.
      when builtin.un_map_data(val_data) is {
        [only] ->
          if builtin.equals_data(
            builtin.fst_pair(only),
            value_data.ada_policy_data,
          ) {
            let ada = builtin.un_i_data(
              builtin.snd_pair(
                builtin.head_list(builtin.un_map_data(builtin.snd_pair(only))),
              ),
            )
            collect_reserve_outputs_go(
              rest,
              outputs,
              reserve_addr_data,
              count + 1,
              acc_ada + ada,
              acc_tokens,
              next_val0,
              next_val1,
            )
          } else {
            collect_reserve_outputs_go(
              rest,
              outputs,
              reserve_addr_data,
              count + 1,
              acc_ada,
              value_data.merge_token_maps_opt(acc_tokens, [only]),
              next_val0,
              next_val1,
            )
          }
        _ -> {
          let (ada, toks) = value_data.split_ada_and_tokens(val_data)
          collect_reserve_outputs_go(
            rest,
            outputs,
            reserve_addr_data,
            count + 1,
            acc_ada + ada,
            value_data.merge_token_maps_opt(acc_tokens, toks),
            next_val0,
            next_val1,
          )
        }
      }
    }
  }
}

/// Extracts `funds_output_index` (field 0) from each raw-`Data`
/// `WithdrawalRetirementItem` without decoding any MPF proof already validated
/// by `withdrawal_retirement_observer`.
fn extract_withdrawal_funds_indices_data(
  items: List<Data>,
  count: Int,
  acc: List<Int>,
) -> (Int, List<Int>) {
  when items is {
    [] -> (count, acc)
    [item, ..rest] -> {
      let funds_idx = builtin.un_i_data(
        builtin.head_list(builtin.snd_pair(builtin.un_constr_data(item))),
      )
      extract_withdrawal_funds_indices_data(rest, count + 1, [funds_idx, ..acc])
    }
  }
}

/// Reserve spending validator: requires `NoDatum` and delegates unconditionally
/// to the withdraw-zero `reserve_observer` rewarding script.
/// Shared hot-path helper collecting all `reserve_addr` inputs (`in_count >= 1`)
/// and the distinct `reserve_output_indices` outputs (checked disjoint from
/// `initial_mask` with `initial_mask_bits` already set).
fn collect_reserve_io(
  inputs: List<Input>,
  outputs: List<Output>,
  reserve_addr_data: Data,
  reserve_output_indices: List<Int>,
  initial_mask: ByteArray,
  initial_mask_bits: Int,
) -> (
  Int,
  Int,
  Pairs<Data, Data>,
  Data,
  Int,
  Int,
  Pairs<Data, Data>,
  Data,
  Data,
) {
  let reserve_pay_cred_data = builtin.head_list(
    builtin.snd_pair(builtin.un_constr_data(reserve_addr_data)),
  )
  let (in_count, in_ada, in_tokens, first_in_val_data) = collect_reserve_inputs_go(
    inputs,
    reserve_pay_cred_data,
    0,
    0,
    [],
    value_data.no_datum_data,
  )
  expect in_count >= 1
  // Check uniqueness and mutual disjointness BEFORE `drop_8x` so negative or
  // out-of-range indices fail immediately in `write_bits`.
  let mask = builtin.write_bits(initial_mask, reserve_output_indices, True)
  let (out_count, out_ada, out_tokens, out0_val_data, out1_val_data) = collect_reserve_outputs_go(
    reserve_output_indices,
    outputs,
    reserve_addr_data,
    0,
    0,
    [],
    value_data.no_datum_data,
    value_data.no_datum_data,
  )
  expect builtin.count_set_bits(mask) == initial_mask_bits + out_count
  (
    in_count,
    in_ada,
    in_tokens,
    first_in_val_data,
    out_count,
    out_ada,
    out_tokens,
    out0_val_data,
    out1_val_data,
  )
}

validator spend(reserve_observer: ScriptHash) {
  spend(
    datum: Option<Data>,
    _redeemer: Data,
    _own_out_ref: OutputReference,
    tx: Transaction,
  ) {
    expect datum == None
    value_data.has_zero_withdrawal(
      tx.withdrawals,
      value_data.script_credential_data(builtin.b_data(reserve_observer)),
    )
  }

  else(_) {
    fail
  }
}

/// Withdraw-zero `reserve_observer`: accounts for 100% of spent reserve UTxOs
/// across `DirectWithdrawal` (atomic 1-tx withdrawal settlement bound to
/// `withdrawal_retirement_observer`), permissionless `ConsolidateReserve`, and
/// operator-signed `ClaimL2Fees` (bound to `fee_accounts.spend / ClaimFees`).
validator withdraw(
  hub_oracle: ScriptHash,
  withdrawal_retirement_observer: ScriptHash,
) {
  withdraw(
    redeemer: reserve.ObserverRedeemer,
    _own_credential: Credential,
    tx: Transaction,
  ) {
    let Transaction { inputs, outputs, reference_inputs, redeemers, mint, .. } = tx
    let mint_data: Data = mint
    when redeemer is {
      reserve.DirectWithdrawal {
        hub_ref_input_index,
        authorized_deficit,
        reserve_output_indices,
      } -> {
        let hf = value_data.hub_oracle_fields(
          reference_inputs,
          hub_oracle,
          hub_ref_input_index,
        )
        // HubOracle.Datum indices: 8: withdrawal, 20: reserve_addr
        let hf8 = value_data.drop_8x(hf, 8)
        let withdrawal_policy_b_data = builtin.head_list(hf8)
        let reserve_addr_data = builtin.head_list(value_data.drop_8x(hf8, 12))
        // Only the withdrawal list policy may appear in `tx.mint`, ruling out
        // co-occurring `AbsorbDeposits` or any arbitrary mint/burn.
        expect [mint_pair] = builtin.un_map_data(mint_data)
        expect
          builtin.equals_data(
            builtin.fst_pair(mint_pair),
            withdrawal_policy_b_data,
          )
        let retire_cred_data = value_data.script_credential_data(
          builtin.b_data(withdrawal_retirement_observer),
        )
        expect value_data.has_zero_withdrawal(tx.withdrawals, retire_cred_data)
        let retire_data = value_data.lookup_withdraw_redeemer_data(
          redeemers,
          retire_cred_data,
        )
        let retire_pair = builtin.un_constr_data(retire_data)
        expect builtin.fst_pair(retire_pair) == 0
        let retire_fields = builtin.snd_pair(retire_pair)
        expect
          builtin.un_i_data(builtin.head_list(retire_fields)) == hub_ref_input_index
        let action_pair = builtin.un_constr_data(
          builtin.head_list(builtin.tail_list(retire_fields)),
        )
        // Tag 1 = `retirement.SettleWithdrawals { confirmed_reference_index, segments, items, block_proofs }`.
        expect builtin.fst_pair(action_pair) == 1
        let items_data = builtin.un_list_data(
          builtin.head_list(
            builtin.tail_list(builtin.tail_list(builtin.snd_pair(action_pair))),
          ),
        )
        let (payout_count, payout_indices) = extract_withdrawal_funds_indices_data(
          items_data,
          0,
          [],
        )
        let mask1 = builtin.write_bits(utils.zero_mask_40, payout_indices, True)
        let
            (
              in_count,
              in_ada,
              in_tokens,
              _,
              out_count,
              out_ada,
              out_tokens,
              _,
              _,
            )
          = collect_reserve_io(
          inputs,
          outputs,
          reserve_addr_data,
          reserve_output_indices,
          mask1,
          payout_count,
        )
        expect out_count <= in_count
        let deficit_data: Data = authorized_deficit
        let (def_ada, def_tokens) = value_data.split_ada_and_tokens(
          deficit_data,
        )
        let covered_tokens = value_data.merge_token_maps_opt(
          out_tokens,
          def_tokens,
        )
        and {
          out_ada + def_ada >= in_ada,
          value_data.tokens_gte(covered_tokens, in_tokens),
        }
      }
      reserve.ConsolidateReserve { hub_ref_input_index, reserve_output_indices } -> {
        expect builtin.un_map_data(mint_data) == []
        let hf = value_data.hub_oracle_fields(
          reference_inputs,
          hub_oracle,
          hub_ref_input_index,
        )
        let reserve_addr_data = builtin.head_list(value_data.drop_8x(hf, 20))
        let
            (
              in_count,
              in_ada,
              in_tokens,
              first_in_val_data,
              out_count,
              out_ada,
              out_tokens,
              out0_val_data,
              out1_val_data,
            )
          = collect_reserve_io(
          inputs,
          outputs,
          reserve_addr_data,
          reserve_output_indices,
          utils.zero_mask_40,
          0,
        )
        let valid_shape = if out_count >= 1 && out_count < in_count {
          True
        } else if in_count == 1 && out_count == 2 {
          let in_bytes = bytearray.length(
            builtin.serialise_data(first_in_val_data),
          )
          let out0_bytes = bytearray.length(
            builtin.serialise_data(out0_val_data),
          )
          let out1_bytes = bytearray.length(
            builtin.serialise_data(out1_val_data),
          )
          and {
            in_bytes > overpacked_split_threshold_bytes,
            out0_bytes < in_bytes,
            out1_bytes < in_bytes,
          }
        } else {
          False
        }
        and {
          valid_shape,
          out_ada >= in_ada,
          value_data.tokens_gte(out_tokens, in_tokens),
        }
      }
      reserve.ClaimL2Fees {
        hub_ref_input_index,
        fee_account_input_index,
        fee_account_redeemer_index,
        authorized_fee_lovelace,
        reserve_output_indices,
      } -> {
        expect builtin.un_map_data(mint_data) == []
        let hf = value_data.hub_oracle_fields(
          reference_inputs,
          hub_oracle,
          hub_ref_input_index,
        )
        // HubOracle.Datum indices: 20: reserve_addr, 22: fee_accounts
        let hf20 = value_data.drop_8x(hf, 20)
        let reserve_addr_data = builtin.head_list(hf20)
        let fee_accounts_policy_b_data = builtin.head_list(
          builtin.tail_list(builtin.tail_list(hf20)),
        )
        let fee_account_input = value_data.at_8x(
          inputs,
          fee_account_input_index,
        )
        let fee_account_val_data: Data = fee_account_input.output.value
        // Every `fee_accounts` NFT is pinned to `fee_accounts.spend`, so
        // checking policy membership + `Spend(outref)` redeemer tag 2
        // (`fee_accounts.ClaimFees`) forces `fee_accounts.spend / ClaimFees` to
        // execute on `fee_account_input` (which authenticates the non-root
        // operator node, verifies signature, binds `fee_account_input_index` +
        // `authorized_fee_lovelace == old_accrued > 0`, and zeroes
        // `accrued_lovelace`).
        expect
          value_data.has_any_policy_token(
            fee_account_val_data,
            fee_accounts_policy_b_data,
          )
        let redeemers_data: Data = redeemers
        let redeemer_pair = value_data.at_8x(
          builtin.un_map_data(redeemers_data),
          fee_account_redeemer_index,
        )
        let fee_outref_data: Data = fee_account_input.output_reference
        // `ScriptPurpose.Spend` = Constr tag 1; `fee_accounts.ClaimFees` = Constr tag 2.
        expect
          builtin.equals_data(
            builtin.fst_pair(redeemer_pair),
            builtin.constr_data(1, [fee_outref_data]),
          )
        expect
          builtin.fst_pair(
            builtin.un_constr_data(builtin.snd_pair(redeemer_pair)),
          ) == 2
        let
            (
              in_count,
              in_ada,
              in_tokens,
              _,
              out_count,
              out_ada,
              out_tokens,
              _,
              _,
            )
          = collect_reserve_io(
          inputs,
          outputs,
          reserve_addr_data,
          reserve_output_indices,
          utils.zero_mask_40,
          0,
        )
        expect out_count <= in_count
        and {
          out_ada + authorized_fee_lovelace >= in_ada,
          value_data.tokens_gte(out_tokens, in_tokens),
        }
      }
    }
  }

  publish(_redeemer: Data, certificate: Certificate, _tx: Transaction) {
    // Registration enables the observer reward account. Deregistration stays
    // forbidden while the deployment is live.
    expect RegisterCredential { .. } = certificate
    True
  }

  else(_) {
    fail
  }
}

// ============================================================================
// Unit Tests
// ============================================================================

const hub_policy = #"11111111111111111111111111111111111111111111111111111111"

const reserve_spend_hash =
  #"33333333333333333333333333333333333333333333333333333333"

const reserve_observer_hash =
  #"34343434343434343434343434343434343434343434343434343434"

const withdrawal_policy =
  #"52525252525252525252525252525252525252525252525252525252"

const deposit_policy =
  #"51515151515151515151515151515151515151515151515151515151"

const withdrawal_retire_hash =
  #"55555555555555555555555555555555555555555555555555555555"

const user_vkh = #"66666666666666666666666666666666666666666666666666666666"

const tok_policy: PolicyId =
  #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const tok_name: AssetName = #"746f6b"

const fake_tx_id =
  #"0101010101010101010101010101010101010101010101010101010101010101"

fn test_hub_datum() -> hub.Datum {
  let reserve_addr = address.from_script(reserve_spend_hash)
  hub.Datum {
    registered_operators: #"44444444444444444444444444444444444444444444444444444444",
    active_operators: #"45454545454545454545454545454545454545454545454545454545",
    retired_operators: #"46464646464646464646464646464646464646464646464646464646",
    scheduler: #"47474747474747474747474747474747474747474747474747474747",
    state_queue: #"48484848484848484848484848484848484848484848484848484848",
    fraud_proof_catalogue: #"49494949494949494949494949494949494949494949494949494949",
    fraud_proof: #"50505050505050505050505050505050505050505050505050505050",
    deposit: deposit_policy,
    withdrawal: withdrawal_policy,
    tx_order: #"53535353535353535353535353535353535353535353535353535353",
    registered_operators_addr: reserve_addr,
    active_operators_addr: reserve_addr,
    retired_operators_addr: reserve_addr,
    scheduler_addr: reserve_addr,
    state_queue_addr: reserve_addr,
    fraud_proof_catalogue_addr: reserve_addr,
    fraud_proof_addr: reserve_addr,
    deposit_addr: address.from_script(deposit_policy),
    withdrawal_addr: address.from_script(withdrawal_policy),
    tx_order_addr: reserve_addr,
    reserve_addr,
    reserve_observer: reserve_observer_hash,
    fee_accounts: #"54545454545454545454545454545454545454545454545454545454",
    fee_accounts_addr: address.from_script(
      #"54545454545454545454545454545454545454545454545454545454",
    ),
  }
}

fn hub_ref_input() -> Input {
  Input {
    output_reference: OutputReference {
      transaction_id: #"0303030303030303030303030303030303030303030303030303030303030303",
      output_index: 0,
    },
    output: Output {
      address: address.from_script(hub_policy),
      value: assets.from_asset(hub_policy, hub.asset_name, 1),
      datum: InlineDatum(test_hub_datum()),
      reference_script: None,
    },
  }
}

fn mk_reserve_input(idx: Int, value: Value) -> Input {
  Input {
    output_reference: OutputReference {
      transaction_id: fake_tx_id,
      output_index: idx,
    },
    output: Output {
      address: address.from_script(reserve_spend_hash),
      value,
      datum: NoDatum,
      reference_script: None,
    },
  }
}

fn mk_reserve_output(value: Value) -> Output {
  Output {
    address: address.from_script(reserve_spend_hash),
    value,
    datum: NoDatum,
    reference_script: None,
  }
}

fn mk_user_output(value: Value) -> Output {
  Output {
    address: address.from_verification_key(user_vkh),
    value,
    datum: NoDatum,
    reference_script: None,
  }
}

fn mk_withdrawal_item(
  funds_output_index: Int,
  purpose: retirement.WithdrawalPurpose,
) -> retirement.WithdrawalRetirementItem {
  retirement.WithdrawalRetirementItem {
    funds_output_index,
    block_index: 0,
    external_reference_index: None,
    proof: [],
    purpose,
  }
}

fn direct_withdrawal_tx(
  inputs: List<Input>,
  outputs: List<Output>,
  items: List<retirement.WithdrawalRetirementItem>,
) -> Transaction {
  let retire_args: Data = retirement.Args {
    hub_reference_index: 0,
    action: retirement.SettleWithdrawals {
      confirmed_reference_index: 1,
      segments: [
        RemovalSegment {
          predecessor_input_index: 0,
          predecessor_output_index: 0,
          removed_input_indices: [1],
        },
      ],
      items,
      block_proofs: [],
    },
  }
  Transaction {
    ..tx.placeholder,
    inputs,
    outputs,
    reference_inputs: [hub_ref_input()],
    mint: assets.from_asset(withdrawal_policy, #"01", -1),
    withdrawals: [
      Pair(Script(reserve_observer_hash), 0),
      Pair(Script(withdrawal_retire_hash), 0),
    ],
    redeemers: [Pair(Withdraw(Script(withdrawal_retire_hash)), retire_args)],
  }
}

fn mk_n_reserve_inputs(n: Int, value: Value) -> List<Input> {
  if n <= 0 {
    []
  } else {
    [mk_reserve_input(n, value), ..mk_n_reserve_inputs(n - 1, value)]
  }
}

fn mk_packed_value(start: Int, end: Int, acc: Value) -> Value {
  if start > end {
    acc
  } else {
    let suffix = bytearray.from_int_big_endian(start, 4)
    let name = bytearray.concat(#"746f6b656e5f", suffix)
    mk_packed_value(start + 1, end, assets.add(acc, tok_policy, name, 10))
  }
}

test reserve_spend_delegates_to_observer_with_no_datum() {
  let out_ref = OutputReference { transaction_id: fake_tx_id, output_index: 0 }
  spend.spend(
    reserve_observer_hash,
    None,
    Void,
    out_ref,
    Transaction {
      ..tx.placeholder,
      withdrawals: [Pair(Script(reserve_observer_hash), 0)],
    },
  )
}

test reserve_spend_rejects_missing_observer_withdrawal() fail {
  let out_ref = OutputReference { transaction_id: fake_tx_id, output_index: 0 }
  spend.spend(reserve_observer_hash, None, Void, out_ref, tx.placeholder)
}

test reserve_spend_rejects_inline_datum() fail {
  let out_ref = OutputReference { transaction_id: fake_tx_id, output_index: 0 }
  let raw: Data = 1
  spend.spend(
    reserve_observer_hash,
    Some(raw),
    Void,
    out_ref,
    Transaction {
      ..tx.placeholder,
      withdrawals: [Pair(Script(reserve_observer_hash), 0)],
    },
  )
}

test direct_withdrawal_accepts_multi_input_exact_and_unsorted_change_outputs() {
  let inputs = [
    mk_reserve_input(0, assets.from_lovelace(20_000_000)),
    mk_reserve_input(
      1,
      assets.from_lovelace(15_000_000) |> assets.add(tok_policy, tok_name, 50),
    ),
    mk_reserve_input(
      2,
      assets.from_lovelace(15_000_000) |> assets.add(tok_policy, tok_name, 50),
    ),
  ]
  // Reserve change outputs at indices 2 and 0 (intentionally unsorted!),
  // payout at index 1. Total in = 50 ADA + 100 tok, deficit = 30 ADA + 40 tok,
  // change = 10 ADA + 30 tok + 10 ADA + 30 tok = 20 ADA + 60 tok.
  let outputs = [
    mk_reserve_output(
      assets.from_lovelace(10_000_000) |> assets.add(tok_policy, tok_name, 30),
    ),
    mk_user_output(
      assets.from_lovelace(30_000_000) |> assets.add(tok_policy, tok_name, 40),
    ),
    mk_reserve_output(
      assets.from_lovelace(10_000_000) |> assets.add(tok_policy, tok_name, 30),
    ),
  ]
  let tx = direct_withdrawal_tx(
    inputs,
    outputs,
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [
        Pair(#"", [Pair(#"", 30_000_000)]),
        Pair(tok_policy, [Pair(tok_name, 40)]),
      ],
      reserve_output_indices: [2, 0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_accepts_zero_change_and_dust_topup() {
  // Zero change (exact consumption)
  let tx_zero = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(10_000_000))],
    [mk_user_output(assets.from_lovelace(10_000_000))],
    [mk_withdrawal_item(0, retirement.DirectPayout)],
  )
  // Dust min-ADA top-up (reserve change has +1 ADA extra)
  let tx_topup = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(10_500_000))],
    [
      mk_reserve_output(assets.from_lovelace(1_500_000)),
      mk_user_output(assets.from_lovelace(10_000_000)),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  and {
    withdraw.withdraw(
      hub_policy,
      withdrawal_retire_hash,
      reserve.DirectWithdrawal {
        hub_ref_input_index: 0,
        authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
        reserve_output_indices: [],
      },
      Script(reserve_observer_hash),
      tx_zero,
    ),
    withdraw.withdraw(
      hub_policy,
      withdrawal_retire_hash,
      reserve.DirectWithdrawal {
        hub_ref_input_index: 0,
        authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
        reserve_output_indices: [0],
      },
      Script(reserve_observer_hash),
      tx_topup,
    ),
  }
}

test direct_withdrawal_accepts_token_only_zero_ada_deficit() {
  let tx = direct_withdrawal_tx(
    [
      mk_reserve_input(
        0,
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 100),
      ),
    ],
    [
      mk_reserve_output(
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 40),
      ),
      mk_user_output(
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 60),
      ),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(tok_policy, [Pair(tok_name, 60)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_one_lovelace_leak() fail {
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [
      mk_reserve_output(assets.from_lovelace(9_999_999)),
      mk_user_output(assets.from_lovelace(10_000_000)),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_duplicate_reserve_output_index() fail {
  let tx = direct_withdrawal_tx(
    [
      mk_reserve_input(0, assets.from_lovelace(15_000_000)),
      mk_reserve_input(1, assets.from_lovelace(15_000_000)),
    ],
    [
      mk_reserve_output(assets.from_lovelace(10_000_000)),
      mk_user_output(assets.from_lovelace(10_000_000)),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0, 0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_payout_reserve_output_collision() fail {
  // Double-satisfaction attack: withdrawal pays `l1_address == reserve_addr`
  // at output 0, and attacker also claims output 0 as reserve change.
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [mk_reserve_output(assets.from_lovelace(10_000_000))],
    [mk_withdrawal_item(0, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_refund_invalid_reserve_output_collision() fail {
  // Double-satisfaction attack: RefundInvalid in same batch sends to reserve_addr
  // at output 1, and attacker claims output 1 as reserve change.
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [
      mk_user_output(assets.from_lovelace(10_000_000)),
      mk_reserve_output(assets.from_lovelace(10_000_000)),
    ],
    [
      mk_withdrawal_item(0, retirement.DirectPayout),
      mk_withdrawal_item(
        1,
        retirement.RefundInvalid {
          validity: ledger_state.IncorrectWithdrawalSignature,
        },
      ),
    ],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_cooccurring_deposit_mint() fail {
  // Cross-validator double-satisfaction attack: AbsorbDeposits runs in same tx.
  let base = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [
      mk_reserve_output(assets.from_lovelace(10_000_000)),
      mk_user_output(assets.from_lovelace(10_000_000)),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    Transaction {
      ..base,
      mint: assets.add(base.mint, deposit_policy, #"02", -1),
    },
  )
}

test direct_withdrawal_counts_staked_reserve_input() fail {
  // An input with Script(reserve_spend_hash) + Inline stake credential must be
  // counted in `total_reserve_in`, preventing a staked-address bypass.
  let staked_reserve_input = Input {
    output_reference: OutputReference {
      transaction_id: fake_tx_id,
      output_index: 1,
    },
    output: Output {
      address: Address {
        payment_credential: Script(reserve_spend_hash),
        stake_credential: Some(Inline(VerificationKey(user_vkh))),
      },
      value: assets.from_lovelace(5_000_000),
      datum: NoDatum,
      reference_script: None,
    },
  }
  let tx = direct_withdrawal_tx(
    [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      staked_reserve_input,
    ],
    [mk_user_output(assets.from_lovelace(10_000_000))],
    [mk_withdrawal_item(0, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_native_token_leak() fail {
  let tx = direct_withdrawal_tx(
    [
      mk_reserve_input(
        0,
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 100),
      ),
    ],
    [
      mk_reserve_output(
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 39),
      ),
      mk_user_output(
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 60),
      ),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(tok_policy, [Pair(tok_name, 60)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_missing_native_token_policy() fail {
  let tx = direct_withdrawal_tx(
    [
      mk_reserve_input(
        0,
        assets.from_lovelace(5_000_000) |> assets.add(tok_policy, tok_name, 100),
      ),
    ],
    [
      mk_reserve_output(assets.from_lovelace(5_000_000)),
      mk_user_output(assets.from_lovelace(5_000_000)),
    ],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_extra_reserve_output_above_in_count() fail {
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [
      mk_reserve_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(assets.from_lovelace(5_000_000)),
      mk_user_output(assets.from_lovelace(10_000_000)),
    ],
    [mk_withdrawal_item(2, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_reserve_output_with_datum() fail {
  let bad_out = Output {
    ..mk_reserve_output(assets.from_lovelace(10_000_000)),
    datum: InlineDatum(1),
  }
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [bad_out, mk_user_output(assets.from_lovelace(10_000_000))],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test direct_withdrawal_rejects_reserve_output_with_ref_script() fail {
  let bad_out = Output {
    ..mk_reserve_output(assets.from_lovelace(10_000_000)),
    reference_script: Some(reserve_observer_hash),
  }
  let tx = direct_withdrawal_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000))],
    [bad_out, mk_user_output(assets.from_lovelace(10_000_000))],
    [mk_withdrawal_item(1, retirement.DirectPayout)],
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.DirectWithdrawal {
      hub_ref_input_index: 0,
      authorized_deficit: [Pair(#"", [Pair(#"", 10_000_000)])],
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_accepts_35_to_1_compaction() {
  let inputs = mk_n_reserve_inputs(35, assets.from_lovelace(2_000_000))
  let tx = Transaction {
    ..tx.placeholder,
    inputs,
    outputs: [mk_reserve_output(assets.from_lovelace(70_000_000))],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_accepts_overpacked_1_to_2_split() {
  let half_a = mk_packed_value(1, 100, assets.from_lovelace(10_000_000))
  let half_b = mk_packed_value(101, 200, assets.from_lovelace(10_000_000))
  let packed = assets.merge(half_a, half_b)
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [mk_reserve_input(0, packed)],
    outputs: [mk_reserve_output(half_a), mk_reserve_output(half_b)],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_small_utxo_split() fail {
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [mk_reserve_input(0, assets.from_lovelace(10_000_000))],
    outputs: [
      mk_reserve_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(assets.from_lovelace(5_000_000)),
    ],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_2_to_2_rebalance() fail {
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      mk_reserve_input(1, assets.from_lovelace(10_000_000)),
    ],
    outputs: [
      mk_reserve_output(assets.from_lovelace(12_000_000)),
      mk_reserve_output(assets.from_lovelace(8_000_000)),
    ],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_mint_or_leak() fail {
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      mk_reserve_input(1, assets.from_lovelace(10_000_000)),
    ],
    outputs: [mk_reserve_output(assets.from_lovelace(20_000_000))],
    reference_inputs: [hub_ref_input()],
    mint: assets.from_asset(tok_policy, tok_name, 1),
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_value_leak() fail {
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      mk_reserve_input(1, assets.from_lovelace(10_000_000)),
    ],
    outputs: [mk_reserve_output(assets.from_lovelace(19_999_999))],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_native_token_leak() fail {
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [
      mk_reserve_input(
        0,
        assets.from_lovelace(10_000_000) |> assets.add(tok_policy, tok_name, 50),
      ),
      mk_reserve_input(
        1,
        assets.from_lovelace(10_000_000) |> assets.add(tok_policy, tok_name, 50),
      ),
    ],
    outputs: [
      mk_reserve_output(
        assets.from_lovelace(20_000_000) |> assets.add(tok_policy, tok_name, 99),
      ),
    ],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_non_shrinking_overpacked_split() fail {
  // All tokens kept in out0 while out1 only gets ADA -> out0_bytes >= in_bytes.
  let half_a = mk_packed_value(1, 100, assets.from_lovelace(10_000_000))
  let half_b = mk_packed_value(101, 200, assets.from_lovelace(10_000_000))
  let packed = assets.merge(half_a, half_b)
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [mk_reserve_input(0, packed)],
    outputs: [
      mk_reserve_output(packed),
      mk_reserve_output(assets.from_lovelace(5_000_000)),
    ],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test consolidate_reserve_rejects_reserve_output_with_ref_script() fail {
  let bad_out = Output {
    ..mk_reserve_output(assets.from_lovelace(20_000_000)),
    reference_script: Some(reserve_observer_hash),
  }
  let tx = Transaction {
    ..tx.placeholder,
    inputs: [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      mk_reserve_input(1, assets.from_lovelace(10_000_000)),
    ],
    outputs: [bad_out],
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ConsolidateReserve {
      hub_ref_input_index: 0,
      reserve_output_indices: [0],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

const fee_accounts_policy =
  #"54545454545454545454545454545454545454545454545454545454"

const fee_operator_vkh =
  #"77777777777777777777777777777777777777777777777777777777"

fn mk_fee_account_input(idx: Int, operator: ByteArray) -> Input {
  Input {
    output_reference: OutputReference {
      transaction_id: fake_tx_id,
      output_index: idx,
    },
    output: Output {
      address: address.from_script(fee_accounts_policy),
      value: assets.from_lovelace(2_000_000)
        |> assets.add(
            fee_accounts_policy,
            bytearray.concat(fee_accounts.node_asset_name_prefix, operator),
            1,
          ),
      datum: NoDatum,
      reference_script: None,
    },
  }
}

fn claim_l2_fees_tx(
  inputs: List<Input>,
  outputs: List<Output>,
  fee_account_outref: OutputReference,
) -> Transaction {
  let spend_redeemer: Data = fee_accounts.ClaimFees {
    fee_account_output_index: 0,
  }
  Transaction {
    ..tx.placeholder,
    inputs,
    outputs,
    reference_inputs: [hub_ref_input()],
    withdrawals: [Pair(Script(reserve_observer_hash), 0)],
    redeemers: [Pair(tx.Spend(fee_account_outref), spend_redeemer)],
  }
}

test claim_l2_fees_accepts_partial_reserve_drain_preserving_tokens() {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [
      mk_reserve_input(
        0,
        assets.from_lovelace(20_000_000) |> assets.add(tok_policy, tok_name, 50),
      ),
      fee_in,
    ],
    [
      mk_user_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(
        assets.from_lovelace(15_000_000) |> assets.add(tok_policy, tok_name, 50),
      ),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_accepts_full_reserve_drain_with_zero_reserve_outputs() {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [mk_reserve_input(0, assets.from_lovelace(5_000_000)), fee_in],
    [mk_user_output(assets.from_lovelace(5_000_000))],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_one_lovelace_leak() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000)), fee_in],
    [
      mk_user_output(assets.from_lovelace(5_000_001)),
      mk_reserve_output(assets.from_lovelace(14_999_999)),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_native_token_outflow() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [
      mk_reserve_input(
        0,
        assets.from_lovelace(20_000_000) |> assets.add(tok_policy, tok_name, 50),
      ),
      fee_in,
    ],
    [
      mk_user_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(
        assets.from_lovelace(15_000_000) |> assets.add(tok_policy, tok_name, 49),
      ),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_cooccurring_mint() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let base = claim_l2_fees_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000)), fee_in],
    [
      mk_user_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(assets.from_lovelace(15_000_000)),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    Transaction { ..base, mint: assets.from_asset(tok_policy, tok_name, 1) },
  )
}

test claim_l2_fees_rejects_non_fee_accounts_policy_input() fail {
  let fake_in = Input {
    output_reference: OutputReference {
      transaction_id: fake_tx_id,
      output_index: 1,
    },
    output: Output {
      address: address.from_script(fee_accounts_policy),
      value: assets.from_lovelace(2_000_000)
        |> assets.add(tok_policy, tok_name, 1),
      datum: NoDatum,
      reference_script: None,
    },
  }
  let tx = claim_l2_fees_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000)), fake_in],
    [
      mk_user_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(assets.from_lovelace(15_000_000)),
    ],
    fake_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_wrong_fee_account_spend_redeemer() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let bad_redeemer: Data = fee_accounts.ListStateTransition
  let tx = Transaction {
    ..claim_l2_fees_tx(
      [mk_reserve_input(0, assets.from_lovelace(20_000_000)), fee_in],
      [
        mk_user_output(assets.from_lovelace(5_000_000)),
        mk_reserve_output(assets.from_lovelace(15_000_000)),
      ],
      fee_in.output_reference,
    ),
    redeemers: [Pair(tx.Spend(fee_in.output_reference), bad_redeemer)],
  }
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_duplicate_reserve_output_indices() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [
      mk_reserve_input(0, assets.from_lovelace(10_000_000)),
      mk_reserve_input(2, assets.from_lovelace(10_000_000)),
      fee_in,
    ],
    [
      mk_user_output(assets.from_lovelace(12_000_000)),
      mk_reserve_output(assets.from_lovelace(8_000_000)),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 2,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1, 1],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_reserve_output_count_exceeding_input_count() fail {
  let fee_in = mk_fee_account_input(1, fee_operator_vkh)
  let tx = claim_l2_fees_tx(
    [mk_reserve_input(0, assets.from_lovelace(20_000_000)), fee_in],
    [
      mk_user_output(assets.from_lovelace(5_000_000)),
      mk_reserve_output(assets.from_lovelace(7_500_000)),
      mk_reserve_output(assets.from_lovelace(7_500_000)),
    ],
    fee_in.output_reference,
  )
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 1,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [1, 2],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_rejects_zero_reserve_inputs() fail {
  let fee_in = mk_fee_account_input(0, fee_operator_vkh)
  let tx = claim_l2_fees_tx([fee_in], [], fee_in.output_reference)
  withdraw.withdraw(
    hub_policy,
    withdrawal_retire_hash,
    reserve.ClaimL2Fees {
      hub_ref_input_index: 0,
      fee_account_input_index: 0,
      fee_account_redeemer_index: 0,
      authorized_fee_lovelace: 5_000_000,
      reserve_output_indices: [],
    },
    Script(reserve_observer_hash),
    tx,
  )
}

test claim_l2_fees_tag_assumption_matches_fee_accounts_spend_redeemer() {
  let claim_data: Data = fee_accounts.ClaimFees { fee_account_output_index: 0 }
  builtin.fst_pair(builtin.un_constr_data(claim_data)) == 2
}

test reserve_observer_publish_allows_register() {
  let ok_reg = withdraw.publish(
    hub_policy,
    withdrawal_retire_hash,
    Void,
    RegisterCredential {
      credential: Script(reserve_observer_hash),
      deposit: Never,
    },
    tx.placeholder,
  )
  ok_reg
}

test reserve_observer_publish_rejects_unregister() fail {
  withdraw.publish(
    hub_policy,
    withdrawal_retire_hash,
    Void,
    UnregisterCredential {
      credential: Script(reserve_observer_hash),
      refund: Never,
    },
    tx.placeholder,
  )
}
