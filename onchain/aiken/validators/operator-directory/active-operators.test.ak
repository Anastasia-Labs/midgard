//// Active and retired operator retirement tests: bounded short validity
//// ranges, retirement-time bond hold computation, voluntary vs permissionless
//// inactivity retirement, and bond recovery after unlock.

use aiken/interval
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/address
use cardano/assets
use cardano/transaction.{
  InlineDatum, Input, Mint, Output, OutputReference, Transaction, ValidityRange,
}
use env
use midgard/hub_oracle as hub
use midgard/ledger_state
use midgard/operator_directory/active_operators.{
  NodeData, RetireOperator, ShowOperatorIsInactive,
}
use midgard/operator_directory/retired_operators
use midgard/scheduler
use operator_directory/active_operators as active_operators_validator
use operator_directory/retired_operators as retired_operators_validator

const active_policy =
  #"a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1a1"

const registered_policy =
  #"a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2a2"

const retired_policy =
  #"a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3a3"

const hub_policy = #"c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0c0"

const scheduler_policy =
  #"c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1c1"

const receipt_policy =
  #"c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2c2"

const misc_policy = #"c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3c3"

const operator = #"e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3e3"

const other_operator =
  #"e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2e2"

const anchor_lovelace = 2_000_000

const retire_valid_from = 10_000

const retire_valid_to = 10_000 + env.max_validity_range_length

const expected_bond_unlock =
  retire_valid_to + ledger_state.block_maturity_duration_v1 + env.max_validity_range_length

fn out_ref(tx_id: ByteArray, index: Int) -> OutputReference {
  OutputReference { transaction_id: tx_id, output_index: index }
}

const active_root_out_ref =
  OutputReference {
    transaction_id: #"1111111111111111111111111111111111111111111111111111111111111111",
    output_index: 0,
  }

const active_node_out_ref =
  OutputReference {
    transaction_id: #"1111111111111111111111111111111111111111111111111111111111111111",
    output_index: 1,
  }

const retired_root_out_ref =
  OutputReference {
    transaction_id: #"2222222222222222222222222222222222222222222222222222222222222222",
    output_index: 0,
  }

const retired_node_out_ref =
  OutputReference {
    transaction_id: #"2222222222222222222222222222222222222222222222222222222222222222",
    output_index: 1,
  }

fn hub_ref() -> Input {
  let datum: hub.Datum = hub.Datum {
    registered_operators: registered_policy,
    active_operators: active_policy,
    retired_operators: retired_policy,
    scheduler: scheduler_policy,
    state_queue: misc_policy,
    fraud_proof_catalogue: misc_policy,
    fraud_proof: misc_policy,
    deposit: misc_policy,
    withdrawal: misc_policy,
    tx_order: misc_policy,
    registered_operators_addr: address.from_script(registered_policy),
    active_operators_addr: address.from_script(active_policy),
    retired_operators_addr: address.from_script(retired_policy),
    scheduler_addr: address.from_script(scheduler_policy),
    state_queue_addr: address.from_script(misc_policy),
    fraud_proof_catalogue_addr: address.from_script(misc_policy),
    fraud_proof_addr: address.from_script(misc_policy),
    deposit_addr: address.from_script(misc_policy),
    withdrawal_addr: address.from_script(misc_policy),
    tx_order_addr: address.from_script(misc_policy),
    reserve_addr: address.from_script(misc_policy),
    reserve_observer: misc_policy,
    fee_accounts: #"54545454545454545454545454545454545454545454545454545454",
    fee_accounts_addr: address.from_script(misc_policy),
  }
  Input {
    output_reference: out_ref(
      #"3333333333333333333333333333333333333333333333333333333333333333",
      0,
    ),
    output: Output {
      address: address.from_script(hub_policy),
      value: assets.from_lovelace(anchor_lovelace)
        |> assets.add(hub_policy, hub.asset_name, 1),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn scheduler_ref() -> Input {
  let datum: scheduler.SchedDatum = scheduler.ActiveOperator {
    operator: other_operator,
    start_time: 0,
  }
  Input {
    output_reference: out_ref(
      #"3333333333333333333333333333333333333333333333333333333333333333",
      1,
    ),
    output: Output {
      address: address.from_script(scheduler_policy),
      value: assets.from_lovelace(anchor_lovelace)
        |> assets.add(scheduler_policy, scheduler.asset_name, 1),
      datum: InlineDatum(datum),
      reference_script: None,
    },
  }
}

fn active_root(link: Option<ByteArray>) -> Output {
  let datum: active_operators.Datum = linked_list.Element {
    data: linked_list.Root(#""),
    link,
  }
  Output {
    address: address.from_script(active_policy),
    value: assets.from_lovelace(anchor_lovelace)
      |> assets.add(active_policy, active_operators.root_asset_name, 1),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn active_node(strikes: Int) -> Output {
  let datum: active_operators.Datum = linked_list.Element {
    data: linked_list.Node(NodeData { inactivity_strikes: strikes }),
    link: None,
  }
  Output {
    address: address.from_script(active_policy),
    value: assets.from_lovelace(env.required_bond)
      |> assets.add(
          active_policy,
          bytearray.concat(active_operators.node_asset_name_prefix, operator),
          1,
        ),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn retired_root(link: Option<ByteArray>) -> Output {
  let datum: retired_operators.Datum = linked_list.Element {
    data: linked_list.Root(#""),
    link,
  }
  Output {
    address: address.from_script(retired_policy),
    value: assets.from_lovelace(anchor_lovelace)
      |> assets.add(retired_policy, retired_operators.root_asset_name, 1),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn retired_node(bond_unlock_time: Int, lovelace: Int) -> Output {
  let datum: retired_operators.Datum = linked_list.Element {
    data: linked_list.Node(retired_operators.NodeData { bond_unlock_time }),
    link: None,
  }
  Output {
    address: address.from_script(retired_policy),
    value: assets.from_lovelace(lovelace)
      |> assets.add(
          retired_policy,
          bytearray.concat(retired_operators.node_asset_name_prefix, operator),
          1,
        ),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn retire_redeemer(penalize: Bool) -> active_operators.MintRedeemer {
  RetireOperator {
    active_operator_key: operator,
    hub_oracle_ref_input_index: 0,
    active_operator_anchor_element_input_outref: active_root_out_ref,
    active_operator_anchor_element_output_index: 0,
    retired_operators_redeemer_index: 1,
    penalize_for_inactivity: penalize,
    operator_removal_scheduler_sync: ShowOperatorIsInactive {
      scheduler_ref_input_index: 1,
    },
  }
}

fn retired_retire_redeemer(
  bond_unlock_time: Int,
) -> retired_operators.MintRedeemer {
  retired_operators.RetireOperator {
    new_retired_operator_key: operator,
    bond_unlock_time,
    hub_oracle_ref_input_index: 0,
    retired_operator_anchor_element_output_index: 1,
    retired_operator_inserted_node_output_index: 2,
    active_operators_redeemer_index: 0,
  }
}

fn retire_tx(
  penalize: Bool,
  bond_unlock_time: Int,
  validity_range: ValidityRange,
) -> Transaction {
  let active_mint_redeemer: Data = retire_redeemer(penalize)
  let retired_mint_redeemer: Data = retired_retire_redeemer(bond_unlock_time)
  let strikes = if penalize {
    env.max_inactivity_strikes
  } else {
    0
  }
  let retired_lovelace = if penalize {
    env.required_bond - env.inactivity_slashing_penalty
  } else {
    env.required_bond
  }
  let fee = if penalize {
    env.inactivity_slashing_penalty
  } else {
    300_000
  }
  let signers = if penalize {
    []
  } else {
    [operator]
  }
  Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: active_root_out_ref,
        output: active_root(Some(operator)),
      },
      Input {
        output_reference: active_node_out_ref,
        output: active_node(strikes),
      },
      Input {
        output_reference: retired_root_out_ref,
        output: retired_root(None),
      },
    ],
    reference_inputs: [hub_ref(), scheduler_ref()],
    outputs: [
      active_root(None),
      retired_root(Some(operator)),
      retired_node(bond_unlock_time, retired_lovelace),
    ],
    fee,
    mint: assets.from_asset(
      active_policy,
      bytearray.concat(active_operators.node_asset_name_prefix, operator),
      -1,
    )
      |> assets.add(
          retired_policy,
          bytearray.concat(retired_operators.node_asset_name_prefix, operator),
          1,
        ),
    validity_range,
    extra_signatories: signers,
    redeemers: [
      Pair(Mint(active_policy), active_mint_redeemer),
      Pair(Mint(retired_policy), retired_mint_redeemer),
    ],
  }
}

fn active_retire_accepts(penalize: Bool, tx: Transaction) -> Bool {
  active_operators_validator.mint.mint(
    hub_policy,
    registered_policy,
    retired_policy,
    receipt_policy,
    retire_redeemer(penalize),
    active_policy,
    tx,
  )
}

fn retired_retire_accepts(bond_unlock_time: Int, tx: Transaction) -> Bool {
  retired_operators_validator.mint.mint(
    hub_policy,
    receipt_policy,
    retired_retire_redeemer(bond_unlock_time),
    retired_policy,
    tx,
  )
}

// ## Voluntary retirement

test voluntary_retire_accepts_short_validity_range_and_computed_bond_unlock() {
  let tx = retire_tx(
    False,
    expected_bond_unlock,
    interval.between(retire_valid_from, retire_valid_to),
  )
  and {
    active_retire_accepts(False, tx),
    retired_retire_accepts(expected_bond_unlock, tx),
  }
}

test voluntary_retire_rejects_unbounded_validity_range() fail {
  let tx = retire_tx(False, expected_bond_unlock, interval.everything)
  active_retire_accepts(False, tx)
}

test voluntary_retire_rejects_open_upper_validity_range() fail {
  let tx = retire_tx(
    False,
    expected_bond_unlock,
    interval.after(retire_valid_from),
  )
  active_retire_accepts(False, tx)
}

test voluntary_retire_rejects_overlong_validity_range() fail {
  let tx = retire_tx(
    False,
    expected_bond_unlock + 1,
    interval.between(retire_valid_from, retire_valid_to + 1),
  )
  active_retire_accepts(False, tx)
}

test voluntary_retire_rejects_shorter_bond_unlock_time() fail {
  let tx = retire_tx(
    False,
    expected_bond_unlock - 1,
    interval.between(retire_valid_from, retire_valid_to),
  )
  active_retire_accepts(False, tx)
}

test voluntary_retire_rejects_longer_bond_unlock_time() fail {
  let tx = retire_tx(
    False,
    expected_bond_unlock + 1,
    interval.between(retire_valid_from, retire_valid_to),
  )
  active_retire_accepts(False, tx)
}

// ## Permissionless forced retirement (`penalize_for_inactivity = True`)

test forced_retire_accepts_short_validity_range_and_computed_bond_unlock() {
  let tx = retire_tx(
    True,
    expected_bond_unlock,
    interval.between(retire_valid_from, retire_valid_to),
  )
  and {
    active_retire_accepts(True, tx),
    retired_retire_accepts(expected_bond_unlock, tx),
  }
}

test forced_retire_rejects_unbounded_validity_range() fail {
  let tx = retire_tx(True, expected_bond_unlock, interval.everything)
  active_retire_accepts(True, tx)
}

test forced_retire_rejects_open_lower_validity_range() fail {
  let tx = retire_tx(
    True,
    expected_bond_unlock,
    interval.before(retire_valid_to),
  )
  active_retire_accepts(True, tx)
}

test forced_retire_rejects_overlong_validity_range() fail {
  let tx = retire_tx(
    True,
    expected_bond_unlock + 1,
    interval.between(retire_valid_from, retire_valid_to + 1),
  )
  active_retire_accepts(True, tx)
}

test forced_retire_rejects_shorter_bond_unlock_time() fail {
  let tx = retire_tx(
    True,
    expected_bond_unlock - 1,
    interval.between(retire_valid_from, retire_valid_to),
  )
  active_retire_accepts(True, tx)
}

test forced_retire_rejects_longer_bond_unlock_time() fail {
  let tx = retire_tx(
    True,
    expected_bond_unlock + 1,
    interval.between(retire_valid_from, retire_valid_to),
  )
  active_retire_accepts(True, tx)
}

// ## Retired bond recovery

fn recover_bond_tx(validity_range: ValidityRange) -> Transaction {
  Transaction {
    ..transaction.placeholder,
    inputs: [
      Input {
        output_reference: retired_root_out_ref,
        output: retired_root(Some(operator)),
      },
      Input {
        output_reference: retired_node_out_ref,
        output: retired_node(expected_bond_unlock, env.required_bond),
      },
    ],
    outputs: [retired_root(None)],
    mint: assets.from_asset(
      retired_policy,
      bytearray.concat(retired_operators.node_asset_name_prefix, operator),
      -1,
    ),
    validity_range,
    extra_signatories: [operator],
  }
}

fn recover_bond_accepts(tx: Transaction) -> Bool {
  retired_operators_validator.mint.mint(
    hub_policy,
    receipt_policy,
    retired_operators.RecoverOperatorBond {
      retired_operator_key: operator,
      retired_operator_anchor_element_input_outref: retired_root_out_ref,
      retired_operator_anchor_element_output_index: 0,
    },
    retired_policy,
    tx,
  )
}

test recover_bond_accepts_validity_range_after_unlock() {
  recover_bond_accepts(
    recover_bond_tx(
      interval.between(expected_bond_unlock + 1, expected_bond_unlock + 1_000),
    ),
  )
}

test recover_bond_rejects_validity_range_at_unlock_boundary() fail {
  recover_bond_accepts(
    recover_bond_tx(
      interval.between(expected_bond_unlock, expected_bond_unlock + 1_000),
    ),
  )
}
