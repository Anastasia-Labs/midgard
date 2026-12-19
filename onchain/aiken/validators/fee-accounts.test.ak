//// Unit and adversarial tests for `validators/fee-accounts.ak`.

use aiken/primitive/bytearray
use aiken_design_patterns/linked_list.{Element, Node, Root}
use cardano/address.{Inline, Script, VerificationKey}
use cardano/assets.{PolicyId, add, from_asset, from_lovelace}
use cardano/transaction.{
  InlineDatum, Input, Mint, Output, OutputReference, Spend, Transaction,
  Withdraw, placeholder,
}
use env
use fee_accounts as fee_accounts_validator
use midgard/fee_accounts.{
  ClaimFees, CloseEmptyAccount, CreateAndCredit, CreditFees, Deinit, Init,
  ListStateTransition, NodeData, node_asset_name_prefix, root_asset_name,
}
use midgard/hub_oracle as hub
use midgard/reserve
use midgard/state_queue

const test_hub_policy: PolicyId =
  #"11111111111111111111111111111111111111111111111111111111"

const test_sq_policy: PolicyId =
  #"22222222222222222222222222222222222222222222222222222222"

const test_fee_policy: PolicyId =
  #"33333333333333333333333333333333333333333333333333333333"

const test_reserve_observer: PolicyId =
  #"44444444444444444444444444444444444444444444444444444444"

const op_a = #"aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"

const op_b = #"bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"

const fake_tx_id =
  #"0101010101010101010101010101010101010101010101010101010101010101"

fn out_ref(idx: Int) -> OutputReference {
  OutputReference { transaction_id: fake_tx_id, output_index: idx }
}

fn fee_addr() {
  address.from_script(test_fee_policy)
}

fn node_asset(op: ByteArray) -> ByteArray {
  bytearray.concat(node_asset_name_prefix, op)
}

fn root_output(link: Option<ByteArray>) -> Output {
  let datum: Data = Element { data: Root(env.empty_data), link }
  Output {
    address: fee_addr(),
    value: from_lovelace(2_000_000) |> add(test_fee_policy, root_asset_name, 1),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn node_output(op: ByteArray, link: Option<ByteArray>, accrued: Int) -> Output {
  let node_data: Data = NodeData { accrued_lovelace: accrued }
  let datum: Data = Element { data: Node(node_data), link }
  Output {
    address: fee_addr(),
    value: from_lovelace(2_000_000) |> add(test_fee_policy, node_asset(op), 1),
    datum: InlineDatum(datum),
    reference_script: None,
  }
}

fn merge_redeemer(fee_credit: Option<state_queue.FeeCreditApproach>) -> Data {
  merge_redeemer_with_credits(
    when fee_credit is {
      None -> []
      Some(credit) -> [credit]
    },
  )
}

fn merge_redeemer_with_credits(
  fee_credits: List<state_queue.FeeCreditApproach>,
) -> Data {
  let r: state_queue.MintRedeemer = state_queue.MergeToConfirmedStateV1 {
    yield_to_ref_input_index: 0,
    header_input_indices: #"0203",
    confirmed_state_input_index: 9,
    confirmed_state_output_index: 9,
    mmr_append_witness: None,
    fee_credits,
  }
  let r_data: Data = r
  r_data
}

test init_accepts_valid_root_with_hub_mint() {
  let tx = Transaction {
    ..placeholder,
    outputs: [root_output(None)],
    mint: from_asset(test_hub_policy, hub.asset_name, 1)
      |> add(test_fee_policy, root_asset_name, 1),
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    Init { output_index: 0 },
    test_fee_policy,
    tx,
  )
}

test init_rejects_root_with_reference_script() fail {
  let bad_root = Output {
    ..root_output(None),
    reference_script: Some(test_fee_policy),
  }
  let tx = Transaction {
    ..placeholder,
    outputs: [bad_root],
    mint: from_asset(test_hub_policy, hub.asset_name, 1)
      |> add(test_fee_policy, root_asset_name, 1),
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    Init { output_index: 0 },
    test_fee_policy,
    tx,
  )
}

test init_rejects_staked_root_address() fail {
  let staked_root = Output {
    ..root_output(None),
    address: address.Address {
      payment_credential: Script(test_fee_policy),
      stake_credential: Some(Inline(VerificationKey(op_a))),
    },
  }
  let tx = Transaction {
    ..placeholder,
    outputs: [staked_root],
    mint: from_asset(test_hub_policy, hub.asset_name, 1)
      |> add(test_fee_policy, root_asset_name, 1),
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    Init { output_index: 0 },
    test_fee_policy,
    tx,
  )
}

test deinit_accepts_empty_root_burn_with_hub_burn() {
  let tx = Transaction {
    ..placeholder,
    inputs: [Input { output_reference: out_ref(0), output: root_output(None) }],
    mint: from_asset(test_hub_policy, hub.asset_name, -1)
      |> add(test_fee_policy, root_asset_name, -1),
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    Deinit,
    test_fee_policy,
    tx,
  )
}

test deinit_rejects_non_empty_list() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input { output_reference: out_ref(0), output: root_output(Some(op_a)) },
    ],
    mint: from_asset(test_hub_policy, hub.asset_name, -1)
      |> add(test_fee_policy, root_asset_name, -1),
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    Deinit,
    test_fee_policy,
    tx,
  )
}

test create_and_credit_inserts_node_on_first_fee_merge() {
  let mint_redeemer = CreateAndCredit {
    operator: op_a,
    credited_amount: 5_000,
    anchor_element_output_index: 0,
    inserted_node_output_index: 1,
    state_queue_mint_redeemer_index: 0,
  }
  let mint_redeemer_data: Data = mint_redeemer
  let tx = Transaction {
    ..placeholder,
    inputs: [Input { output_reference: out_ref(0), output: root_output(None) }],
    outputs: [root_output(Some(op_a)), node_output(op_a, None, 5_000)],
    mint: from_asset(test_fee_policy, node_asset(op_a), 1),
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreateAndCreditFeeAccount {
              fee_accounts_mint_redeemer_index: 1,
            },
          ),
        ),
      ),
      Pair(Mint(test_fee_policy), mint_redeemer_data),
    ],
  }
  and {
    fee_accounts_validator.mint.mint(
      test_hub_policy,
      test_sq_policy,
      mint_redeemer,
      test_fee_policy,
      tx,
    ),
    fee_accounts_validator.spend.spend(
      test_fee_policy,
      test_sq_policy,
      test_reserve_observer,
      None,
      ListStateTransition,
      out_ref(0),
      tx,
    ),
  }
}

test create_and_credit_rejects_staked_inserted_node_address() fail {
  let staked_node = Output {
    ..node_output(op_a, None, 5_000),
    address: address.Address {
      payment_credential: Script(test_fee_policy),
      stake_credential: Some(Inline(VerificationKey(op_b))),
    },
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [Input { output_reference: out_ref(0), output: root_output(None) }],
    outputs: [root_output(Some(op_a)), staked_node],
    mint: from_asset(test_fee_policy, node_asset(op_a), 1),
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreateAndCreditFeeAccount {
              fee_accounts_mint_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    CreateAndCredit {
      operator: op_a,
      credited_amount: 5_000,
      anchor_element_output_index: 0,
      inserted_node_output_index: 1,
      state_queue_mint_redeemer_index: 0,
    },
    test_fee_policy,
    tx,
  )
}

test create_and_credit_rejects_wrong_initial_accrued_amount() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [Input { output_reference: out_ref(0), output: root_output(None) }],
    outputs: [root_output(Some(op_a)), node_output(op_a, None, 5_001)],
    mint: from_asset(test_fee_policy, node_asset(op_a), 1),
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreateAndCreditFeeAccount {
              fee_accounts_mint_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    CreateAndCredit {
      operator: op_a,
      credited_amount: 5_000,
      anchor_element_output_index: 0,
      inserted_node_output_index: 1,
      state_queue_mint_redeemer_index: 0,
    },
    test_fee_policy,
    tx,
  )
}

test credit_fees_increments_existing_node_bound_to_own_input_index() {
  let spend_redeemer = CreditFees {
    credited_amount: 7_500,
    fee_account_output_index: 0,
    state_queue_mint_redeemer_index: 0,
  }
  let spend_redeemer_data: Data = spend_redeemer
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 10_000),
      },
    ],
    outputs: [node_output(op_a, None, 17_500)],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 0,
              fee_account_redeemer_index: 1,
            },
          ),
        ),
      ),
      Pair(Spend(out_ref(0)), spend_redeemer_data),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    spend_redeemer,
    out_ref(0),
    tx,
  )
}

test credit_fees_finds_own_input_in_second_credit() {
  let spend_redeemer = CreditFees {
    credited_amount: 7_500,
    fee_account_output_index: 0,
    state_queue_mint_redeemer_index: 0,
  }
  let spend_redeemer_data: Data = spend_redeemer
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, Some(op_b), 0),
      },
      Input {
        output_reference: out_ref(1),
        output: node_output(op_b, None, 10_000),
      },
    ],
    outputs: [node_output(op_b, None, 17_500)],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer_with_credits(
          [
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 0,
              fee_account_redeemer_index: 2,
            },
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 1,
              fee_account_redeemer_index: 1,
            },
          ],
        ),
      ),
      Pair(Spend(out_ref(1)), spend_redeemer_data),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    spend_redeemer,
    out_ref(1),
    tx,
  )
}

test credit_fees_rejects_piggybacking_on_another_inputs_merge() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 10_000),
      },
      Input {
        output_reference: out_ref(1),
        output: node_output(op_b, None, 10_000),
      },
    ],
    outputs: [node_output(op_a, None, 17_500)],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 1,
              fee_account_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    CreditFees {
      credited_amount: 7_500,
      fee_account_output_index: 0,
      state_queue_mint_redeemer_index: 0,
    },
    out_ref(0),
    tx,
  )
}

test credit_fees_rejects_reference_script_on_continued_output() fail {
  let bad_out = Output {
    ..node_output(op_a, None, 17_500),
    reference_script: Some(test_fee_policy),
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 10_000),
      },
    ],
    outputs: [bad_out],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 0,
              fee_account_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    CreditFees {
      credited_amount: 7_500,
      fee_account_output_index: 0,
      state_queue_mint_redeemer_index: 0,
    },
    out_ref(0),
    tx,
  )
}

test credit_fees_rejects_wrong_output_accrued_amount() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 10_000),
      },
    ],
    outputs: [node_output(op_a, None, 17_501)],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 0,
              fee_account_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    CreditFees {
      credited_amount: 7_500,
      fee_account_output_index: 0,
      state_queue_mint_redeemer_index: 0,
    },
    out_ref(0),
    tx,
  )
}

test credit_fees_rejects_lovelace_drain() fail {
  let drained_out = Output {
    ..node_output(op_a, None, 17_500),
    value: from_lovelace(1_999_999)
      |> add(test_fee_policy, node_asset(op_a), 1),
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 10_000),
      },
    ],
    outputs: [drained_out],
    redeemers: [
      Pair(
        Mint(test_sq_policy),
        merge_redeemer(
          Some(
            state_queue.CreditExistingFeeAccount {
              fee_account_input_index: 0,
              fee_account_redeemer_index: 1,
            },
          ),
        ),
      ),
    ],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    CreditFees {
      credited_amount: 7_500,
      fee_account_output_index: 0,
      state_queue_mint_redeemer_index: 0,
    },
    out_ref(0),
    tx,
  )
}

test claim_fees_sweeps_accrued_to_zero_with_operator_sig_and_reserve_observer() {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_000,
    reserve_output_indices: [1],
  }
  let spend_redeemer = ClaimFees { fee_account_output_index: 0 }
  let spend_redeemer_data: Data = spend_redeemer
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 25_000_000),
      },
    ],
    outputs: [node_output(op_a, None, 0)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [
      Pair(Withdraw(Script(test_reserve_observer)), claim_obs),
      Pair(Spend(out_ref(0)), spend_redeemer_data),
    ],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    spend_redeemer,
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_authorized_amount_mismatch_on_zeroed_output() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_001,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 25_000_000),
      },
    ],
    outputs: [node_output(op_a, None, 0)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_nonzero_output_balance_even_with_exact_authorized_fee() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_000,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 25_000_000),
      },
    ],
    outputs: [node_output(op_a, None, 1)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_piggybacking_on_another_input_index() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 1,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_000,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 25_000_000),
      },
      Input {
        output_reference: out_ref(1),
        output: node_output(op_b, None, 25_000_000),
      },
    ],
    outputs: [node_output(op_a, None, 0)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_missing_operator_signature() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_000,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: out_ref(0),
        output: node_output(op_a, None, 25_000_000),
      },
    ],
    outputs: [node_output(op_a, None, 0)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_b],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_root_node() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 25_000_000,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [Input { output_reference: out_ref(0), output: root_output(None) }],
    outputs: [root_output(None)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test claim_fees_rejects_zero_accrued_balance() fail {
  let claim_obs: Data = reserve.ClaimL2Fees {
    hub_ref_input_index: 0,
    fee_account_input_index: 0,
    fee_account_redeemer_index: 1,
    authorized_fee_lovelace: 0,
    reserve_output_indices: [1],
  }
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input { output_reference: out_ref(0), output: node_output(op_a, None, 0) },
    ],
    outputs: [node_output(op_a, None, 0)],
    withdrawals: [Pair(Script(test_reserve_observer), 0)],
    redeemers: [Pair(Withdraw(Script(test_reserve_observer)), claim_obs)],
    extra_signatories: [op_a],
  }
  fee_accounts_validator.spend.spend(
    test_fee_policy,
    test_sq_policy,
    test_reserve_observer,
    None,
    ClaimFees { fee_account_output_index: 0 },
    out_ref(0),
    tx,
  )
}

test close_empty_account_accepts_zero_accrued_signed_by_operator() {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input { output_reference: out_ref(0), output: root_output(Some(op_a)) },
      Input { output_reference: out_ref(1), output: node_output(op_a, None, 0) },
    ],
    outputs: [root_output(None)],
    mint: from_asset(test_fee_policy, node_asset(op_a), -1),
    extra_signatories: [op_a],
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    CloseEmptyAccount {
      anchor_element_input_outref: out_ref(0),
      anchor_element_output_index: 0,
    },
    test_fee_policy,
    tx,
  )
}

test close_empty_account_rejects_missing_operator_signature() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input { output_reference: out_ref(0), output: root_output(Some(op_a)) },
      Input { output_reference: out_ref(1), output: node_output(op_a, None, 0) },
    ],
    outputs: [root_output(None)],
    mint: from_asset(test_fee_policy, node_asset(op_a), -1),
    extra_signatories: [op_b],
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    CloseEmptyAccount {
      anchor_element_input_outref: out_ref(0),
      anchor_element_output_index: 0,
    },
    test_fee_policy,
    tx,
  )
}

test close_empty_account_rejects_nonzero_accrued_balance() fail {
  let tx = Transaction {
    ..placeholder,
    inputs: [
      Input { output_reference: out_ref(0), output: root_output(Some(op_a)) },
      Input { output_reference: out_ref(1), output: node_output(op_a, None, 1) },
    ],
    outputs: [root_output(None)],
    mint: from_asset(test_fee_policy, node_asset(op_a), -1),
    extra_signatories: [op_a],
  }
  fee_accounts_validator.mint.mint(
    test_hub_policy,
    test_sq_policy,
    CloseEmptyAccount {
      anchor_element_input_outref: out_ref(0),
      anchor_element_output_index: 0,
    },
    test_fee_policy,
    tx,
  )
}
