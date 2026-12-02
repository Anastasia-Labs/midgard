use aiken/collection/dict
use aiken/collection/list
use aiken/crypto.{VerificationKeyHash, blake2b_256}
use aiken/primitive/bytearray
use cardano/address.{Address, Script}
use cardano/assets.{PolicyId, Value}
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, OutputReference, Transaction, find_input,
  placeholder,
}
use midgard/da_attestation_types.{
  DaParamsDatum, da_params_asset_name, max_indexed_signer_count,
  verification_key_byte_count,
}
use midgard/da_params.{owner_quorum_met}

const verification_key_hash_byte_count: Int = 28

fn bytearray_slice(bytes: ByteArray, offset: Int, byte_count: Int) -> ByteArray {
  bytearray.slice(bytes, offset, offset + byte_count - 1)
}

fn sorted_unique_packed_len_at_most(
  keys: ByteArray,
  max: Int,
  byte_count: Int,
) -> Int {
  let keys_len = bytearray.length(keys)
  expect keys_len >= byte_count
  let first = bytearray_slice(keys, 0, byte_count)
  sorted_unique_packed_len_from(
    keys,
    byte_count,
    first,
    1,
    max,
    byte_count,
    keys_len,
  )
}

fn sorted_unique_packed_len_from(
  keys: ByteArray,
  offset: Int,
  prev: ByteArray,
  len: Int,
  max: Int,
  byte_count: Int,
  keys_len: Int,
) -> Int {
  if offset == keys_len {
    len
  } else {
    expect offset + byte_count <= keys_len
    let key = bytearray_slice(keys, offset, byte_count)
    expect bytearray.compare(prev, key) == Less
    let next_len = len + 1
    expect next_len <= max
    sorted_unique_packed_len_from(
      keys,
      offset + byte_count,
      key,
      next_len,
      max,
      byte_count,
      keys_len,
    )
  }
}

fn sorted_unique_len_at_most(
  keys: List<ByteArray>,
  max: Int,
  byte_count: Int,
) -> Int {
  expect [first, ..rest] = keys
  expect bytearray.length(first) == byte_count
  sorted_unique_len_from(first, rest, 1, max, byte_count)
}

fn sorted_unique_len_from(
  prev: ByteArray,
  keys: List<ByteArray>,
  len: Int,
  max: Int,
  byte_count: Int,
) -> Int {
  when keys is {
    [] -> len
    [key, ..rest] -> {
      expect bytearray.length(key) == byte_count
      expect bytearray.compare(prev, key) == Less
      let next_len = len + 1
      expect next_len <= max
      sorted_unique_len_from(key, rest, next_len, max, byte_count)
    }
  }
}

/// The governed threshold floor `ceil(2*set_len/3)` for `set_len >= 1`. It is
/// never below one, so no set can name a threshold of zero.
///
/// Source: `docs/midgard/decisions/0002-canonical-v1-goal-economics-and-margins.md`
/// §4.
fn governed_threshold_floor(set_len: Int) -> Int {
  ( 2 * set_len + 2 ) / 3
}

fn valid_datum(
  datum: DaParamsDatum,
  max_committee_size: Int,
  max_owner_count: Int,
) -> Bool {
  expect max_committee_size > 0
  expect max_committee_size <= max_indexed_signer_count
  expect max_owner_count > 0

  let committee_len = sorted_unique_packed_len_at_most(
    datum.committee,
    max_committee_size,
    verification_key_byte_count,
  )
  expect datum.committee_signers_hash == blake2b_256(datum.committee)
  expect datum.da_threshold >= governed_threshold_floor(committee_len)
  expect datum.da_threshold <= committee_len

  // An empty owner set is refused by sorted_unique_len_at_most's opening expect; see da_params_governor_rejects_empty_owner_set.
  let owner_len = sorted_unique_len_at_most(
    datum.owners,
    max_owner_count,
    verification_key_hash_byte_count,
  )
  expect datum.update_threshold >= governed_threshold_floor(owner_len)
  expect datum.update_threshold <= owner_len

  True
}

fn only_output_with_nft(
  outputs: List<Output>,
  policy_id: PolicyId,
  found: Option<Output>,
) -> Output {
  when outputs is {
    [] -> {
      expect Some(output) = found
      output
    }
    [output, ..rest] -> {
      let quantity = assets.quantity_of(
        output.value,
        policy_id,
        da_params_asset_name,
      )

      if quantity == 0 {
        only_output_with_nft(rest, policy_id, found)
      } else {
        expect quantity == 1
        expect found == None
        only_output_with_nft(rest, policy_id, Some(output))
      }
    }
  }
}

fn valid_params_output(
  output: Output,
  max_committee_size: Int,
  max_owner_count: Int,
) -> (Address, DaParamsDatum) {
  expect
      Output {
        address,
        datum: InlineDatum(datum_data),
        reference_script: None,
        ..
      }
    = output
  expect datum: DaParamsDatum = datum_data
  expect valid_datum(datum, max_committee_size, max_owner_count)
  (address, datum)
}

fn value_not_drained(input_value: Value, output_value: Value) -> Bool {
  let output_value_data: Data = output_value
  assets.expect_match(
    input_value,
    output_value_data,
    fn(input_lovelace, output_lovelace) { output_lovelace >= input_lovelace },
  )
}

// ## Governed-floor fixtures
//
// Committee keys and owner key hashes are generated with a strictly ascending
// leading byte so that every generated set satisfies the sorted-unique
// requirements of `valid_datum` and only the governed thresholds are ever the
// subject under test.

const test_max_committee_size: Int = 16

const test_max_owner_count: Int = 16

const test_committee_key_suffix: ByteArray =
  #"00000000000000000000000000000000000000000000000000000000000000"

const test_owner_hash_suffix: ByteArray =
  #"000000000000000000000000000000000000000000000000000000"

fn test_committee_key(index: Int) -> ByteArray {
  bytearray.push(test_committee_key_suffix, index)
}

fn test_owner_hash(index: Int) -> VerificationKeyHash {
  bytearray.push(test_owner_hash_suffix, index)
}

fn test_committee_from(size: Int, index: Int, packed: ByteArray) -> ByteArray {
  if index > size {
    packed
  } else {
    test_committee_from(
      size,
      index + 1,
      bytearray.concat(packed, test_committee_key(index)),
    )
  }
}

fn test_owners_from(
  index: Int,
  owners: List<VerificationKeyHash>,
) -> List<VerificationKeyHash> {
  if index == 0 {
    owners
  } else {
    test_owners_from(index - 1, [test_owner_hash(index), ..owners])
  }
}

fn test_params(
  committee_size: Int,
  da_threshold: Int,
  owner_count: Int,
  update_threshold: Int,
) -> DaParamsDatum {
  let committee = test_committee_from(committee_size, 1, #"")
  DaParamsDatum {
    committee,
    committee_signers_hash: blake2b_256(committee),
    da_threshold,
    owners: test_owners_from(owner_count, []),
    update_threshold,
  }
}

fn test_valid_datum(datum: DaParamsDatum) -> Bool {
  valid_datum(datum, test_max_committee_size, test_max_owner_count)
}

// ## Spend-seam fixtures
//
// The smallest transactions that reach the mint and spend handlers.

const test_governor_script_hash: ByteArray =
  #"7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a7a"

const test_governor_own_ref: OutputReference =
  OutputReference {
    transaction_id: #"0101010101010101010101010101010101010101010101010101010101010101",
    output_index: 0,
  }

const test_governor_init_ref: OutputReference =
  OutputReference {
    transaction_id: #"0202020202020202020202020202020202020202020202020202020202020202",
    output_index: 1,
  }

const test_governor_lovelace: Int = 2_000_000

fn test_governor_params_value() -> Value {
  assets.from_lovelace(test_governor_lovelace)
    |> assets.add(test_governor_script_hash, da_params_asset_name, 1)
}

/// A DA-params update transaction: the params UTxO is spent from the governor
/// script, `signatories` witness it, and the NFT continues to the same address
/// carrying `continued_datum` and the same value.
fn test_governor_tx(
  input_datum: DaParamsDatum,
  continued_datum: DaParamsDatum,
  signatories: List<VerificationKeyHash>,
) -> Transaction {
  let script_address = address.from_script(test_governor_script_hash)
  let params_value = test_governor_params_value()
  let input_datum_data: Data = input_datum
  let continued_datum_data: Data = continued_datum
  Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: test_governor_own_ref,
        output: Output {
          address: script_address,
          value: params_value,
          datum: InlineDatum(input_datum_data),
          reference_script: None,
        },
      },
    ],
    outputs: [
      Output {
        address: script_address,
        value: params_value,
        datum: InlineDatum(continued_datum_data),
        reference_script: None,
      },
    ],
    extra_signatories: signatories,
  }
}

fn test_governor_spend(
  input_datum: DaParamsDatum,
  continued_datum: DaParamsDatum,
  signatories: List<VerificationKeyHash>,
) -> Bool {
  let redeemer: Data = 0
  da_params_governor.spend(
    test_governor_init_ref,
    test_max_committee_size,
    test_max_owner_count,
    Some(input_datum),
    redeemer,
    test_governor_own_ref,
    test_governor_tx(input_datum, continued_datum, signatories),
  )
}

/// The params the spend-seam tests start from: a 6-member committee at the
/// governed floor, and a 3-owner set whose `update_threshold` of two is also at
/// its floor.
fn test_governor_input_params() -> DaParamsDatum {
  test_params(6, 4, 3, 2)
}

/// Exactly `update_threshold` owners of `test_governor_input_params`, so the
/// owner quorum is met and the spend reaches the continuing-output checks.
fn test_governor_quorum() -> List<VerificationKeyHash> {
  [test_owner_hash(1), test_owner_hash(2)]
}

/// A DA-params initialisation transaction: the `init_ref` UTxO is consumed, one
/// params NFT is minted, and it lands at the governor script carrying
/// `minted_datum`.
fn test_governor_mint_tx(minted_datum: DaParamsDatum) -> Transaction {
  let script_address = address.from_script(test_governor_script_hash)
  let minted_datum_data: Data = minted_datum
  Transaction {
    ..placeholder,
    inputs: [
      Input {
        output_reference: test_governor_init_ref,
        output: Output {
          address: script_address,
          value: assets.from_lovelace(test_governor_lovelace),
          datum: NoDatum,
          reference_script: None,
        },
      },
    ],
    outputs: [
      Output {
        address: script_address,
        value: test_governor_params_value(),
        datum: InlineDatum(minted_datum_data),
        reference_script: None,
      },
    ],
    mint: assets.from_asset(test_governor_script_hash, da_params_asset_name, 1),
  }
}

fn test_governor_mint(minted_datum: DaParamsDatum) -> Bool {
  let redeemer: Data = 0
  da_params_governor.mint(
    test_governor_init_ref,
    test_max_committee_size,
    test_max_owner_count,
    redeemer,
    test_governor_script_hash,
    test_governor_mint_tx(minted_datum),
  )
}

// ## Governed floor

/// `governed_threshold_floor` matches `ceil(2*set_len/3)` at the sizes the
/// off-chain floor tests sample.
test da_params_governor_invariant_da_threshold_majority_floor() {
  and {
    governed_threshold_floor(1) == 1,
    governed_threshold_floor(2) == 2,
    governed_threshold_floor(3) == 2,
    governed_threshold_floor(4) == 3,
    governed_threshold_floor(5) == 4,
    governed_threshold_floor(6) == 4,
    governed_threshold_floor(7) == 5,
    governed_threshold_floor(9) == 6,
    governed_threshold_floor(16) == 11,
    governed_threshold_floor(100) == 67,
    governed_threshold_floor(255) == 170,
    governed_threshold_floor(max_indexed_signer_count) == 171,
  }
}

// ## Valid-boundary controls

/// Accepted: `da_threshold` at the floor of a 6-member committee.
test da_params_governor_control_da_threshold_at_floor_accepted() {
  test_valid_datum(test_params(6, 4, 3, 2))
}

/// Accepted: `update_threshold` at the floor of a 4-owner set.
test da_params_governor_control_update_threshold_at_floor_accepted() {
  test_valid_datum(test_params(3, 2, 4, 3))
}

// ## Below-floor rejections

/// Refused by `da_threshold >= governed_threshold_floor(committee_len)`.
test da_params_governor_rejects_da_threshold_below_floor() fail {
  test_valid_datum(test_params(6, 3, 3, 2))
}

/// Refused by `update_threshold >= governed_threshold_floor(owner_len)`.
test da_params_governor_rejects_update_threshold_below_floor() fail {
  test_valid_datum(test_params(6, 4, 3, 1))
}

/// Refused by `sorted_unique_len_at_most`'s opening `expect [first, ..rest]`.
test da_params_governor_rejects_empty_owner_set() fail {
  test_valid_datum(test_params(6, 4, 0, 1))
}

// ## Single-member committee and single owner

/// Accepted: a one-member committee attesting 1-of-1.
test da_params_governor_accepts_single_member_committee_datum() {
  test_valid_datum(test_params(1, 1, 4, 3))
}

/// Refused by `da_threshold <= committee_len`.
test da_params_governor_rejects_single_member_committee_threshold_above_size() fail {
  test_valid_datum(test_params(1, 2, 4, 3))
}

/// Accepted: a one-owner set at `update_threshold` one.
test da_params_governor_accepts_single_owner_datum() {
  test_valid_datum(test_params(6, 4, 1, 1))
}

/// Accepted: a single owner signing alone rotates the committee through the
/// real spend handler.
test da_params_governor_accepts_single_owner_governance_rotation() {
  test_governor_spend(
    test_params(6, 4, 1, 1),
    test_params(3, 2, 1, 1),
    [test_owner_hash(1)],
  )
}

/// Refused by `update_threshold <= owner_len`.
test da_params_governor_rejects_single_owner_threshold_above_size() fail {
  test_valid_datum(test_params(6, 4, 1, 2))
}

// ## Mint and spend seams
//
// The handlers run `valid_datum` on the minted and continuing outputs through
// `valid_params_output`.

/// Accepted: initialising params at the floor.
test da_params_governor_mint_control_initial_params_at_floor_accepted() {
  test_governor_mint(test_params(6, 4, 3, 2))
}

/// Refused by `valid_datum` on the minted output.
test da_params_governor_mint_rejects_initial_datum_below_floor() fail {
  test_governor_mint(test_params(6, 3, 3, 2))
}

/// Accepted: a quorum-signed update raising `da_threshold`.
test da_params_governor_spend_control_quorum_signed_update_accepted() {
  test_governor_spend(
    test_governor_input_params(),
    test_params(6, 5, 3, 2),
    test_governor_quorum(),
  )
}

/// Refused by `valid_datum` on the continuing output.
test da_params_governor_spend_rejects_continued_datum_below_floor() fail {
  test_governor_spend(
    test_governor_input_params(),
    test_params(6, 3, 3, 2),
    test_governor_quorum(),
  )
}

validator da_params_governor(
  init_ref: OutputReference,
  max_committee_size: Int,
  max_owner_count: Int,
) {
  mint(_redeemer: Data, policy_id: PolicyId, tx: Transaction) {
    expect [Pair(asset_name, minted_quantity)] = tx.mint
      |> assets.tokens(policy_id)
      |> dict.to_pairs
    expect asset_name == da_params_asset_name
    expect minted_quantity == 1

    expect list.any(tx.inputs, fn(input) { input.output_reference == init_ref })

    let (address, _) = tx.outputs
      |> only_output_with_nft(policy_id, None)
      |> valid_params_output(max_committee_size, max_owner_count)
    expect Script(output_script_hash) = address.payment_credential
    expect output_script_hash == policy_id

    True
  }

  spend(
    datum: Option<DaParamsDatum>,
    _redeemer: Data,
    own_ref: OutputReference,
    tx: Transaction,
  ) {
    expect Some(input_datum) = datum
    expect valid_datum(input_datum, max_committee_size, max_owner_count)

    expect Some(own_input) = find_input(tx.inputs, own_ref)
    expect
        Output {
          address: input_address,
          value: input_value,
          datum: InlineDatum(_),
          reference_script: None,
        }
      = own_input.output
    expect Script(policy_id) = input_address.payment_credential
    expect assets.quantity_of(input_value, policy_id, da_params_asset_name) == 1

    expect
      owner_quorum_met(
        input_datum.owners,
        tx.extra_signatories,
        input_datum.update_threshold,
        0,
      )

    let continued_output = tx.outputs |> only_output_with_nft(policy_id, None)

    let (continued_address, _) = continued_output
      |> valid_params_output(max_committee_size, max_owner_count)
    expect continued_address == input_address
    expect value_not_drained(input_value, continued_output.value)

    True
  }

  else(_) {
    fail
  }
}
