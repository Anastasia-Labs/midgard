//// Raw-`Data` primitives shared across settlement hot paths (`reserve.ak`,
//// `mutation.ak`, `retirement.ak`, `output-claims.ak`, `history.ak`) to avoid
//// redundant typed `Data` decoding, stdlib `list.at` O(N) hops, and generic
//// `assets.merge` allocations on ADA-only UTxOs.

use aiken/builtin
use cardano/address.{Credential, Script}
use cardano/assets.{PolicyId}
use cardano/transaction.{
  InlineDatum, Input, NoDatum, Output, Redeemer, ScriptPurpose, Withdraw,
}

pub const no_datum_data: Data = builtin.constr_data(0, [])

pub const none_ref_data: Data = builtin.constr_data(1, [])

pub const ada_policy_data: Data = builtin.b_data(#"")

pub const one_int_data: Data = builtin.i_data(1)

const hub_oracle_asset_data: Data = builtin.b_data("MIDGARD_HUB_ORACLE")

const confirmed_state_asset_data: Data =
  builtin.b_data("MIDGARD_CONFIRMED_STATE")

const zero_int_data: Data = builtin.i_data(0)

pub fn drop_4x(xs: List<a>, n: Int) -> List<a> {
  if n >= 4 {
    drop_4x(
      builtin.tail_list(
        builtin.tail_list(builtin.tail_list(builtin.tail_list(xs))),
      ),
      n - 4,
    )
  } else if n == 0 {
    xs
  } else if n == 1 {
    builtin.tail_list(xs)
  } else if n == 2 {
    builtin.tail_list(builtin.tail_list(xs))
  } else if n == 3 {
    builtin.tail_list(builtin.tail_list(builtin.tail_list(xs)))
  } else {
    fail
  }
}

pub fn drop_8x(xs: List<a>, n: Int) -> List<a> {
  if n >= 8 {
    drop_8x(
      builtin.tail_list(
        builtin.tail_list(
          builtin.tail_list(
            builtin.tail_list(
              builtin.tail_list(
                builtin.tail_list(builtin.tail_list(builtin.tail_list(xs))),
              ),
            ),
          ),
        ),
      ),
      n - 8,
    )
  } else {
    drop_4x(xs, n)
  }
}

pub fn at_8x(xs: List<a>, n: Int) -> a {
  builtin.head_list(drop_8x(xs, n))
}

/// Cursor-accelerated indexed access for non-`+1` jumps (callers inline the
/// consecutive `target == cur + 1` fast path directly before calling `seek_8x`):
/// `drop_8x(cur_tail, target - cur)` for forward jumps and `drop_8x(all, target)`
/// fallback for arbitrary unsorted index orders.
pub fn seek_8x(
  all: List<a>,
  cur_idx: Int,
  cur_tail: List<a>,
  target_idx: Int,
) -> List<a> {
  if target_idx >= cur_idx {
    drop_8x(cur_tail, target_idx - cur_idx)
  } else {
    drop_8x(all, target_idx)
  }
}

pub fn split_ada_and_tokens(val_data: Data) -> (Int, Pairs<Data, Data>) {
  let pairs = builtin.un_map_data(val_data)
  when pairs is {
    [] -> (0, [])
    [first, ..tail_toks] ->
      if builtin.equals_data(builtin.fst_pair(first), ada_policy_data) {
        let ada = builtin.un_i_data(
          builtin.snd_pair(
            builtin.head_list(builtin.un_map_data(builtin.snd_pair(first))),
          ),
        )
        (ada, tail_toks)
      } else {
        (0, pairs)
      }
  }
}

pub fn ada_only_value_data(ada: Int) -> Data {
  if ada == 0 {
    builtin.map_data([])
  } else {
    builtin.map_data(
      [
        Pair(
          ada_policy_data,
          builtin.map_data([Pair(ada_policy_data, builtin.i_data(ada))]),
        ),
      ],
    )
  }
}

pub fn build_value_data(ada: Int, tokens: Pairs<Data, Data>) -> Data {
  if ada == 0 {
    builtin.map_data(tokens)
  } else {
    builtin.map_data(
      [
        Pair(
          ada_policy_data,
          builtin.map_data([Pair(ada_policy_data, builtin.i_data(ada))]),
        ),
        ..tokens
      ],
    )
  }
}

fn merge_asset_pairs(
  a: Pairs<Data, Data>,
  b: Pairs<Data, Data>,
) -> Pairs<Data, Data> {
  when a is {
    [] -> b
    [p1, ..rest_a] ->
      when b is {
        [] -> a
        [p2, ..rest_b] -> {
          let k1 = builtin.un_b_data(builtin.fst_pair(p1))
          let k2 = builtin.un_b_data(builtin.fst_pair(p2))
          if builtin.less_than_bytearray(k1, k2) {
            [p1, ..merge_asset_pairs(rest_a, b)]
          } else if builtin.equals_bytearray(k1, k2) {
            [
              Pair(
                builtin.fst_pair(p1),
                builtin.i_data(
                  builtin.un_i_data(builtin.snd_pair(p1)) + builtin.un_i_data(
                    builtin.snd_pair(p2),
                  ),
                ),
              ),
              ..merge_asset_pairs(rest_a, rest_b)
            ]
          } else {
            [p2, ..merge_asset_pairs(a, rest_b)]
          }
        }
      }
  }
}

fn merge_token_maps(
  a: Pairs<Data, Data>,
  b: Pairs<Data, Data>,
) -> Pairs<Data, Data> {
  when a is {
    [] -> b
    [p1, ..rest_a] ->
      when b is {
        [] -> a
        [p2, ..rest_b] -> {
          let k1 = builtin.un_b_data(builtin.fst_pair(p1))
          let k2 = builtin.un_b_data(builtin.fst_pair(p2))
          if builtin.less_than_bytearray(k1, k2) {
            [p1, ..merge_token_maps(rest_a, b)]
          } else if builtin.equals_bytearray(k1, k2) {
            [
              Pair(
                builtin.fst_pair(p1),
                builtin.map_data(
                  merge_asset_pairs(
                    builtin.un_map_data(builtin.snd_pair(p1)),
                    builtin.un_map_data(builtin.snd_pair(p2)),
                  ),
                ),
              ),
              ..merge_token_maps(rest_a, rest_b)
            ]
          } else {
            [p2, ..merge_token_maps(a, rest_b)]
          }
        }
      }
  }
}

pub fn merge_token_maps_opt(
  acc: Pairs<Data, Data>,
  add: Pairs<Data, Data>,
) -> Pairs<Data, Data> {
  when add is {
    [] -> acc
    _ ->
      when acc is {
        [] -> add
        _ -> merge_token_maps(acc, add)
      }
  }
}

fn assets_gte(have: Pairs<Data, Data>, need: Pairs<Data, Data>) -> Bool {
  when need is {
    [] -> True
    [p_need, ..rest_need] ->
      when have is {
        [] -> False
        [p_have, ..rest_have] -> {
          let k_have = builtin.un_b_data(builtin.fst_pair(p_have))
          let k_need = builtin.un_b_data(builtin.fst_pair(p_need))
          if builtin.less_than_bytearray(k_have, k_need) {
            assets_gte(rest_have, need)
          } else if builtin.equals_bytearray(k_have, k_need) {
            builtin.un_i_data(builtin.snd_pair(p_have)) >= builtin.un_i_data(
              builtin.snd_pair(p_need),
            ) && assets_gte(rest_have, rest_need)
          } else {
            False
          }
        }
      }
  }
}

pub fn tokens_gte(have: Pairs<Data, Data>, need: Pairs<Data, Data>) -> Bool {
  when need is {
    [] -> True
    [p_need, ..rest_need] ->
      when have is {
        [] -> False
        [p_have, ..rest_have] -> {
          let k_have = builtin.un_b_data(builtin.fst_pair(p_have))
          let k_need = builtin.un_b_data(builtin.fst_pair(p_need))
          if builtin.less_than_bytearray(k_have, k_need) {
            tokens_gte(rest_have, need)
          } else if builtin.equals_bytearray(k_have, k_need) {
            assets_gte(
              builtin.un_map_data(builtin.snd_pair(p_have)),
              builtin.un_map_data(builtin.snd_pair(p_need)),
            ) && tokens_gte(rest_have, rest_need)
          } else {
            False
          }
        }
      }
  }
}

fn strip_policy_singleton_go(
  pairs: Pairs<Data, Data>,
  policy_b_data: Data,
  key_b_data: Data,
) -> Pairs<Data, Data> {
  when pairs is {
    [] -> fail
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), policy_b_data) {
        expect
          builtin.equals_data(
            builtin.snd_pair(p),
            builtin.map_data([Pair(key_b_data, one_int_data)]),
          )
        rest
      } else {
        [p, ..strip_policy_singleton_go(rest, policy_b_data, key_b_data)]
      }
  }
}

/// Single-pass equivalent of `funding.order_assets`: verifies exact `[Pair(key, 1)]`
/// under `policy`, strips that policy entry, checks `0 <= structural_lovelace <= ada`,
/// and returns `(net_ada, remaining_token_pairs)`.
pub fn strip_order_nft_and_ada(
  val_data: Data,
  policy_b_data: Data,
  key_b_data: Data,
  structural_lovelace: Int,
) -> (Int, Pairs<Data, Data>) {
  expect structural_lovelace >= 0
  let (ada, toks) = split_ada_and_tokens(val_data)
  expect structural_lovelace <= ada
  (
    ada - structural_lovelace,
    strip_policy_singleton_go(toks, policy_b_data, key_b_data),
  )
}

fn has_policy_singleton_go(
  pairs: Pairs<Data, Data>,
  policy_b_data: Data,
  key_b_data: Data,
) -> Bool {
  when pairs is {
    [] -> False
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), policy_b_data) {
        builtin.equals_data(
          builtin.snd_pair(p),
          builtin.map_data([Pair(key_b_data, one_int_data)]),
        )
      } else {
        has_policy_singleton_go(rest, policy_b_data, key_b_data)
      }
  }
}

pub fn ada_and_verify_policy_singleton(
  val_data: Data,
  policy_b_data: Data,
  key_b_data: Data,
) -> Int {
  let (ada, toks) = split_ada_and_tokens(val_data)
  expect has_policy_singleton_go(toks, policy_b_data, key_b_data)
  ada
}

pub fn has_policy_singleton(
  val_data: Data,
  policy_b_data: Data,
  key_b_data: Data,
) -> Bool {
  has_policy_singleton_go(
    builtin.un_map_data(val_data),
    policy_b_data,
    key_b_data,
  )
}

pub fn has_policy_in_pairs(
  pairs: Pairs<Data, Data>,
  policy_b_data: Data,
) -> Bool {
  when pairs is {
    [] -> False
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), policy_b_data) {
        True
      } else {
        has_policy_in_pairs(rest, policy_b_data)
      }
  }
}

pub fn has_any_policy_token(val_data: Data, policy_b_data: Data) -> Bool {
  has_policy_in_pairs(builtin.un_map_data(val_data), policy_b_data)
}

fn non_ada_pairs(val_data: Data) -> Pairs<Data, Data> {
  let pairs = builtin.un_map_data(val_data)
  when pairs is {
    [first, ..tail_toks] ->
      if builtin.equals_data(builtin.fst_pair(first), ada_policy_data) {
        tail_toks
      } else {
        pairs
      }
    [] -> []
  }
}

/// Checks that `val_data` holds exactly one non-ADA token `(policy, asset, 1)`.
fn has_sole_non_ada_singleton(
  val_data: Data,
  policy_b_data: Data,
  asset_b_data: Data,
) -> Bool {
  when non_ada_pairs(val_data) is {
    [only] ->
      builtin.equals_data(builtin.fst_pair(only), policy_b_data) && builtin.equals_data(
        builtin.snd_pair(only),
        builtin.map_data([Pair(asset_b_data, one_int_data)]),
      )
    _ -> False
  }
}

/// Checks that `val_data` holds exactly one non-ADA token `(policy, _, 1)`.
fn has_sole_non_ada_policy_singleton(
  val_data: Data,
  policy_b_data: Data,
) -> Bool {
  when non_ada_pairs(val_data) is {
    [only] ->
      if builtin.equals_data(builtin.fst_pair(only), policy_b_data) {
        when builtin.un_map_data(builtin.snd_pair(only)) is {
          [tok] -> builtin.equals_data(builtin.snd_pair(tok), one_int_data)
          _ -> False
        }
      } else {
        False
      }
    _ -> False
  }
}

/// Encodes `Script(hash)` credential as raw `Data` (`Constr(1, [BData(hash)])`).
pub fn script_credential_data(hash_b_data: Data) -> Data {
  builtin.constr_data(1, [hash_b_data])
}

/// Encodes enterprise `Address { Script(hash), None }` as raw `Data`.
pub fn enterprise_script_address_data(hash_b_data: Data) -> Data {
  builtin.constr_data(0, [script_credential_data(hash_b_data), none_ref_data])
}

fn has_zero_withdrawal_go(
  withdrawals: Pairs<Data, Data>,
  cred_data: Data,
) -> Bool {
  when withdrawals is {
    [] -> False
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), cred_data) {
        builtin.equals_data(builtin.snd_pair(p), zero_int_data)
      } else {
        has_zero_withdrawal_go(rest, cred_data)
      }
  }
}

/// Raw-`Data` check equivalent to `list.has(tx.withdrawals, Pair(cred, 0))`
/// (relies on Cardano's unique withdrawal-map keys).
pub fn has_zero_withdrawal(
  withdrawals: Pairs<Credential, Int>,
  cred_data: Data,
) -> Bool {
  let w_data: Data = withdrawals
  has_zero_withdrawal_go(builtin.un_map_data(w_data), cred_data)
}

fn lookup_withdraw_redeemer_go(
  redeemers: Pairs<Data, Data>,
  purpose_data: Data,
) -> Data {
  when redeemers is {
    [] -> fail
    [p, ..rest] ->
      if builtin.equals_data(builtin.fst_pair(p), purpose_data) {
        builtin.snd_pair(p)
      } else {
        lookup_withdraw_redeemer_go(rest, purpose_data)
      }
  }
}

/// Raw-`Data` lookup for `Withdraw(Script(script_hash))` in `tx.redeemers`.
pub fn lookup_withdraw_redeemer_data(
  redeemers: Pairs<ScriptPurpose, Redeemer>,
  script_cred_data: Data,
) -> Data {
  // `ScriptPurpose`: Mint=0, Spend=1, Withdraw=2, Publish=3, ...
  let purpose_data = builtin.constr_data(2, [script_cred_data])
  let r_data: Data = redeemers
  lookup_withdraw_redeemer_go(builtin.un_map_data(r_data), purpose_data)
}

/// Authenticates the `hub_oracle` reference input (matching `hub.get_datum`
/// checks: payment_credential == Script(hub_oracle), exact sole non-ADA NFT
/// `(hub_oracle, "MIDGARD_HUB_ORACLE", 1)`, `InlineDatum(Constr(0, fields))`)
/// and returns its raw 24-element field list without decoding all 12 `Address`
/// structs.
pub fn hub_oracle_fields(
  reference_inputs: List<Input>,
  hub_oracle: PolicyId,
  hub_ref_input_index: Int,
) -> List<Data> {
  let Output { address, value, datum, .. } = at_8x(
    reference_inputs,
    hub_ref_input_index,
  ).output
  let pay_cred_data: Data = address.payment_credential
  let hub_b_data = builtin.b_data(hub_oracle)
  expect builtin.equals_data(pay_cred_data, script_credential_data(hub_b_data))
  let val_data: Data = value
  expect has_sole_non_ada_singleton(val_data, hub_b_data, hub_oracle_asset_data)
  expect InlineDatum(datum_inner) = datum
  let inner_pair = builtin.un_constr_data(datum_inner)
  expect builtin.fst_pair(inner_pair) == 0
  builtin.snd_pair(inner_pair)
}

/// Authenticates the `state_queue` confirmed-state root reference input and
/// extracts only `ConfirmedState.end_time` (field 4) without decoding the full
/// `ConfirmedState` struct.
pub fn confirmed_state_end_time(
  reference_inputs: List<Input>,
  state_queue_policy_b_data: Data,
  confirmed_ref_input_index: Int,
) -> Int {
  let Output { value, datum, .. } = at_8x(
    reference_inputs,
    confirmed_ref_input_index,
  ).output
  let val_data: Data = value
  expect
    has_sole_non_ada_singleton(
      val_data,
      state_queue_policy_b_data,
      confirmed_state_asset_data,
    )
  // `linked_list.Element`: `Constr(0, [Constr(0, [ConfirmedState]), link])`
  expect InlineDatum(elem_data) = datum
  let elem_pair = builtin.un_constr_data(elem_data)
  expect builtin.fst_pair(elem_pair) == 0
  let root_wrapper = builtin.un_constr_data(
    builtin.head_list(builtin.snd_pair(elem_pair)),
  )
  expect builtin.fst_pair(root_wrapper) == 0
  let cs_pair = builtin.un_constr_data(
    builtin.head_list(builtin.snd_pair(root_wrapper)),
  )
  expect builtin.fst_pair(cs_pair) == 0
  // `ConfirmedState` field 4 is `end_time: PosixTime`.
  builtin.un_i_data(builtin.head_list(drop_4x(builtin.snd_pair(cs_pair), 4)))
}

/// Extracts `deposits_root` (field 0) or `withdrawals_root` (field 1) from an
/// authenticated `settlement` reference input without decoding all 5 fields.
pub fn settlement_root_at(
  reference_inputs: List<Input>,
  settlement_policy_b_data: Data,
  settlement_ref_input_index: Int,
  field_index: Int,
) -> ByteArray {
  let Output { value, datum, .. } = at_8x(
    reference_inputs,
    settlement_ref_input_index,
  ).output
  let val_data: Data = value
  expect has_sole_non_ada_policy_singleton(val_data, settlement_policy_b_data)
  expect InlineDatum(datum_inner) = datum
  let datum_pair = builtin.un_constr_data(datum_inner)
  expect builtin.fst_pair(datum_pair) == 0
  let fields = builtin.snd_pair(datum_pair)
  builtin.un_b_data(
    if field_index == 0 {
      builtin.head_list(fields)
    } else {
      builtin.head_list(builtin.tail_list(fields))
    },
  )
}

test data_tag_assumptions_match_aiken_types() {
  let d_none: Data = None
  let d_nodatum: Data = NoDatum
  let d_cred: Data = Script(#"aa")
  let d_addr: Data = address.from_script(#"aa")
  let d_withdraw: Data = Withdraw(Script(#"aa"))
  and {
    builtin.equals_data(none_ref_data, d_none),
    builtin.equals_data(no_datum_data, d_nodatum),
    builtin.equals_data(script_credential_data(builtin.b_data(#"aa")), d_cred),
    builtin.equals_data(
      enterprise_script_address_data(builtin.b_data(#"aa")),
      d_addr,
    ),
    builtin.equals_data(
      builtin.constr_data(2, [script_credential_data(builtin.b_data(#"aa"))]),
      d_withdraw,
    ),
  }
}
