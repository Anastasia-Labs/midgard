use aiken/builtin
use aiken/collection/list
use aiken/crypto.{ScriptHash}
use aiken/primitive/bytearray
use aiken/primitive/int
use cardano/address.{Credential}
use cardano/assets
use cardano/transaction.{Transaction}
use midgard/bridged_asset_v1
use midgard/fraud_proofs/transition_trace/deposit_source
use midgard/fraud_proofs/transition_trace/final_yield as delegation
use midgard/fraud_proofs/transition_trace/output_pipeline as pipeline
use midgard/ledger_output_scan_v1 as scan
use midgard/ledger_output_value_v1 as value
use midgard/user_events

fn policy_of(item: (value.LedgerOutputValueWitnessV1, Int)) -> ByteArray {
  expect value.LedgerOutputValueAsset { policy_id, .. } = item.1st
  policy_id
}

fn source_matches(
  requested: List<(value.LedgerOutputValueWitnessV1, Int)>,
  source: Data,
  current_policy: ByteArray,
  current_l1_policy: ByteArray,
  next_index: Int,
  remaining: List<Pair<Data, Data>>,
  event_policy: ByteArray,
  event_asset: ByteArray,
) -> Bool {
  when requested is {
    [] -> True
    [item, ..rest] -> {
      expect
          value.LedgerOutputValueAsset { policy_id, asset_name, quantity, .. }
        = item.1st
      let resolved = if policy_id == current_policy {
        Some((current_l1_policy, next_index, remaining))
      } else {
        when source_bridged_policy(source, policy_id) is {
          None -> None
          Some((l1_policy, tokens)) -> Some((l1_policy, 0, tokens))
        }
      }
      when resolved is {
        None -> False
        Some((l1_policy, start, tokens)) -> {
          expect item.2nd >= start
          expect [actual, ..tail] = list.drop(tokens, item.2nd - start)
          and {
            l1_policy != event_policy || asset_name != event_asset,
            actual == Pair(builtin.b_data(asset_name), builtin.i_data(quantity)),
            source_matches(
              rest,
              source,
              policy_id,
              l1_policy,
              item.2nd + 1,
              tail,
              event_policy,
              event_asset,
            ),
          }
        }
      }
    }
  }
}

// Source has passed the complete captured-Value hash check in deposit_source.open.
// Decode only the requested policy and entries; revalidating the full map on
// every bounded step needlessly scales each transaction with all source assets.
// Non-ADA L1 policies are matched against the witness's derived bridged L2
// policy ID, returning the matched L1 policy so event-NFT exclusion checks
// against the original L1 policy namespace.
fn find_bridged_policy(
  entries: List<Pair<Data, Data>>,
  bridged_policy: ByteArray,
) -> Option<(ByteArray, List<Pair<Data, Data>>)> {
  when entries is {
    [] -> None
    [Pair(raw_policy, tokens), ..rest] -> {
      let l1_policy = builtin.un_b_data(raw_policy)
      if l1_policy != assets.ada_policy_id && bridged_asset_v1.bridged_l2_policy_id(
        l1_policy,
      ) == bridged_policy {
        Some((l1_policy, builtin.un_map_data(tokens)))
      } else {
        find_bridged_policy(rest, bridged_policy)
      }
    }
  }
}

fn source_bridged_policy(
  source: Data,
  bridged_policy: ByteArray,
) -> Option<(ByteArray, List<Pair<Data, Data>>)> {
  find_bridged_policy(builtin.un_map_data(source), bridged_policy)
}

fn source_lovelace(source: Data) -> Int {
  when
    list.find(
      builtin.un_map_data(source),
      fn(pair) { pair.1st == builtin.b_data(assets.ada_policy_id) },
    )
  is {
    None -> 0
    Some(Pair(_, tokens)) ->
      when builtin.un_map_data(tokens) is {
        [] -> 0
        [Pair(name, quantity)] -> {
          expect name == builtin.b_data(assets.ada_asset_name)
          builtin.un_i_data(quantity)
        }
        _ -> fail
      }
  }
}

validator value_output(dispatcher: ScriptHash) {
  withdraw(
    indexed: List<(value.LedgerOutputValueWitnessV1, Int)>,
    _credential: Credential,
    tx: Transaction,
  ) {
    let (datum, args) = delegation.dispatch(dispatcher, tx.inputs, tx.redeemers)
    expect Some(state) = datum.data
    expect state.phase == 7 && state.kind == 1
    let witnesses = list.map(indexed, fn(pair) { pair.1st })
    expect !list.is_empty(witnesses) && list.length(witnesses) <= 4
    let facts = scan.decode_written_control_v1(state.scan_cbor)
    let reference = deposit_source.open(state, args)
    let policy = reference.commitment.policy
    let asset = user_events.out_ref_to_nonce(reference.commitment.event_id)
    expect facts.asset_count == state.deposit_asset_count
    expect facts.lovelace == source_lovelace(reference.value)
    expect
      list.all(
        indexed,
        fn(pair) {
          when pair.1st is {
            value.LedgerOutputValueNoWitness -> pair.2nd == -1
            _ -> pair.2nd >= 0
          }
        },
      )
    let requested = indexed
      |> list.filter(fn(pair) { pair.1st != value.LedgerOutputValueNoWitness })
      |> list.sort(
          fn(left, right) {
            if policy_of(left) == policy_of(right) {
              int.compare(left.2nd, right.2nd)
            } else {
              bytearray.compare(policy_of(left), policy_of(right))
            }
          },
        )
    expect
      source_matches(requested, reference.value, #"", #"", 0, [], policy, asset)
    let control = if state.value_cbor == #"" {
      value.initial_control_v1(facts.asset_count)
    } else {
      value.decode_written_control_v1(state.value_cbor)
    }
    let next = pipeline.value_batch(control, facts, witnesses)
    delegation.advance(
      datum,
      args,
      tx.outputs,
      delegation.State {
        ..state,
        phase: if next.stage == value.stage_terminal {
          10
        } else {
          7
        },
        value_cbor: value.encode_control_v1(next),
        value_summary: value.finalize_v1(next),
      },
    )
  }

  else(_) {
    fail
  }
}

fn requested_asset(
  l1_policy: ByteArray,
  name: ByteArray,
  quantity: Int,
  index: Int,
) -> (value.LedgerOutputValueWitnessV1, Int) {
  (
    value.LedgerOutputValueAsset {
      policy_id: bridged_asset_v1.bridged_l2_policy_id(l1_policy),
      asset_name: name,
      quantity,
      siblings: [],
    },
    index,
  )
}

test shared_source_walk_checks_exact_names_and_quantities() {
  let policy = #"11111111111111111111111111111111111111111111111111111111"
  let policy_0a = #"0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a"
  let policy_ab = #"abababababababababababababababababababababababababababab"
  let source = assets.from_lovelace(2_000_000)
    |> assets.add(policy, #"01", 7)
    |> assets.add(policy, #"02", 8)
    |> assets.add(policy, #"03", 9)
  let multi_policy_source = assets.from_lovelace(5_000_000)
    |> assets.add(policy_0a, #"aa", 1)
    |> assets.add(policy_ab, #"bb", 2)
  let raw_l1_witness = (
    value.LedgerOutputValueAsset {
      policy_id: policy,
      asset_name: #"01",
      quantity: 7,
      siblings: [],
    },
    0,
  )
  and {
    source_matches(
      [
        requested_asset(policy, #"01", 7, 0),
        requested_asset(policy, #"03", 9, 2),
      ],
      source,
      #"",
      #"",
      0,
      [],
      #"",
      #"",
    ),
    // L1 order: policy_0a < policy_ab; bridged L2 order reverses: bridged(policy_ab) < bridged(policy_0a)
    source_matches(
      [
        requested_asset(policy_ab, #"bb", 2, 0),
        requested_asset(policy_0a, #"aa", 1, 0),
      ],
      multi_policy_source,
      #"",
      #"",
      0,
      [],
      #"",
      #"",
    ),
    !source_matches([raw_l1_witness], source, #"", #"", 0, [], #"", #""),
    !source_matches(
      [requested_asset(policy, #"01", 8, 0)],
      source,
      #"",
      #"",
      0,
      [],
      #"",
      #"",
    ),
    !source_matches(
      [requested_asset(policy, #"02", 7, 0)],
      source,
      #"",
      #"",
      0,
      [],
      #"",
      #"",
    ),
    !source_matches(
      [requested_asset(policy, #"01", 7, 0)],
      source,
      #"",
      #"",
      0,
      [],
      policy,
      #"01",
    ),
  }
}

test shared_source_walk_rejects_repeated_source_index() fail {
  let policy = #"11111111111111111111111111111111111111111111111111111111"
  source_matches(
    [requested_asset(policy, #"01", 7, 0), requested_asset(policy, #"01", 7, 0)],
    assets.from_asset(policy, #"01", 7),
    #"",
    #"",
    0,
    [],
    #"",
    #"",
  )
}
