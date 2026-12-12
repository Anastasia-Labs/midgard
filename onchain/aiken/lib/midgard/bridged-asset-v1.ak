//// Domain-separated derived policy IDs for L1 native assets bridged onto L2.
////
//// Bridged L1 assets live in a cryptographically disjoint policy namespace
//// (`0xff || "MidgardBridgedL1PolicyV1" || l1_policy_id`) so L2 minting
//// policies (`0x00` NativeCardano, `0x03` PlutusV3, `0x80` MidgardV1) can
//// never mint or burn bridged L1 assets, and L2-native tokens can never
//// impersonate bridged L1 assets on withdrawal. ADA (`#""`) and every
//// `AssetName` are preserved verbatim.

use aiken/builtin
use aiken/collection/dict
use aiken/crypto.{blake2b_224}
use aiken/primitive/bytearray
use cardano/assets

/// 25-byte domain prefix: `0xff || "MidgardBridgedL1PolicyV1"`.
/// Leading byte `0xff` is disjoint from every Cardano (`0x00..0x7f`) and
/// Midgard (`0x80..0xfe`) script hash version prefix.
pub const bridged_l1_policy_domain_v1: ByteArray =
  #"ff4d696467617264427269646765644c31506f6c6963795631"

/// Derive the canonical 28-byte L2 policy ID for a 28-byte L1 native policy ID.
pub fn bridged_l2_policy_id(l1_policy_id: assets.PolicyId) -> assets.PolicyId {
  expect bytearray.length(l1_policy_id) == 28
  bridged_l1_policy_domain_v1
    |> bytearray.concat(l1_policy_id)
    |> blake2b_224
}

fn map_non_ada_policies(
  entries: Pairs<assets.PolicyId, dict.Dict<assets.AssetName, Int>>,
) -> Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>> {
  when entries is {
    [] -> []
    [Pair(policy, tokens), ..rest] ->
      if policy == assets.ada_policy_id {
        map_non_ada_policies(rest)
      } else {
        [
          Pair(bridged_l2_policy_id(policy), dict.to_pairs(tokens)),
          ..map_non_ada_policies(rest)
        ]
      }
  }
}

fn pair_up(
  xs: Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>,
) -> List<Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>> {
  when xs is {
    [] -> []
    [a] -> [[a]]
    [a, b, ..rest] ->
      if builtin.less_than_bytearray(a.1st, b.1st) {
        [[a, b], ..pair_up(rest)]
      } else if a.1st == b.1st {
        fail @"duplicate derived bridged policy id"
      } else {
        [[b, a], ..pair_up(rest)]
      }
  }
}

fn merge_unique_policies(
  left: Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>,
  right: Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>,
) -> Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>> {
  when left is {
    [] -> right
    [l_head, ..l_tail] ->
      when right is {
        [] -> left
        [r_head, ..r_tail] ->
          if builtin.less_than_bytearray(l_head.1st, r_head.1st) {
            [l_head, ..merge_unique_policies(l_tail, right)]
          } else if l_head.1st == r_head.1st {
            fail @"duplicate derived bridged policy id"
          } else {
            [r_head, ..merge_unique_policies(left, r_tail)]
          }
      }
  }
}

fn merge_pairs(
  runs: List<Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>>,
) -> List<Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>> {
  when runs is {
    [] -> []
    [a] -> [a]
    [a, b, ..rest] -> [merge_unique_policies(a, b), ..merge_pairs(rest)]
  }
}

fn merge_all(
  runs: List<Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>>,
) -> Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>> {
  when runs is {
    [] -> []
    [only] -> only
    _ -> merge_all(merge_pairs(runs))
  }
}

/// Sort `(derived_l2_policy_id, tokens)` pairs in strictly ascending policy
/// byte order (`O(P log P)` bottom-up merge sort), failing on duplicate keys.
pub fn sort_unique_policies(
  xs: Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>>,
) -> Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>> {
  when xs is {
    [] -> []
    [_] -> xs
    _ -> merge_all(pair_up(xs))
  }
}

/// Project every non-ADA policy in an L1 `Value` to its derived L2 bridged
/// policy ID, sorted in ascending L2 policy byte order (`O(P log P)`). Inner
/// per-policy token lists are preserved verbatim without re-scanning.
pub fn project_l1_non_ada_policies(
  value: assets.Value,
) -> Pairs<assets.PolicyId, Pairs<assets.AssetName, Int>> {
  value
    |> assets.to_pairs
    |> map_non_ada_policies
    |> sort_unique_policies
}
