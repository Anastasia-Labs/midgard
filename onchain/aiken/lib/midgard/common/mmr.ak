//// Fixed 32-byte bagged Merkle Mountain Range (MMR) over merged event-bearing
//// L2 blocks (`withdrawals_root`, `forced_transactions_root`).
////
//// Domain separation tags prevent cross-layer, truncation, and boundary-shift
//// forgery:
//// - `0x00`: leaf hash `blake2b_256(#"00" <> withdrawals_root(32B) <> forced_transactions_root(32B))`
//// - `0x01`: internal binary-tree node `blake2b_256(#"01" <> left(32B) <> right(32B))`
//// - `0x02`: LSB-first right-nested peak bag `blake2b_256(#"02" <> peak(32B) <> tail_bag(32B))`
////
//// Peaks are ordered LSB-first (newest / smallest peak at the head), so:
//// - Appending touches only the `trailing_ones(old_count)` lowest peaks
////   (32 B `tail_bag` witness on 50% of appends; 64 B amortized and 4 hashes).
//// - Verifying freshly merged blocks requires only 0..4 siblings and 0..2
////   prefix peaks.

use aiken/builtin
use aiken/primitive/bytearray

pub const mmr_empty_root: ByteArray =
  #"0000000000000000000000000000000000000000000000000000000000000000"

pub type MmrAppendWitness {
  /// LSB-first low peaks consumed by carries across the entire append.
  /// A singleton append needs `trailing_ones(old_count)` peaks.
  carry_peaks: List<ByteArray>,
  /// Bagged hash of the unchanged higher peaks (the old root if none open).
  tail_bag: ByteArray,
}

pub type EventBlockProof {
  withdrawals_root: ByteArray,
  forced_transactions_root: ByteArray,
  /// Bit `i` (LSB-first) is `0` when the node at level `i` is a left child and
  /// `1` when it is a right child.
  path_bits: Int,
  /// Bottom-up sibling hashes within the peak's binary Merkle tree.
  siblings: List<ByteArray>,
  /// Newer peaks `[p_0, ..., p_{k-1}]` ahead of this block's peak `p_k` in
  /// LSB-first order.
  prefix_peaks: List<ByteArray>,
  /// Bagged hash of all older peaks `[p_{k+1}, ..., p_{m-1}]`
  /// (`mmr_empty_root` for the oldest peak).
  tail_bag: ByteArray,
}

pub fn leaf_hash(
  withdrawals_root: ByteArray,
  forced_transactions_root: ByteArray,
) -> ByteArray {
  builtin.blake2b_256(
    builtin.append_bytearray(
      #"00",
      builtin.append_bytearray(withdrawals_root, forced_transactions_root),
    ),
  )
}

fn node_hash(left: ByteArray, right: ByteArray) -> ByteArray {
  builtin.blake2b_256(
    builtin.append_bytearray(#"01", builtin.append_bytearray(left, right)),
  )
}

fn bag_step(peak: ByteArray, tail_bag: ByteArray) -> ByteArray {
  builtin.blake2b_256(
    builtin.append_bytearray(#"02", builtin.append_bytearray(peak, tail_bag)),
  )
}

fn mmr_carry(
  carry_peaks: List<ByteArray>,
  count: Int,
  node: ByteArray,
  tail_bag: ByteArray,
) -> (ByteArray, ByteArray) {
  let half = count / 2
  if half + half == count {
    expect [] = carry_peaks
    (tail_bag, node)
  } else {
    expect [left, ..rest] = carry_peaks
    let parent = node_hash(left, node)
    let (rest_old_bag, final_peak) = mmr_carry(rest, half, parent, tail_bag)
    (bag_step(left, rest_old_bag), final_peak)
  }
}

/// Verifies `(carry_peaks, tail_bag)` against `old_mmr_root` in one pass and
/// returns the updated 32-byte bagged `mmr_root` after appending
/// `(withdrawals_root, forced_transactions_root)`.
pub fn mmr_append(
  old_count: Int,
  old_mmr_root: ByteArray,
  withdrawals_root: ByteArray,
  forced_transactions_root: ByteArray,
  witness: MmrAppendWitness,
) -> ByteArray {
  let MmrAppendWitness { carry_peaks, tail_bag } = witness
  expect old_count >= 0
  expect bytearray.length(tail_bag) == 32
  expect bytearray.length(withdrawals_root) == 32
  expect bytearray.length(forced_transactions_root) == 32
  let leaf = leaf_hash(withdrawals_root, forced_transactions_root)
  let (reconstructed_old_root, new_peak) = mmr_carry(
    carry_peaks,
    old_count,
    leaf,
    tail_bag,
  )
  expect builtin.equals_bytearray(reconstructed_old_root, old_mmr_root)
  bag_step(new_peak, tail_bag)
}

fn climb_merkle(
  node: ByteArray,
  path_bits: Int,
  siblings: List<ByteArray>,
) -> ByteArray {
  when siblings is {
    [] -> {
      // Rejects both negative `path_bits` (floor `divideInteger(neg, 2) <= -1`)
      // and non-canonical high bits (`path_bits >= 2^len(siblings)`).
      expect path_bits == 0
      node
    }
    [sib, ..rest] -> {
      let half = path_bits / 2
      let next = if half + half == path_bits {
        node_hash(node, sib)
      } else {
        node_hash(sib, node)
      }
      climb_merkle(next, half, rest)
    }
  }
}

/// Append into the opened low peaks. The higher bag is shared by every
/// event in the batch. Exhausting peaks during a carry refuses a short proof.
pub fn append_peak(
  count: Int,
  peaks: List<ByteArray>,
  node: ByteArray,
) -> List<ByteArray> {
  if count % 2 == 0 {
    [node, ..peaks]
  } else {
    expect [left, ..rest] = peaks
    append_peak(count / 2, rest, node_hash(left, node))
  }
}

pub fn fold_prefix_peaks(
  prefix_peaks: List<ByteArray>,
  acc: ByteArray,
) -> ByteArray {
  when prefix_peaks is {
    [] -> acc
    [p, ..rest] -> bag_step(p, fold_prefix_peaks(rest, acc))
  }
}

/// Verifies that `(withdrawals_root, forced_transactions_root)` is an appended
/// leaf committed inside `expected_mmr_root`.
pub fn mmr_verify_leaf(
  expected_mmr_root: ByteArray,
  proof: EventBlockProof,
) -> Bool {
  let
      EventBlockProof {
        withdrawals_root,
        forced_transactions_root,
        path_bits,
        siblings,
        prefix_peaks,
        tail_bag,
      }
    = proof
  expect bytearray.length(withdrawals_root) == 32
  expect bytearray.length(forced_transactions_root) == 32
  let leaf = leaf_hash(withdrawals_root, forced_transactions_root)
  let peak = climb_merkle(leaf, path_bits, siblings)
  let from_peak = bag_step(peak, tail_bag)
  builtin.equals_bytearray(
    fold_prefix_peaks(prefix_peaks, from_peak),
    expected_mmr_root,
  )
}

fn climb_merkle_data(
  node: ByteArray,
  path_bits: Int,
  siblings_data: List<Data>,
) -> ByteArray {
  when siblings_data is {
    [] -> {
      expect path_bits == 0
      node
    }
    [sib_data, ..rest] -> {
      let sib = builtin.un_b_data(sib_data)
      let half = path_bits / 2
      let next = if half + half == path_bits {
        node_hash(node, sib)
      } else {
        node_hash(sib, node)
      }
      climb_merkle_data(next, half, rest)
    }
  }
}

fn fold_prefix_peaks_data(
  prefix_peaks_data: List<Data>,
  acc: ByteArray,
) -> ByteArray {
  when prefix_peaks_data is {
    [] -> acc
    [p_data, ..rest] ->
      bag_step(builtin.un_b_data(p_data), fold_prefix_peaks_data(rest, acc))
  }
}

/// Raw-`Data` verifier for `retirement.ak` `SettleWithdrawals`: authenticates
/// an `EventBlockProof` against `expected_mmr_root` and returns its verified
/// 32-byte `withdrawals_root`.
pub fn verify_withdrawals_block_proof_data(
  expected_mmr_root: ByteArray,
  proof_data: Data,
) -> ByteArray {
  let pair = builtin.un_constr_data(proof_data)
  expect builtin.fst_pair(pair) == 0
  expect
      [
        wd_root_data, forced_root_data, path_bits_data, siblings_list_data,
        prefix_peaks_list_data, tail_bag_data,
      ]
    = builtin.snd_pair(pair)
  let wd_root = builtin.un_b_data(wd_root_data)
  let forced_root = builtin.un_b_data(forced_root_data)
  let path_bits = builtin.un_i_data(path_bits_data)
  let siblings_data = builtin.un_list_data(siblings_list_data)
  let prefix_peaks_data = builtin.un_list_data(prefix_peaks_list_data)
  let tail_bag = builtin.un_b_data(tail_bag_data)
  // Pinning `wd_root` to 32 B fixes the leaf split inside the 65 B preimage
  // (`0x00 <> wd_root <> forced_root`), so `forced_root` is pinned to 32 B by
  // the committed leaf hash.
  expect builtin.length_of_bytearray(wd_root) == 32
  let leaf = leaf_hash(wd_root, forced_root)
  let peak = climb_merkle_data(leaf, path_bits, siblings_data)
  let from_peak = bag_step(peak, tail_bag)
  expect
    builtin.equals_bytearray(
      fold_prefix_peaks_data(prefix_peaks_data, from_peak),
      expected_mmr_root,
    )
  wd_root
}
