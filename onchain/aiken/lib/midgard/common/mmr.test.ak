use aiken/builtin
use aiken/collection/list
use aiken/primitive/bytearray
use midgard/common/mmr.{
  EventBlockProof, MmrAppendWitness, leaf_hash, mmr_append, mmr_empty_root,
  mmr_verify_leaf, verify_withdrawals_block_proof_data,
}

fn h32(tag: Int) -> ByteArray {
  builtin.blake2b_256(builtin.serialise_data(builtin.i_data(tag)))
}

fn node_hash_test(left: ByteArray, right: ByteArray) -> ByteArray {
  builtin.blake2b_256(
    builtin.append_bytearray(#"01", builtin.append_bytearray(left, right)),
  )
}

fn bag_peaks(peaks: List<ByteArray>) -> ByteArray {
  when peaks is {
    [] -> mmr_empty_root
    [p, ..rest] ->
      builtin.blake2b_256(
        builtin.append_bytearray(
          #"02",
          builtin.append_bytearray(p, bag_peaks(rest)),
        ),
      )
  }
}

fn split_carry(
  peaks: List<ByteArray>,
  count: Int,
) -> (List<ByteArray>, List<ByteArray>) {
  if count % 2 == 0 {
    ([], peaks)
  } else {
    expect [head, ..tail] = peaks
    let (carry, rest) = split_carry(tail, count / 2)
    ([head, ..carry], rest)
  }
}

fn append_peaks(
  peaks: List<ByteArray>,
  count: Int,
  node: ByteArray,
) -> List<ByteArray> {
  if count % 2 == 0 {
    [node, ..peaks]
  } else {
    expect [left, ..rest] = peaks
    append_peaks(rest, count / 2, node_hash_test(left, node))
  }
}

fn build_peaks_and_verify_append(
  i: Int,
  target: Int,
  peaks: List<ByteArray>,
  root: ByteArray,
) -> (List<ByteArray>, ByteArray) {
  if i >= target {
    (peaks, root)
  } else {
    let wd = h32(i * 2 + 1)
    let forced = h32(i * 2 + 2)
    let (carry, tail) = split_carry(peaks, i)
    let next_root = mmr_append(
      i,
      root,
      wd,
      forced,
      MmrAppendWitness { carry_peaks: carry, tail_bag: bag_peaks(tail) },
    )
    let next_peaks = append_peaks(peaks, i, leaf_hash(wd, forced))
    expect next_root == bag_peaks(next_peaks)
    build_peaks_and_verify_append(i + 1, target, next_peaks, next_root)
  }
}

/// Build a full binary tree over `leaves[start .. start + len)` (power-of-2 `len`)
/// and return `(root, siblings_for_target)` when `target` is inside the range.
fn tree_root(leaves: List<ByteArray>) -> ByteArray {
  when leaves is {
    [single] -> single
    _ -> {
      let half = list.length(leaves) / 2
      let left = list.take(leaves, half)
      let right = list.drop(leaves, half)
      node_hash_test(tree_root(left), tree_root(right))
    }
  }
}

fn tree_proof(leaves: List<ByteArray>, index: Int) -> (Int, List<ByteArray>) {
  let n = list.length(leaves)
  if n == 1 {
    (0, [])
  } else {
    let half = n / 2
    let left = list.take(leaves, half)
    let right = list.drop(leaves, half)
    if index < half {
      let (bits, sibs) = tree_proof(left, index)
      (bits, list.concat(sibs, [tree_root(right)]))
    } else {
      let (bits, sibs) = tree_proof(right, index - half)
      (bits + half, list.concat(sibs, [tree_root(left)]))
    }
  }
}

fn make_leaves(i: Int, n: Int) -> List<ByteArray> {
  if i >= n {
    []
  } else {
    [leaf_hash(h32(i * 2 + 1), h32(i * 2 + 2)), ..make_leaves(i + 1, n)]
  }
}

fn pow2(k: Int) -> Int {
  if k <= 0 {
    1
  } else {
    2 * pow2(k - 1)
  }
}

/// Extract `(prefix_peaks, peak_leaves, tail_peaks, local_index)` for `target_idx`
/// inside an MMR of `total` leaves (peaks ordered LSB-first).
fn locate_in_mmr(
  leaves: List<ByteArray>,
  total: Int,
  bit: Int,
  offset_from_end: Int,
  target_idx: Int,
  peaks_lsb: List<ByteArray>,
  prefix_rev: List<ByteArray>,
) -> (List<ByteArray>, List<ByteArray>, List<ByteArray>, Int) {
  let size = pow2(bit)
  if total / size % 2 == 1 {
    expect [peak_hash, ..rest_peaks] = peaks_lsb
    let peak_end = list.length(leaves) - offset_from_end
    let peak_start = peak_end - size
    if target_idx >= peak_start && target_idx < peak_end {
      let peak_leaves = list.take(list.drop(leaves, peak_start), size)
      (
        list.reverse(prefix_rev),
        peak_leaves,
        rest_peaks,
        target_idx - peak_start,
      )
    } else {
      locate_in_mmr(
        leaves,
        total,
        bit + 1,
        offset_from_end + size,
        target_idx,
        rest_peaks,
        [peak_hash, ..prefix_rev],
      )
    }
  } else {
    locate_in_mmr(
      leaves,
      total,
      bit + 1,
      offset_from_end,
      target_idx,
      peaks_lsb,
      prefix_rev,
    )
  }
}

fn prove_index(
  leaves: List<ByteArray>,
  peaks_lsb: List<ByteArray>,
  idx: Int,
) -> EventBlockProof {
  let (prefix_peaks, peak_leaves, tail_peaks, local_idx) = locate_in_mmr(
    leaves,
    list.length(leaves),
    0,
    0,
    idx,
    peaks_lsb,
    [],
  )
  let (path_bits, siblings) = tree_proof(peak_leaves, local_idx)
  EventBlockProof {
    withdrawals_root: h32(idx * 2 + 1),
    forced_transactions_root: h32(idx * 2 + 2),
    path_bits,
    siblings,
    prefix_peaks,
    tail_bag: bag_peaks(tail_peaks),
  }
}

fn verify_all_leaves(
  i: Int,
  n: Int,
  leaves: List<ByteArray>,
  peaks_lsb: List<ByteArray>,
  root: ByteArray,
) -> Bool {
  if i >= n {
    True
  } else {
    let proof = prove_index(leaves, peaks_lsb, i)
    let proof_data: Data = proof
    let verified_wd = verify_withdrawals_block_proof_data(root, proof_data)
    and {
      mmr_verify_leaf(root, proof),
      verified_wd == proof.withdrawals_root,
      verify_all_leaves(i + 1, n, leaves, peaks_lsb, root),
    }
  }
}

test mmr_append_and_verify_across_powers_of_two() {
  let sizes = [1, 2, 3, 4, 5, 7, 8, 9, 15, 16, 17, 31, 32, 33]
  list.all(
    sizes,
    fn(n) {
      let (peaks, root) = build_peaks_and_verify_append(
        0,
        n,
        [],
        mmr_empty_root,
      )
      let leaves = make_leaves(0, n)
      verify_all_leaves(0, n, leaves, peaks, root)
    },
  )
}

test mmr_append_rejects_extra_carry_peak_on_even_count() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 2, [], mmr_empty_root)
  expect [p0] = peaks
  mmr_append(
    2,
    root,
    h32(100),
    h32(101),
    MmrAppendWitness { carry_peaks: [p0], tail_bag: mmr_empty_root },
  ) != #""
}

test mmr_append_rejects_missing_carry_peak_on_odd_count() fail {
  let (_, root) = build_peaks_and_verify_append(0, 3, [], mmr_empty_root)
  mmr_append(
    3,
    root,
    h32(100),
    h32(101),
    MmrAppendWitness { carry_peaks: [], tail_bag: root },
  ) != #""
}

test mmr_append_rejects_tampered_tail_bag() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 3, [], mmr_empty_root)
  let (carry, _) = split_carry(peaks, 3)
  mmr_append(
    3,
    root,
    h32(100),
    h32(101),
    MmrAppendWitness { carry_peaks: carry, tail_bag: h32(999) },
  ) != #""
}

test mmr_verify_rejects_swapped_path_bits() {
  let (peaks, root) = build_peaks_and_verify_append(0, 4, [], mmr_empty_root)
  let leaves = make_leaves(0, 4)
  let p = prove_index(leaves, peaks, 1)
  !mmr_verify_leaf(root, EventBlockProof { ..p, path_bits: p.path_bits + 1 })
}

test mmr_verify_rejects_negative_path_bits() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 2, [], mmr_empty_root)
  let leaves = make_leaves(0, 2)
  let p = prove_index(leaves, peaks, 0)
  mmr_verify_leaf(root, EventBlockProof { ..p, path_bits: -1 })
}

test mmr_verify_rejects_boundary_shift_roots() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 1, [], mmr_empty_root)
  let leaves = make_leaves(0, 1)
  let p = prove_index(leaves, peaks, 0)
  let combined = bytearray.concat(
    p.withdrawals_root,
    p.forced_transactions_root,
  )
  // 30 B + 34 B has identical concatenation bytes, but must be rejected!
  let shifted = EventBlockProof {
    ..p,
    withdrawals_root: bytearray.take(combined, 30),
    forced_transactions_root: bytearray.drop(combined, 30),
  }
  mmr_verify_leaf(root, shifted)
}

test mmr_verify_rejects_internal_node_spoofing() {
  let (peaks, root) = build_peaks_and_verify_append(0, 2, [], mmr_empty_root)
  let leaves = make_leaves(0, 2)
  expect [l0, l1] = leaves
  // Try passing the two leaves directly as if `H(00 || l0 || l1)` matched `H(01 || l0 || l1)`
  let spoof = EventBlockProof {
    withdrawals_root: l0,
    forced_transactions_root: l1,
    path_bits: 0,
    siblings: [],
    prefix_peaks: [],
    tail_bag: mmr_empty_root,
  }
  expect [only_peak] = peaks
  expect only_peak == node_hash_test(l0, l1)
  !mmr_verify_leaf(root, spoof)
}

test mmr_golden_cross_language_three_leaf_roots() {
  let w0 = #"0101010101010101010101010101010101010101010101010101010101010101"
  let f0 = #"0202020202020202020202020202020202020202020202020202020202020202"
  let w1 = #"0303030303030303030303030303030303030303030303030303030303030303"
  let f1 = #"0404040404040404040404040404040404040404040404040404040404040404"
  let w2 = #"0505050505050505050505050505050505050505050505050505050505050505"
  let f2 = #"0606060606060606060606060606060606060606060606060606060606060606"
  let l0 = leaf_hash(w0, f0)
  let r1 = mmr_append(
    0,
    mmr_empty_root,
    w0,
    f0,
    MmrAppendWitness { carry_peaks: [], tail_bag: mmr_empty_root },
  )
  let r2 = mmr_append(
    1,
    r1,
    w1,
    f1,
    MmrAppendWitness { carry_peaks: [l0], tail_bag: mmr_empty_root },
  )
  let r3 = mmr_append(
    2,
    r2,
    w2,
    f2,
    MmrAppendWitness { carry_peaks: [], tail_bag: r2 },
  )
  and {
    r1 == #"4044d5a8f5a841a835b682f3ea3066bdc14737a90497ec8289b0b012eb2f5af7",
    r2 == #"2d9808ff505d272ea43d874e0208991443f0d1c31f3d1e1866cfcb7da81aeaa8",
    r3 == #"55b8559c8bd1b20986422d13301f00d9fc2e03025ef86e057968627cd70dd22a",
  }
}

test mmr_append_rejects_boundary_shift_tail_bag() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 1, [], mmr_empty_root)
  expect [p0] = peaks
  let combined = bytearray.concat(p0, mmr_empty_root)
  mmr_append(
    1,
    root,
    h32(100),
    h32(101),
    MmrAppendWitness {
      carry_peaks: [bytearray.take(combined, 31)],
      tail_bag: bytearray.drop(combined, 31),
    },
  ) != #""
}

test mmr_append_rejects_negative_old_count() fail {
  mmr_append(
    -2,
    mmr_empty_root,
    h32(100),
    h32(101),
    MmrAppendWitness { carry_peaks: [], tail_bag: mmr_empty_root },
  ) != #""
}

test mmr_verify_rejects_non_canonical_high_path_bits() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 2, [], mmr_empty_root)
  let leaves = make_leaves(0, 2)
  let p = prove_index(leaves, peaks, 0)
  // `siblings` has length 1, so `path_bits = 2` matches bit 0 == 0 but carries a
  // non-canonical high bit that must be rejected.
  mmr_verify_leaf(root, EventBlockProof { ..p, path_bits: 2 })
}

test mmr_verify_rejects_proof_against_empty_root() {
  let (peaks, _) = build_peaks_and_verify_append(0, 1, [], mmr_empty_root)
  let leaves = make_leaves(0, 1)
  let p = prove_index(leaves, peaks, 0)
  !mmr_verify_leaf(mmr_empty_root, p)
}

test verify_withdrawals_block_proof_data_rejects_non_canonical_high_path_bits() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 2, [], mmr_empty_root)
  let leaves = make_leaves(0, 2)
  let p = prove_index(leaves, peaks, 0)
  let bad_data: Data = EventBlockProof { ..p, path_bits: 2 }
  verify_withdrawals_block_proof_data(root, bad_data) != #""
}

test verify_withdrawals_block_proof_data_rejects_trailing_field() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 1, [], mmr_empty_root)
  let leaves = make_leaves(0, 1)
  let p = prove_index(leaves, peaks, 0)
  let bad_data = builtin.constr_data(
    0,
    [
      builtin.b_data(p.withdrawals_root),
      builtin.b_data(p.forced_transactions_root),
      builtin.i_data(p.path_bits),
      builtin.list_data([]),
      builtin.list_data([]),
      builtin.b_data(p.tail_bag),
      builtin.i_data(99),
    ],
  )
  verify_withdrawals_block_proof_data(root, bad_data) != #""
}

test verify_withdrawals_block_proof_data_rejects_wrong_constr_tag() fail {
  let (peaks, root) = build_peaks_and_verify_append(0, 1, [], mmr_empty_root)
  let leaves = make_leaves(0, 1)
  let p = prove_index(leaves, peaks, 0)
  let bad_data = builtin.constr_data(
    1,
    [
      builtin.b_data(p.withdrawals_root),
      builtin.b_data(p.forced_transactions_root),
      builtin.i_data(p.path_bits),
      builtin.list_data([]),
      builtin.list_data([]),
      builtin.b_data(p.tail_bag),
    ],
  )
  verify_withdrawals_block_proof_data(root, bad_data) != #""
}
