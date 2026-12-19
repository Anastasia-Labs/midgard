//// Closure-free, flattened raw-`Data` Merkle Patricia Forestry inclusion
//// verifier, bit-for-bit equivalent to `aiken/merkle_patricia_forestry.has`
//// with zero nested Merkle helper calls (`merkle_16_buf` / `merkle_8_null` /
//// `sparse_merkle_16` all flat with inlined `blake2b_256(append_bytearray)`).

use aiken/builtin.{
  append_bytearray, blake2b_256, cons_bytearray, equals_bytearray,
  index_bytearray, length_of_bytearray, read_bit, slice_bytearray,
}
use aiken/merkle_patricia_forestry as mpf
use aiken/merkle_patricia_forestry/merkling

const null_hash: ByteArray =
  #"0000000000000000000000000000000000000000000000000000000000000000"

const null_hash_2: ByteArray =
  blake2b_256(append_bytearray(null_hash, null_hash))

const null_hash_4: ByteArray =
  blake2b_256(append_bytearray(null_hash_2, null_hash_2))

const null_hash_8: ByteArray =
  blake2b_256(append_bytearray(null_hash_4, null_hash_4))

fn nibble(path: ByteArray, index: Int) -> Int {
  let q = index / 2
  let byte = index_bytearray(path, q)
  if q * 2 == index {
    byte / 16
  } else {
    byte % 16
  }
}

fn suffix(path: ByteArray, cursor: Int) -> ByteArray {
  let q = cursor / 2
  if q * 2 == cursor {
    cons_bytearray(0xff, slice_bytearray(q, 32, path))
  } else {
    cons_bytearray(
      0x10,
      cons_bytearray(
        index_bytearray(path, q) % 16,
        slice_bytearray(q + 1, 32, path),
      ),
    )
  }
}

fn nibbles(path: ByteArray, start: Int, end: Int) -> ByteArray {
  if start >= end {
    #""
  } else {
    cons_bytearray(nibble(path, start), nibbles(path, start + 1, end))
  }
}

/// Flat 4-level Merkle-16 using Plutus V3 `read_bit` directly on the 32-byte
/// `path` (eliminating `nibble()` and all `branch / 2` / `b * 2` integer ops).
fn merkle_16_path(
  path: ByteArray,
  cursor: Int,
  root: ByteArray,
  neighbors: ByteArray,
) -> ByteArray {
  let bit0 = 252 - cursor * 4
  let n1 = slice_bytearray(96, 32, neighbors)
  let h1 = if read_bit(path, bit0) {
    blake2b_256(append_bytearray(n1, root))
  } else {
    blake2b_256(append_bytearray(root, n1))
  }
  let n2 = slice_bytearray(64, 32, neighbors)
  let h2 = if read_bit(path, bit0 + 1) {
    blake2b_256(append_bytearray(n2, h1))
  } else {
    blake2b_256(append_bytearray(h1, n2))
  }
  let n4 = slice_bytearray(32, 32, neighbors)
  let h4 = if read_bit(path, bit0 + 2) {
    blake2b_256(append_bytearray(n4, h2))
  } else {
    blake2b_256(append_bytearray(h2, n4))
  }
  let n8 = slice_bytearray(0, 32, neighbors)
  if read_bit(path, bit0 + 3) {
    blake2b_256(append_bytearray(n8, h4))
  } else {
    blake2b_256(append_bytearray(h4, n8))
  }
}

/// Flat bottom-up 2-leaf sparse Merkle-16 (`me != nb`, both in `0..15`),
/// eliminating `sparse_merkle_8`, `sparse_merkle_4`, `merkle_8_null`, and
/// `merkle_4_null`.
fn sparse_merkle_16(
  me: Int,
  me_hash: ByteArray,
  nb: Int,
  nb_hash: ByteArray,
) -> ByteArray {
  let me1 = me / 2
  let nb1 = nb / 2
  if me1 == nb1 {
    let h1 = if me < nb {
      blake2b_256(append_bytearray(me_hash, nb_hash))
    } else {
      blake2b_256(append_bytearray(nb_hash, me_hash))
    }
    let b2 = me1 / 2
    let h2 = if b2 * 2 == me1 {
      blake2b_256(append_bytearray(h1, null_hash_2))
    } else {
      blake2b_256(append_bytearray(null_hash_2, h1))
    }
    let b3 = b2 / 2
    let h4 = if b3 * 2 == b2 {
      blake2b_256(append_bytearray(h2, null_hash_4))
    } else {
      blake2b_256(append_bytearray(null_hash_4, h2))
    }
    if b3 == 0 {
      blake2b_256(append_bytearray(h4, null_hash_8))
    } else {
      blake2b_256(append_bytearray(null_hash_8, h4))
    }
  } else {
    let m1 = if me1 * 2 == me {
      blake2b_256(append_bytearray(me_hash, null_hash))
    } else {
      blake2b_256(append_bytearray(null_hash, me_hash))
    }
    let n1 = if nb1 * 2 == nb {
      blake2b_256(append_bytearray(nb_hash, null_hash))
    } else {
      blake2b_256(append_bytearray(null_hash, nb_hash))
    }
    let me2 = me1 / 2
    let nb2 = nb1 / 2
    if me2 == nb2 {
      let h2 = if me1 < nb1 {
        blake2b_256(append_bytearray(m1, n1))
      } else {
        blake2b_256(append_bytearray(n1, m1))
      }
      let b3 = me2 / 2
      let h4 = if b3 * 2 == me2 {
        blake2b_256(append_bytearray(h2, null_hash_4))
      } else {
        blake2b_256(append_bytearray(null_hash_4, h2))
      }
      if b3 == 0 {
        blake2b_256(append_bytearray(h4, null_hash_8))
      } else {
        blake2b_256(append_bytearray(null_hash_8, h4))
      }
    } else {
      let m2 = if me2 * 2 == me1 {
        blake2b_256(append_bytearray(m1, null_hash_2))
      } else {
        blake2b_256(append_bytearray(null_hash_2, m1))
      }
      let n2 = if nb2 * 2 == nb1 {
        blake2b_256(append_bytearray(n1, null_hash_2))
      } else {
        blake2b_256(append_bytearray(null_hash_2, n1))
      }
      let me3 = me2 / 2
      let nb3 = nb2 / 2
      if me3 == nb3 {
        let h4 = if me2 < nb2 {
          blake2b_256(append_bytearray(m2, n2))
        } else {
          blake2b_256(append_bytearray(n2, m2))
        }
        if me3 == 0 {
          blake2b_256(append_bytearray(h4, null_hash_8))
        } else {
          blake2b_256(append_bytearray(null_hash_8, h4))
        }
      } else {
        let m4 = if me3 * 2 == me2 {
          blake2b_256(append_bytearray(m2, null_hash_4))
        } else {
          blake2b_256(append_bytearray(null_hash_4, m2))
        }
        let n4 = if nb3 * 2 == nb2 {
          blake2b_256(append_bytearray(n2, null_hash_4))
        } else {
          blake2b_256(append_bytearray(null_hash_4, n2))
        }
        if me3 == 0 {
          blake2b_256(append_bytearray(m4, n4))
        } else {
          blake2b_256(append_bytearray(n4, m4))
        }
      }
    }
  }
}

fn do_including_step(
  path: ByteArray,
  value_hash: ByteArray,
  cursor: Int,
  step_data: Data,
  rest: List<Data>,
) -> ByteArray {
  let step_pair = builtin.un_constr_data(step_data)
  let tag = builtin.fst_pair(step_pair)
  let fields = builtin.snd_pair(step_pair)
  let skip = builtin.un_i_data(builtin.head_list(fields))
  let f1 = builtin.tail_list(fields)
  let next_cursor = cursor + skip
  let child_cursor = next_cursor + 1
  let child_root = when rest is {
    [] -> blake2b_256(append_bytearray(suffix(path, child_cursor), value_hash))
    [next_step, ..next_rest] ->
      do_including_step(path, value_hash, child_cursor, next_step, next_rest)
  }
  let sub = if tag == 0 {
    // `Branch { skip, neighbors }`: read 4 nibble bits straight from `path`.
    merkle_16_path(
      path,
      next_cursor,
      child_root,
      builtin.un_b_data(builtin.head_list(f1)),
    )
  } else if tag == 2 {
    // `Leaf { skip, key, value }`: share `q = next_cursor / 2` and `nb_byte`
    // across both nibble lookups and `suffix(nb_key, next_cursor + 1)`.
    let nb_key = builtin.un_b_data(builtin.head_list(f1))
    let nb_val = builtin.un_b_data(builtin.head_list(builtin.tail_list(f1)))
    let q = next_cursor / 2
    let p_byte = index_bytearray(path, q)
    let nb_byte = index_bytearray(nb_key, q)
    if q * 2 == next_cursor {
      let branch = p_byte / 16
      let nb_nibble = nb_byte / 16
      expect branch != nb_nibble
      sparse_merkle_16(
        branch,
        child_root,
        nb_nibble,
        blake2b_256(
          append_bytearray(
            cons_bytearray(
              0x10,
              cons_bytearray(nb_byte % 16, slice_bytearray(q + 1, 32, nb_key)),
            ),
            nb_val,
          ),
        ),
      )
    } else {
      let branch = p_byte % 16
      let nb_nibble = nb_byte % 16
      expect branch != nb_nibble
      sparse_merkle_16(
        branch,
        child_root,
        nb_nibble,
        blake2b_256(
          append_bytearray(
            cons_bytearray(0xff, slice_bytearray(q + 1, 32, nb_key)),
            nb_val,
          ),
        ),
      )
    }
  } else {
    // `Fork { skip, neighbor: Neighbor { nibble, prefix, root } }`
    expect tag == 1
    let branch = nibble(path, next_cursor)
    let nb_pair = builtin.un_constr_data(builtin.head_list(f1))
    expect builtin.fst_pair(nb_pair) == 0
    let nb_fields = builtin.snd_pair(nb_pair)
    let nb_nibble = builtin.un_i_data(builtin.head_list(nb_fields))
    expect branch != nb_nibble
    let nf1 = builtin.tail_list(nb_fields)
    let nb_prefix = builtin.un_b_data(builtin.head_list(nf1))
    let nb_root = builtin.un_b_data(builtin.head_list(builtin.tail_list(nf1)))
    sparse_merkle_16(
      branch,
      child_root,
      nb_nibble,
      blake2b_256(append_bytearray(nb_prefix, nb_root)),
    )
  }
  if skip == 0 {
    blake2b_256(sub)
  } else if skip == 1 {
    blake2b_256(cons_bytearray(nibble(path, cursor), sub))
  } else {
    blake2b_256(append_bytearray(nibbles(path, cursor, next_cursor), sub))
  }
}

fn do_including_data(
  path: ByteArray,
  value_hash: ByteArray,
  steps: List<Data>,
) -> ByteArray {
  when steps is {
    [] -> blake2b_256(append_bytearray(cons_bytearray(0xff, path), value_hash))
    [step_data, ..rest] ->
      do_including_step(path, value_hash, 0, step_data, rest)
  }
}

/// Raw-`Data` inclusion check when caller already verified `length(root) == 32`.
pub fn has_data_checked_root(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof_steps: List<Data>,
) -> Bool {
  equals_bytearray(
    do_including_data(blake2b_256(key), blake2b_256(value), proof_steps),
    root,
  )
}

/// Raw-`Data` equivalent of `mpf.has(mpf.from_root(root), key, value, proof)`.
fn has_data(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof_steps: List<Data>,
) -> Bool {
  expect length_of_bytearray(root) == 32
  has_data_checked_root(root, key, value, proof_steps)
}

fn check_all_sparse_16(me: Int, nb: Int, h1: ByteArray, h2: ByteArray) -> Bool {
  if me >= 16 {
    True
  } else if nb >= 16 {
    check_all_sparse_16(me + 1, 0, h1, h2)
  } else if me == nb {
    check_all_sparse_16(me, nb + 1, h1, h2)
  } else {
    sparse_merkle_16(me, h1, nb, h2) == merkling.sparse_merkle_16(
      me,
      h1,
      nb,
      h2,
    ) && check_all_sparse_16(me, nb + 1, h1, h2)
  }
}

fn check_all_merkle_16_cursors(
  path: ByteArray,
  cursor: Int,
  root: ByteArray,
  neighbors: ByteArray,
) -> Bool {
  if cursor >= 64 {
    True
  } else {
    merkle_16_path(path, cursor, root, neighbors) == merkling.merkle_16(
      nibble(path, cursor),
      root,
      slice_bytearray(0, 32, neighbors),
      slice_bytearray(32, 32, neighbors),
      slice_bytearray(64, 32, neighbors),
      slice_bytearray(96, 32, neighbors),
    ) && check_all_merkle_16_cursors(path, cursor + 1, root, neighbors)
  }
}

test sparse_merkle_16_matches_stdlib_all_240_pairs() {
  check_all_sparse_16(0, 0, blake2b_256("a"), blake2b_256("b"))
}

test merkle_16_path_matches_stdlib_all_64_cursors() {
  let path = #"0123456789abcdef1032547698badcfefedcba98765432100f1e2d3c4b5a6978"
  let nb128 = append_bytearray(
    append_bytearray(blake2b_256("n0"), blake2b_256("n1")),
    append_bytearray(blake2b_256("n2"), blake2b_256("n3")),
  )
  check_all_merkle_16_cursors(path, 0, blake2b_256("leaf"), nb128)
}

test has_data_matches_mpf_has_across_branch_fork_leaf_and_skips() {
  let k1 = "key-alpha"
  let v1 = "val-alpha"
  let k2 = "key-beta"
  let v2 = "val-beta"
  let k3 = "key-gamma"
  let v3 = "val-gamma"
  let p_leaf_even: mpf.Proof = [
    mpf.Leaf { skip: 0, key: blake2b_256(k2), value: blake2b_256(v2) },
  ]
  let p_leaf_odd: mpf.Proof = [
    mpf.Leaf { skip: 1, key: blake2b_256(k2), value: blake2b_256(v2) },
  ]
  let p_fork: mpf.Proof = [
    mpf.Fork {
      skip: 1,
      neighbor: mpf.Neighbor {
        nibble: ( nibble(blake2b_256(k1), 1) + 1 ) % 16,
        prefix: #"0102",
        root: blake2b_256(v2),
      },
    },
    mpf.Leaf { skip: 2, key: blake2b_256(k3), value: blake2b_256(v3) },
  ]
  let nb128 = append_bytearray(
    append_bytearray(blake2b_256("n0"), blake2b_256("n1")),
    append_bytearray(blake2b_256("n2"), blake2b_256("n3")),
  )
  let p_branch: mpf.Proof = [
    mpf.Branch { skip: 0, neighbors: nb128 },
    mpf.Branch { skip: 1, neighbors: nb128 },
    mpf.Branch { skip: 3, neighbors: nb128 },
  ]
  let p_empty: mpf.Proof = []
  let d_empty: Data = p_empty
  let d_leaf_even: Data = p_leaf_even
  let d_leaf_odd: Data = p_leaf_odd
  let d_fork: Data = p_fork
  let d_branch: Data = p_branch
  let r_empty = do_including_data(blake2b_256(k1), blake2b_256(v1), [])
  let r_leaf_even = do_including_data(
    blake2b_256(k1),
    blake2b_256(v1),
    builtin.un_list_data(d_leaf_even),
  )
  let r_leaf_odd = do_including_data(
    blake2b_256(k1),
    blake2b_256(v1),
    builtin.un_list_data(d_leaf_odd),
  )
  let r_fork = do_including_data(
    blake2b_256(k1),
    blake2b_256(v1),
    builtin.un_list_data(d_fork),
  )
  let r_branch = do_including_data(
    blake2b_256(k1),
    blake2b_256(v1),
    builtin.un_list_data(d_branch),
  )
  and {
    mpf.has(mpf.from_root(r_empty), k1, v1, []),
    has_data(r_empty, k1, v1, builtin.un_list_data(d_empty)),
    mpf.has(mpf.from_root(r_leaf_even), k1, v1, p_leaf_even),
    has_data(r_leaf_even, k1, v1, builtin.un_list_data(d_leaf_even)),
    mpf.has(mpf.from_root(r_leaf_odd), k1, v1, p_leaf_odd),
    has_data(r_leaf_odd, k1, v1, builtin.un_list_data(d_leaf_odd)),
    mpf.has(mpf.from_root(r_fork), k1, v1, p_fork),
    has_data(r_fork, k1, v1, builtin.un_list_data(d_fork)),
    mpf.has(mpf.from_root(r_branch), k1, v1, p_branch),
    has_data(r_branch, k1, v1, builtin.un_list_data(d_branch)),
    !has_data(r_branch, k1, v2, builtin.un_list_data(d_branch)),
  }
}

test has_data_rejects_same_nibble_leaf_step() fail {
  let k = "key-alpha"
  let v = "val-alpha"
  let p_bad: mpf.Proof = [
    mpf.Leaf { skip: 0, key: blake2b_256(k), value: blake2b_256(v) },
  ]
  let d_bad: Data = p_bad
  has_data(blake2b_256("root"), k, v, builtin.un_list_data(d_bad))
}

test has_data_rejects_unknown_proof_step_tag() fail {
  let bad_step: Data = builtin.constr_data(3, [builtin.i_data(0)])
  has_data(blake2b_256("root"), "k", "v", [bad_step])
}
