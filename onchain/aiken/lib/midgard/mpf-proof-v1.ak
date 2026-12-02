use aiken/builtin.{
  and_bytearray, blake2b_256, index_bytearray, replicate_byte, slice_bytearray,
}
use aiken/collection/list
use aiken/merkle_patricia_forestry as mpf
use aiken/merkle_patricia_forestry/helpers.{combine, nibble, nibbles, suffix}
use aiken/merkle_patricia_forestry/merkling.{
  merkle_16, null_hash, null_hash_2, null_hash_4, null_hash_8, sparse_merkle_16,
}
use aiken/primitive/bytearray
use env

/// Canonical Midgard V1 MPF proof helpers.
const digest_byte_count: Int = 32

const path_nibble_count: Int = 64

/// A Midgard V1 MPF path is 64 nibbles, so a well-formed proof can never carry
/// more than one step per nibble. This is the protocol-wide ceiling on the
/// number of steps any single proof may contain, however it is carried.
pub const maximum_proof_step_count: Int = 64

// A byte is a nibble exactly when its four high bits are zero. The contextual
// Fork bound below caps this allocation at 62 bytes on every admitted route.
// Bulk builtins preserve the same predicate without one CEK closure per byte.
fn prefix_is_nibbles(prefix: ByteArray) -> Bool {
  let length = bytearray.length(prefix)
  and_bytearray(False, prefix, replicate_byte(length, 240)) == replicate_byte(
    length,
    0,
  )
}

/// The pinned Trie codec emits Fork only for a branch neighbor and writes one
/// byte per prefix nibble. The neighbor's own branching nibble must still fit
/// after that prefix. Leaf neighbors retain their distinct packed Leaf encoding.
pub fn fork_neighbor_is_well_formed(
  next_cursor: Int,
  neighbor: mpf.Neighbor,
) -> Bool {
  and {
    next_cursor + bytearray.length(neighbor.prefix) < path_nibble_count,
    neighbor.nibble >= 0,
    neighbor.nibble < 16,
    bytearray.length(neighbor.root) == digest_byte_count,
    prefix_is_nibbles(neighbor.prefix),
  }
}

// Nibbles [from, to) of two byte strings agree. An odd end on either side is
// compared on its own, and the whole bytes between are compared as one slice,
// so the cost does not grow with the span.
fn nibbles_agree(left: ByteArray, right: ByteArray, from: Int, to: Int) -> Bool {
  if from >= to {
    True
  } else if from % 2 == 1 {
    nibble(left, from) == nibble(right, from) && nibbles_agree(
      left,
      right,
      from + 1,
      to,
    )
  } else if to % 2 == 1 {
    nibble(left, to - 1) == nibble(right, to - 1) && nibbles_agree(
      left,
      right,
      from,
      to - 1,
    )
  } else {
    let start = from / 2
    let length = ( to - from ) / 2
    slice_bytearray(start, length, left) == slice_bytearray(
      start,
      length,
      right,
    )
  }
}

/// The last step of a proof is the only one whose neighbour the two roots of
/// a mutation read differently. The including side places the neighbour beside
/// the proven path at `next_cursor - 1`; the excluding side collapses the node
/// into it.
///
/// Leaf and branch node preimages are disjoint. A branch preimage is its
/// prefix, one byte per nibble and each below 16, followed by the merkle root
/// of its children. A leaf preimage opens with 0xff at an even cursor and with
/// 0x10 at an odd one, never with a byte below 16. So wherever a root is
/// compared with an authenticated one, a leaf and a branch cannot stand in for
/// each other. The checks below cover what that comparison does not reach.
///
/// A terminal `Leaf` neighbour shares the node's skipped prefix with the
/// proven path. The excluding root reads those key nibbles and the including
/// root never does, so without this a deletion could rewrite them, and an
/// insertion could claim a longer skip than the true divergence.
///
/// A terminal `Branch` in a deletion is pinned by
/// `terminal_branch_keeps_two_children` below.
pub fn terminal_leaf_neighbor_is_canonical(
  path: ByteArray,
  key: ByteArray,
  cursor: Int,
  next_cursor: Int,
) -> Bool {
  nibbles_agree(path, key, cursor, next_cursor - 1)
}

// The null root of a subtree of 2^(split_log - 1) slots: the empty half of a
// subtree of 2^split_log slots.
fn half_null(split_log: Int) -> ByteArray {
  if split_log == 1 {
    null_hash
  } else if split_log == 2 {
    null_hash_2
  } else {
    null_hash_4
  }
}

// Rebuilds a group from its opened split. `hash` covers 2^log slots; on each
// level above it the other half is empty, so its null root is derived here, and
// the side byte for that level says which half `hash` is (0 = left).
fn climb(hash: ByteArray, log: Int, opening: ByteArray, remaining: Int) {
  if remaining == 0 {
    hash
  } else {
    let empty = half_null(log + 1)
    let parent = if index_bytearray(opening, remaining - 1) == 0 {
      combine(hash, empty)
    } else {
      combine(empty, hash)
    }
    climb(parent, log + 1, opening, remaining - 1)
  }
}

// `opening` is one side byte per level from the group down to the split, then
// the split's two halves. The split is the first level whose halves are both
// non-null, so the group holds at least two children. A group that holds a
// single child has no such level, and no opening of it passes.
fn opened_group_splits(
  group: ByteArray,
  group_log: Int,
  opening: ByteArray,
) -> Bool {
  let depth = bytearray.length(opening) - 2 * digest_byte_count
  let split_log = group_log - depth
  if depth >= 0 && split_log >= 1 {
    let left = slice_bytearray(depth, digest_byte_count, opening)
    let right = slice_bytearray(
      depth + digest_byte_count,
      digest_byte_count,
      opening,
    )
    let empty = half_null(split_log)
    and {
      left != empty,
      right != empty,
      climb(combine(left, right), split_log, opening, depth) == group,
    }
  } else {
    False
  }
}

/// A terminal `Branch` in a deletion keeps the node as a branch, so the node
/// must still have two children once the proven key is gone. A node with one
/// other child collapses into that child instead, and the honest prover writes
/// it as a terminal `Leaf` or `Fork`. Without this check a `Branch` step can
/// stand in for such a node: its neighbour groups hash to the same including
/// root, and the excluding root keeps a one-child branch that no honest trie
/// has.
///
/// The groups are `n8`, `n4`, `n2` and `n1`, in that order in `neighbors`.
/// Two non-null groups hold two children. A lone `n1` holds one. A lone `n2`,
/// `n4` or `n8` may hold one or more, so the prover opens it
/// (`opened_group_splits`); the opening is ignored otherwise. Each group is
/// compared with the null root of its own size.
///
/// Only a deletion reads this. Insertion compares the excluding root with the
/// authenticated predecessor, which a one-child branch never equals, and
/// update rebuilds the node with the proven key still in it.
pub fn terminal_branch_keeps_two_children(
  neighbors: ByteArray,
  opening: ByteArray,
) -> Bool {
  let n8 = slice_bytearray(0, digest_byte_count, neighbors)
  let n4 = slice_bytearray(32, digest_byte_count, neighbors)
  let n2 = slice_bytearray(64, digest_byte_count, neighbors)
  let n1 = slice_bytearray(96, digest_byte_count, neighbors)
  if n8 != null_hash_8 {
    n4 != null_hash_4 || n2 != null_hash_2 || n1 != null_hash || opened_group_splits(
      n8,
      3,
      opening,
    )
  } else if n4 != null_hash_4 {
    n2 != null_hash_2 || n1 != null_hash || opened_group_splits(n4, 2, opening)
  } else if n2 != null_hash_2 {
    n1 != null_hash || opened_group_splits(n2, 1, opening)
  } else {
    False
  }
}

// Every walk starts at cursor 0 and each step advances it by at least one
// within the 64-nibble path, so a proof has at most 64 steps.
fn common_step_is_well_formed(cursor: Int, skip: Int) -> Bool {
  skip >= 0 && cursor + 1 + skip <= path_nibble_count
}

fn membership_proof_is_well_formed(
  path: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
) -> Bool {
  when proof is {
    [] -> True
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
        membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
        membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
        membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
  }
}

fn non_membership_proof_is_well_formed(
  path: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
) -> Bool {
  when proof is {
    [] -> True
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
        non_membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
        non_membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
    [mpf.Leaf { skip, key, value }] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
        terminal_leaf_neighbor_is_canonical(path, key, cursor, next_cursor),
      }
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
        non_membership_proof_is_well_formed(path, next_cursor, steps),
      }
    }
  }
}

// Removing the final fork compresses its shared path into the surviving
// neighbor. The skipped nibbles are part of that path, even when the neighbor
// itself has an empty prefix.
fn excluding_terminal_fork(
  path: ByteArray,
  cursor: Int,
  skip: Int,
  neighbor: mpf.Neighbor,
) -> ByteArray {
  combine(
    bytearray.concat(
      nibbles(path, cursor, cursor + skip),
      bytearray.push(neighbor.prefix, neighbor.nibble),
    ),
    neighbor.root,
  )
}

fn do_branch(
  path: ByteArray,
  cursor: Int,
  next_cursor: Int,
  root: ByteArray,
  neighbors: ByteArray,
) -> ByteArray {
  let branch = nibble(path, next_cursor - 1)
  let prefix = nibbles(path, cursor, next_cursor - 1)
  combine(
    prefix,
    merkle_16(
      branch,
      root,
      slice_bytearray(0, digest_byte_count, neighbors),
      slice_bytearray(32, digest_byte_count, neighbors),
      slice_bytearray(64, digest_byte_count, neighbors),
      slice_bytearray(96, digest_byte_count, neighbors),
    ),
  )
}

fn do_fork(
  path: ByteArray,
  cursor: Int,
  next_cursor: Int,
  root: ByteArray,
  neighbor: mpf.Neighbor,
) -> ByteArray {
  let branch = nibble(path, next_cursor - 1)
  let prefix = nibbles(path, cursor, next_cursor - 1)
  combine(
    prefix,
    sparse_merkle_16(
      branch,
      root,
      neighbor.nibble,
      combine(neighbor.prefix, neighbor.root),
    ),
  )
}

// Strict paired folds used by singleton state machines that must authenticate
// a predecessor and derive its exact successor in one bounded traversal. Each
// proof step is validated once and applies the same branch transform to both
// accumulators. The terminal Fork/Leaf arms deliberately preserve the
// forestry insert/delete semantics rather than treating a non-membership
// terminal as an ordinary recursive step.
fn do_insert_pair_strict(
  path: ByteArray,
  new_value_hash: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
) -> Option<(ByteArray, ByteArray)> {
  when proof is {
    [] -> Some((null_hash, combine(suffix(path, cursor), new_value_hash)))
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
      } {
        when
          do_insert_pair_strict(path, new_value_hash, next_cursor, steps)
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_branch(path, cursor, next_cursor, predecessor, neighbors),
                do_branch(path, cursor, next_cursor, successor, neighbors),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Fork { skip, neighbor }] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
      } {
        let predecessor = excluding_terminal_fork(path, cursor, skip, neighbor)
        let inserted = combine(suffix(path, next_cursor), new_value_hash)
        Some(
          (predecessor, do_fork(path, cursor, next_cursor, inserted, neighbor)),
        )
      } else {
        None
      }
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
      } {
        when
          do_insert_pair_strict(path, new_value_hash, next_cursor, steps)
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Leaf { skip, key, value }] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
        terminal_leaf_neighbor_is_canonical(path, key, cursor, next_cursor),
      } {
        let predecessor = combine(suffix(key, cursor), value)
        let inserted = combine(suffix(path, next_cursor), new_value_hash)
        let neighbor = mpf.Neighbor {
          prefix: suffix(key, next_cursor),
          nibble: nibble(key, next_cursor - 1),
          root: value,
        }
        Some(
          (predecessor, do_fork(path, cursor, next_cursor, inserted, neighbor)),
        )
      } else {
        None
      }
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
      } {
        when
          do_insert_pair_strict(path, new_value_hash, next_cursor, steps)
        is {
          Some((predecessor, successor)) -> {
            let neighbor = mpf.Neighbor {
              prefix: suffix(key, next_cursor),
              nibble: nibble(key, next_cursor - 1),
              root: value,
            }
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          }
          None -> None
        }
      } else {
        None
      }
    }
  }
}

fn do_update_pair_strict(
  path: ByteArray,
  old_value_hash: ByteArray,
  new_value_hash: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
) -> Option<(ByteArray, ByteArray)> {
  when proof is {
    [] ->
      Some(
        (
          combine(suffix(path, cursor), old_value_hash),
          combine(suffix(path, cursor), new_value_hash),
        ),
      )
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
      } {
        when
          do_update_pair_strict(
            path,
            old_value_hash,
            new_value_hash,
            next_cursor,
            steps,
          )
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_branch(path, cursor, next_cursor, predecessor, neighbors),
                do_branch(path, cursor, next_cursor, successor, neighbors),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
      } {
        when
          do_update_pair_strict(
            path,
            old_value_hash,
            new_value_hash,
            next_cursor,
            steps,
          )
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
      } {
        when
          do_update_pair_strict(
            path,
            old_value_hash,
            new_value_hash,
            next_cursor,
            steps,
          )
        is {
          Some((predecessor, successor)) -> {
            let neighbor = mpf.Neighbor {
              prefix: suffix(key, next_cursor),
              nibble: nibble(key, next_cursor - 1),
              root: value,
            }
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          }
          None -> None
        }
      } else {
        None
      }
    }
  }
}

fn do_delete_pair_strict(
  path: ByteArray,
  old_value_hash: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
  opening: ByteArray,
) -> Option<(ByteArray, ByteArray)> {
  when proof is {
    [] -> Some((combine(suffix(path, cursor), old_value_hash), null_hash))
    [mpf.Branch { skip, neighbors }] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
        terminal_branch_keeps_two_children(neighbors, opening),
      } {
        let included = combine(suffix(path, next_cursor), old_value_hash)
        Some(
          (
            do_branch(path, cursor, next_cursor, included, neighbors),
            do_branch(path, cursor, next_cursor, null_hash, neighbors),
          ),
        )
      } else {
        None
      }
    }
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(neighbors) == 4 * digest_byte_count,
      } {
        when
          do_delete_pair_strict(
            path,
            old_value_hash,
            next_cursor,
            steps,
            opening,
          )
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_branch(path, cursor, next_cursor, predecessor, neighbors),
                do_branch(path, cursor, next_cursor, successor, neighbors),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Fork { skip, neighbor }] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
      } {
        let included = combine(suffix(path, next_cursor), old_value_hash)
        Some(
          (
            do_fork(path, cursor, next_cursor, included, neighbor),
            excluding_terminal_fork(path, cursor, skip, neighbor),
          ),
        )
      } else {
        None
      }
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        fork_neighbor_is_well_formed(next_cursor, neighbor),
        nibble(path, next_cursor - 1) != neighbor.nibble,
      } {
        when
          do_delete_pair_strict(
            path,
            old_value_hash,
            next_cursor,
            steps,
            opening,
          )
        is {
          Some((predecessor, successor)) ->
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          None -> None
        }
      } else {
        None
      }
    }
    [mpf.Leaf { skip, key, value }] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
        terminal_leaf_neighbor_is_canonical(path, key, cursor, next_cursor),
      } {
        let included = combine(suffix(path, next_cursor), old_value_hash)
        let neighbor = mpf.Neighbor {
          prefix: suffix(key, next_cursor),
          nibble: nibble(key, next_cursor - 1),
          root: value,
        }
        Some(
          (
            do_fork(path, cursor, next_cursor, included, neighbor),
            combine(suffix(key, cursor), value),
          ),
        )
      } else {
        None
      }
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      if and {
        common_step_is_well_formed(cursor, skip),
        bytearray.length(key) == digest_byte_count,
        bytearray.length(value) == digest_byte_count,
        nibble(path, next_cursor - 1) != nibble(key, next_cursor - 1),
      } {
        when
          do_delete_pair_strict(
            path,
            old_value_hash,
            next_cursor,
            steps,
            opening,
          )
        is {
          Some((predecessor, successor)) -> {
            let neighbor = mpf.Neighbor {
              prefix: suffix(key, next_cursor),
              nibble: nibble(key, next_cursor - 1),
              root: value,
            }
            Some(
              (
                do_fork(path, cursor, next_cursor, predecessor, neighbor),
                do_fork(path, cursor, next_cursor, successor, neighbor),
              ),
            )
          }
          None -> None
        }
      } else {
        None
      }
    }
  }
}

fn do_excluding(path: ByteArray, cursor: Int, proof: mpf.Proof) -> ByteArray {
  when proof is {
    [] -> null_hash
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_excluding(path, next_cursor, steps)
      do_branch(path, cursor, next_cursor, root, neighbors)
    }
    [mpf.Fork { skip, neighbor }] ->
      excluding_terminal_fork(path, cursor, skip, neighbor)
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_excluding(path, next_cursor, steps)
      do_fork(path, cursor, next_cursor, root, neighbor)
    }
    [mpf.Leaf { key, value, .. }] -> combine(suffix(key, cursor), value)
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_excluding(path, next_cursor, steps)
      let neighbor = mpf.Neighbor {
        prefix: suffix(key, next_cursor),
        nibble: nibble(key, next_cursor - 1),
        root: value,
      }
      do_fork(path, cursor, next_cursor, root, neighbor)
    }
  }
}

/// Total, fail-closed membership verification for untrusted dispute witnesses.
pub fn has(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof: mpf.Proof,
) -> Bool {
  has_value_hash(root, key, blake2b_256(value), proof)
}

/// Mirror of the library's private `do_including`, specialised to take the
/// *hash* of the proved value instead of its preimage, so a published-chunk
/// challenge can start from the digest it authenticates.
/// `mpf_proof_v1_value_hash_membership_agrees_with_the_library` pins the
/// equivalence with the library.
fn do_including(
  path: ByteArray,
  value_hash: ByteArray,
  cursor: Int,
  proof: mpf.Proof,
) -> ByteArray {
  when proof is {
    [] -> combine(suffix(path, cursor), value_hash)
    [mpf.Branch { skip, neighbors }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_including(path, value_hash, next_cursor, steps)
      do_branch(path, cursor, next_cursor, root, neighbors)
    }
    [mpf.Fork { skip, neighbor }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_including(path, value_hash, next_cursor, steps)
      do_fork(path, cursor, next_cursor, root, neighbor)
    }
    [mpf.Leaf { skip, key, value }, ..steps] -> {
      let next_cursor = cursor + 1 + skip
      let root = do_including(path, value_hash, next_cursor, steps)
      let neighbor = mpf.Neighbor {
        prefix: suffix(key, next_cursor),
        nibble: nibble(key, next_cursor - 1),
        root: value,
      }
      do_fork(path, cursor, next_cursor, root, neighbor)
    }
  }
}

/// Total, fail-closed membership verification against a 32-byte value digest.
/// `root` is only compared with a computed digest, so a root of any other
/// length is refused without a separate check.
pub fn has_value_hash(
  root: ByteArray,
  key: ByteArray,
  value_hash: ByteArray,
  proof: mpf.Proof,
) -> Bool {
  let path = blake2b_256(key)
  if and {
    bytearray.length(value_hash) == digest_byte_count,
    membership_proof_is_well_formed(path, 0, proof),
  } {
    do_including(path, value_hash, 0, proof) == root
  } else {
    False
  }
}

/// The root the MPF library gives to the trie a Midgard root names.
///
/// Midgard commits `env.empty_merkle_tree_root = blake2b_256("")` for an empty
/// MPF, while the library reconstructs its empty trie as `merkling.null_hash`
/// (32 zero bytes). The sentinel is translated here before a reconstructed root
/// is compared with a Midgard-committed one.
pub fn library_root(root: ByteArray) -> ByteArray {
  if root == env.empty_merkle_tree_root {
    null_hash
  } else {
    root
  }
}

/// The Midgard root that names the trie a library root reconstructs: the exact
/// inverse of `library_root`.
///
/// Every root a proof hands back to be compared with a committed Midgard root
/// (a block's `utxos_root`, a validation machine's `current_ledger_root`) goes
/// through here, so an emptied ledger is always named by the one committed
/// sentinel. Without it, the last deletion leaves `null_hash`, a second name
/// for the empty ledger: an honest block that commits the sentinel would then
/// be convicted, and a block that commits `null_hash` would escape.
pub fn committed_root(root: ByteArray) -> ByteArray {
  if root == null_hash {
    env.empty_merkle_tree_root
  } else {
    root
  }
}

/// Total, fail-closed non-membership verification: the MPF `excluding` check
/// as a Boolean, where the library's `insert` would abort on a bad proof.
///
/// `root` is translated through `library_root` before the reconstructed root
/// is compared with it, so the empty proof proves non-membership for the
/// empty-trie sentinel. Callers pass the committed root as is.
///
/// The terminal Leaf check (`terminal_leaf_neighbor_is_canonical`) ties the
/// leaf's skip to the true divergence, which `insert_root` relies on. A Fork
/// reading of a present key's own leaf cannot match the authenticated root,
/// because leaf and branch node preimages are disjoint.
pub fn does_not_have(root: ByteArray, key: ByteArray, proof: mpf.Proof) -> Bool {
  let path = blake2b_256(key)
  if non_membership_proof_is_well_formed(path, 0, proof) {
    do_excluding(path, 0, proof) == library_root(root)
  } else {
    False
  }
}

/// Authenticate exact non-membership, including the Midgard empty sentinel,
/// then derive the canonical insertion successor. Both folds preserve the
/// shared prefix of a terminal fork when its skip is nonzero.
pub fn insert_root(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof: mpf.Proof,
) -> Option<ByteArray> {
  if does_not_have(root, key, proof) {
    Some(do_including(blake2b_256(key), blake2b_256(value), 0, proof))
  } else {
    None
  }
}

// ## Total paired-fold mutations

/// Authenticates exact non-membership and derives the insertion successor in
/// one traversal. This is the preferred atomic singleton-state transition at
/// the 64-step protocol ceiling.
pub fn insert_root_paired_fold(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof: mpf.Proof,
) -> Option<ByteArray> {
  let path = blake2b_256(key)
  when do_insert_pair_strict(path, blake2b_256(value), 0, proof) is {
    Some((predecessor, successor)) ->
      if predecessor == library_root(root) {
        Some(successor)
      } else {
        None
      }
    None -> None
  }
}

/// Authenticates membership at `old_value` and derives the exact update to
/// `new_value` in one traversal.
pub fn update_root_paired_fold(
  root: ByteArray,
  key: ByteArray,
  old_value: ByteArray,
  new_value: ByteArray,
  proof: mpf.Proof,
) -> Option<ByteArray> {
  let path = blake2b_256(key)
  when
    do_update_pair_strict(
      path,
      blake2b_256(old_value),
      blake2b_256(new_value),
      0,
      proof,
    )
  is {
    Some((predecessor, successor)) ->
      if predecessor == root {
        Some(successor)
      } else {
        None
      }
    None -> None
  }
}

/// Authenticates membership and derives the exact deletion successor in one
/// traversal. `opening` opens a lone neighbour group of a terminal `Branch`
/// (`terminal_branch_keeps_two_children`); it is empty when the proof needs
/// none.
pub fn delete_root_paired_fold(
  root: ByteArray,
  key: ByteArray,
  value: ByteArray,
  proof: mpf.Proof,
  opening: ByteArray,
) -> Option<ByteArray> {
  let path = blake2b_256(key)
  when do_delete_pair_strict(path, blake2b_256(value), 0, proof, opening) is {
    Some((predecessor, successor)) ->
      if predecessor == root {
        Some(successor)
      } else {
        None
      }
    None -> None
  }
}

pub fn proof_has_at_most_steps(proof: mpf.Proof, maximum: Int) -> Bool {
  list.length(proof) <= maximum
}
