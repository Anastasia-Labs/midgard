use midgard/mpf_prefix_fixture as fixture
use midgard/mpf_proof_v1 as proof

// Deleting the fork vector's unit leaves a terminal fork with skip=1 and an
// empty neighbor prefix.
test deletion_preserves_terminal_fork_shared_prefix() {
  let v = fixture.fork()
  and {
    proof.has(v.before, v.key, v.value, v.proof),
    proof.delete_root_paired_fold(v.before, v.key, v.value, v.proof, #"") == Some(
      v.after,
    ),
  }
}

test insertion_reverses_compressed_fork_deletion() {
  let v = fixture.fork()
  and {
    proof.does_not_have(v.after, v.key, v.proof),
    proof.insert_root(v.after, v.key, v.value, v.proof) == Some(v.before),
    proof.insert_root_paired_fold(v.after, v.key, v.value, v.proof) == Some(
      v.before,
    ),
  }
}

test dropped_prefix_is_not_a_valid_predecessor() {
  let v = fixture.fork()
  let root = fixture.dropped_fork_prefix_root
  and {
    !proof.does_not_have(root, v.key, v.proof),
    proof.insert_root(root, v.key, v.value, v.proof) == None,
    proof.insert_root_paired_fold(root, v.key, v.value, v.proof) == None,
  }
}

test skipped_leaf_branch_uses_its_actual_neighbor_nibble() {
  let v = fixture.leaf()
  and {
    proof.delete_root_paired_fold(v.before, v.key, v.value, v.proof, #"") == Some(
      v.after,
    ),
    proof.does_not_have(v.after, v.key, v.proof),
    proof.insert_root(v.after, v.key, v.value, v.proof) == Some(v.before),
    proof.insert_root_paired_fold(v.after, v.key, v.value, v.proof) == Some(
      v.before,
    ),
  }
}
