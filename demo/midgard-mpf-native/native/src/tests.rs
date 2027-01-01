use super::*;

#[test]
fn canonical_empty_root_is_stable() {
    assert_eq!(hex(&digest(&[&[]])), hex(&EMPTY_ROOT));
}

#[test]
fn refuses_to_delete_an_absent_key() {
    let mut arena = Arena::new();
    let error = arena
        .apply_event(&[Op::Delete { key: vec![1; 32] }])
        .unwrap_err();
    assert!(error.contains("key is absent"));
}

#[test]
fn empty_event_keeps_the_root_and_a_reinsert_changes_it() {
    let key = vec![0x52; 32];
    let mut arena = Arena::new();
    let inserted = arena
        .apply_event(&[Op::Insert {
            key: key.clone(),
            value: vec![1],
        }])
        .unwrap();
    let unchanged = arena.apply_event(&[]).unwrap();
    let reinserted = arena
        .apply_event(&[
            Op::Delete { key: key.clone() },
            Op::Insert {
                key,
                value: vec![2],
            },
        ])
        .unwrap();
    assert_eq!(inserted, unchanged);
    assert_ne!(unchanged, reinserted);
}

fn rehash_every_merkle_node(children: &[Hash; 16]) -> [Hash; 15] {
    let mut nodes = [ZERO_HASH; 31];
    nodes[15..].copy_from_slice(children);
    for index in (0..15).rev() {
        nodes[index] = digest(&[&nodes[index * 2 + 1], &nodes[index * 2 + 2]]);
    }
    nodes[..15].try_into().unwrap()
}

#[test]
fn branch_merkle_matches_a_full_rehash_for_every_child_set() {
    let child = |index: usize, salt: u16| digest(&[&index.to_le_bytes(), &salt.to_le_bytes()]);
    for present in 0..=u16::MAX {
        let children: [Option<Hash>; 16] =
            std::array::from_fn(|i| (present & (1 << i) != 0).then(|| child(i, 0)));
        let hashes = children.map(|hash| hash.unwrap_or(ZERO_HASH));
        let merkle = branch_merkle(&children);
        assert_eq!(merkle, rehash_every_merkle_node(&hashes), "{present:#b}");

        // Replace, add and remove another set of children.
        let changed = present.rotate_left(5) ^ present.wrapping_mul(0x9e37);
        let removed = changed & present.rotate_left(3);
        let mut updated = hashes;
        for i in (0..16).filter(|i| changed & (1 << i) != 0) {
            updated[i] = if removed & (1 << i) != 0 {
                ZERO_HASH
            } else {
                child(i, present)
            };
        }
        let mut merkle = merkle;
        update_branch_merkle(&mut merkle, &updated, changed);
        assert_eq!(merkle, rehash_every_merkle_node(&updated), "{changed:#b}");
    }
}
