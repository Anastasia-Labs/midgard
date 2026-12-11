use std::collections::HashSet;

use super::{codec::*, KvStore};
use crate::{
    arena::Arena,
    hashing::{branch_hash, digest, leaf_hash, path_nibbles},
    owner::NodeCache,
    phas::build_phas_root,
    witness::{prove_witness, WitnessMode},
    working_tree::WorkingTree,
    Hash, Node, Op, EMPTY_ROOT, ZERO_HASH,
};

struct TempDir(std::path::PathBuf);

impl TempDir {
    fn new(label: &str) -> Self {
        static COUNTER: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);
        let id = COUNTER.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        let pid = std::process::id();
        let path = std::env::temp_dir().join(format!("midgard-mpf-kv-{label}-{pid}-{id}"));
        let _ = std::fs::remove_dir_all(&path);
        std::fs::create_dir_all(&path).unwrap();
        Self(path)
    }

    fn path(&self) -> &std::path::Path {
        &self.0
    }
}

impl Drop for TempDir {
    fn drop(&mut self) {
        let _ = std::fs::remove_dir_all(&self.0);
    }
}

#[derive(Clone)]
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut v = self.0;
        v = (v ^ (v >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        v = (v ^ (v >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        v ^ (v >> 31)
    }

    fn below(&mut self, bound: usize) -> usize {
        (self.next() % bound as u64) as usize
    }
}

fn key_of(i: u64) -> Vec<u8> {
    let mut out = vec![0u8; 32];
    out[24..].copy_from_slice(&i.to_be_bytes());
    out
}

fn val_of(i: u64, ver: u64) -> Vec<u8> {
    let mut out = vec![0u8; 40];
    out[0..8].copy_from_slice(&i.to_le_bytes());
    out[8..16].copy_from_slice(&ver.to_le_bytes());
    out
}

fn apply_and_promote(
    kv: &mut KvStore,
    cache: &mut NodeCache,
    events: &[Vec<Op>],
) -> (Hash, Vec<Hash>, u64) {
    let base = kv.durable_root().unwrap_or(EMPTY_ROOT);
    let mut tree = WorkingTree::new(base);
    let (roots, _, _) = tree.apply_events_kv(events, cache, kv, false).unwrap();
    let candidate = roots.last().copied().unwrap_or(base);
    let (new_nodes, retired) = tree.extract_delta().unwrap();
    let stats = kv
        .promote_epoch(base, candidate, &new_nodes, &retired, 0)
        .unwrap();
    for node in new_nodes {
        cache.insert(node);
    }
    cache.trim();
    (candidate, roots, stats.epoch)
}

/// Verifies every node reachable from `root` is present and hash-authentic in `kv`.
fn assert_closure_intact(kv: &KvStore, root: Hash) -> HashSet<Hash> {
    let mut visited = HashSet::new();
    if root == EMPTY_ROOT {
        return visited;
    }
    let mut stack = vec![root];
    while let Some(hash) = stack.pop() {
        if !visited.insert(hash) {
            continue;
        }
        let node = kv.get_node(&hash).unwrap().unwrap_or_else(|| {
            panic!(
                "missing node {} under root {}",
                crate::hex(&hash),
                crate::hex(&root)
            )
        });
        assert_eq!(node.hash(), hash);
        if let Node::Branch { children, .. } = node {
            for child in children.iter().flatten() {
                stack.push(*child);
            }
        }
    }
    visited
}

/// Standalone Aiken CBOR MPF proof verifier matching `@aiken-lang/merkle-patricia-forestry`.
fn verify_cbor_proof(key: &[u8], value: Option<&[u8]>, proof_cbor: &[u8], including: bool) -> Hash {
    let path = path_nibbles(key);
    assert_eq!(proof_cbor[0], 0x9f);
    assert_eq!(*proof_cbor.last().unwrap(), 0xff);
    let mut pos = 1usize;

    fn read_uint(buf: &[u8], pos: &mut usize) -> u64 {
        let b = buf[*pos];
        *pos += 1;
        let addl = b & 0x1f;
        if addl < 24 {
            addl as u64
        } else if addl == 24 {
            let v = buf[*pos] as u64;
            *pos += 1;
            v
        } else if addl == 25 {
            let v = u16::from_be_bytes(buf[*pos..*pos + 2].try_into().unwrap()) as u64;
            *pos += 2;
            v
        } else {
            panic!("unexpected uint addl {addl}");
        }
    }

    fn read_bytes<'a>(buf: &'a [u8], pos: &mut usize) -> &'a [u8] {
        let b = buf[*pos];
        assert_eq!(b >> 5, 2);
        let len = read_uint(buf, pos) as usize;
        let slice = &buf[*pos..*pos + len];
        *pos += len;
        slice
    }

    enum Step {
        Branch {
            skip: usize,
            neighbors: [Hash; 4],
        },
        Fork {
            skip: usize,
            nibble: usize,
            prefix: Vec<u8>,
            root: Hash,
        },
        Leaf {
            skip: usize,
            key_digest: Hash,
            value_digest: Hash,
        },
    }

    let mut steps = Vec::new();
    while proof_cbor[pos] != 0xff {
        let tag_byte = proof_cbor[pos];
        assert_eq!(tag_byte >> 5, 6);
        let tag = read_uint(proof_cbor, &mut pos);
        assert_eq!(proof_cbor[pos], 0x9f);
        pos += 1;
        let skip = read_uint(proof_cbor, &mut pos) as usize;
        match tag {
            121 => {
                assert_eq!(proof_cbor[pos], 0x5f);
                pos += 1;
                let a = read_bytes(proof_cbor, &mut pos);
                let b = read_bytes(proof_cbor, &mut pos);
                assert_eq!(proof_cbor[pos], 0xff);
                pos += 1;
                assert_eq!(a.len(), 64);
                assert_eq!(b.len(), 64);
                let neighbors = [
                    a[0..32].try_into().unwrap(),
                    a[32..64].try_into().unwrap(),
                    b[0..32].try_into().unwrap(),
                    b[32..64].try_into().unwrap(),
                ];
                steps.push(Step::Branch { skip, neighbors });
            }
            122 => {
                let inner_tag = read_uint(proof_cbor, &mut pos);
                assert_eq!(inner_tag, 121);
                assert_eq!(proof_cbor[pos], 0x9f);
                pos += 1;
                let nibble = read_uint(proof_cbor, &mut pos) as usize;
                let prefix = read_bytes(proof_cbor, &mut pos).to_vec();
                let root: Hash = read_bytes(proof_cbor, &mut pos).try_into().unwrap();
                assert_eq!(proof_cbor[pos], 0xff);
                pos += 1;
                steps.push(Step::Fork {
                    skip,
                    nibble,
                    prefix,
                    root,
                });
            }
            123 => {
                let key_digest: Hash = read_bytes(proof_cbor, &mut pos).try_into().unwrap();
                let value_digest: Hash = read_bytes(proof_cbor, &mut pos).try_into().unwrap();
                steps.push(Step::Leaf {
                    skip,
                    key_digest,
                    value_digest,
                });
            }
            _ => panic!("unknown step tag {tag}"),
        }
        assert_eq!(proof_cbor[pos], 0xff);
        pos += 1;
    }
    assert_eq!(pos + 1, proof_cbor.len());

    if steps.is_empty() {
        return if including {
            leaf_hash(&path, value.unwrap()).unwrap()
        } else {
            EMPTY_ROOT
        };
    }

    fn fold_step(
        path: &[u8; 64],
        value: Option<&[u8]>,
        steps: &[Step],
        including: bool,
        cursor: usize,
        ix: usize,
    ) -> Option<Hash> {
        if ix >= steps.len() {
            return if including {
                Some(leaf_hash(&path[cursor..], value.unwrap()).unwrap())
            } else {
                None
            };
        }
        let step = &steps[ix];
        let is_last = ix + 1 == steps.len();
        let skip = match step {
            Step::Branch { skip, .. } | Step::Fork { skip, .. } | Step::Leaf { skip, .. } => *skip,
        };
        let next_cursor = cursor + 1 + skip;
        let me = fold_step(path, value, steps, including, next_cursor, ix + 1);
        let this_nibble = path[next_cursor - 1] as usize;
        let prefix = &path[cursor..next_cursor - 1];

        match step {
            Step::Branch { neighbors, .. } => {
                let [lvl1, lvl2, lvl3, lvl4] = *neighbors;
                let mut cur = me.unwrap_or(ZERO_HASH);
                let sibs = [lvl4, lvl3, lvl2, lvl1];
                for (level, sib) in sibs.iter().enumerate() {
                    cur = if ((this_nibble >> level) & 1) == 0 {
                        digest(&[&cur, sib])
                    } else {
                        digest(&[sib, &cur])
                    };
                }
                Some(digest(&[prefix, &cur]))
            }
            Step::Fork {
                nibble,
                prefix: n_prefix,
                root: n_root,
                ..
            } => {
                if !including && is_last {
                    let mut p = Vec::new();
                    p.extend_from_slice(&path[cursor..cursor + skip]);
                    p.push(*nibble as u8);
                    p.extend_from_slice(n_prefix);
                    return Some(digest(&[&p, n_root]));
                }
                let mut children = [None; 16];
                children[this_nibble] = me;
                children[*nibble] = Some(digest(&[n_prefix, n_root]));
                let m = crate::hashing::branch_merkle(&children);
                Some(branch_hash(prefix, &m))
            }
            Step::Leaf {
                key_digest,
                value_digest,
                ..
            } => {
                let mut n_path = [0u8; 64];
                for (i, b) in key_digest.iter().enumerate() {
                    n_path[i * 2] = b >> 4;
                    n_path[i * 2 + 1] = b & 0x0f;
                }
                let n_nibble = n_path[next_cursor - 1] as usize;
                if !including && is_last {
                    return Some(
                        crate::hashing::leaf_hash_from_value_hash(&n_path[cursor..], value_digest)
                            .unwrap(),
                    );
                }
                let mut children = [None; 16];
                children[this_nibble] = me;
                children[n_nibble] = Some(
                    crate::hashing::leaf_hash_from_value_hash(&n_path[next_cursor..], value_digest)
                        .unwrap(),
                );
                let m = crate::hashing::branch_merkle(&children);
                Some(branch_hash(prefix, &m))
            }
        }
    }

    fold_step(&path, value, &steps, including, 0, 0).unwrap_or(EMPTY_ROOT)
}

#[test]
fn packed_binary_node_codec_round_trips_odd_and_even_prefixes_and_rejects_tamper() {
    for prefix_len in [0usize, 1, 2, 15, 63, 64] {
        let key = key_of(prefix_len as u64 + 7);
        let full = path_nibbles(&key);
        let prefix = full[64 - prefix_len..].to_vec();
        let value = val_of(prefix_len as u64, 1);
        let hash = leaf_hash(&prefix, &value).unwrap();
        let leaf = Node::Leaf {
            hash,
            prefix,
            key,
            value,
        };
        let encoded = encode_stored_node(&leaf, 42).unwrap();
        assert_eq!(read_last_written_epoch(&encoded).unwrap(), 42);
        let (ep, decoded) = decode_stored_node(hash, &encoded, true).unwrap();
        assert_eq!(ep, 42);
        assert_eq!(decoded, leaf);

        let mut tampered = encoded.clone();
        *tampered.last_mut().unwrap() ^= 0x01;
        assert!(decode_stored_node(hash, &tampered, true).is_err());
    }
}

#[test]
fn rayon_phas_root_matches_reference_arena_across_sizes_and_rejects_duplicates() {
    let mut rng = Rng(12345);
    for count in [0usize, 1, 2, 17, 513, 4_000] {
        let pairs: Vec<(Vec<u8>, Vec<u8>)> = (0..count)
            .map(|i| (key_of(i as u64), val_of(rng.next(), i as u64)))
            .collect();
        let ops: Vec<Op> = pairs
            .iter()
            .map(|(k, v)| Op::Insert {
                key: k.clone(),
                value: v.clone(),
            })
            .collect();
        let mut arena = Arena::new();
        let expected = arena.apply_event(&ops).unwrap();
        let slices: Vec<(&[u8], &[u8])> = pairs
            .iter()
            .map(|(k, v)| (k.as_slice(), v.as_slice()))
            .collect();
        let actual = build_phas_root(&slices).unwrap();
        assert_eq!(actual, expected, "mismatch for count={count}");
    }

    let dup_k = key_of(99);
    let dup_v = val_of(1, 1);
    assert!(build_phas_root(&[(&dup_k, &dup_v), (&dup_k, &dup_v)]).is_err());
}

#[test]
fn working_tree_kv_matches_reference_arena_with_cold_reopen_and_small_cache() {
    let dir = TempDir::new("diff");
    let mut rng = Rng(999);
    let mut reference = Arena::new();
    let mut live: Vec<Vec<u8>> = Vec::new();
    let mut next_key = 0u64;

    {
        let mut kv = KvStore::open(dir.path(), 64 * 1024).unwrap();
        kv.ensure_durable_root(EMPTY_ROOT).unwrap();
        let mut cache = NodeCache::new(64 * 1024);

        for block in 0..20 {
            let mut events = Vec::new();
            let mut expected_roots = Vec::new();
            for _ in 0..15 {
                let mut ops = Vec::new();
                for _ in 0..4 {
                    if !live.is_empty() && rng.below(3) == 0 {
                        let idx = rng.below(live.len());
                        ops.push(Op::Delete {
                            key: live.swap_remove(idx),
                        });
                    } else {
                        let k = key_of(next_key);
                        next_key += 1;
                        live.push(k.clone());
                        ops.push(Op::Insert {
                            key: k,
                            value: val_of(next_key, block),
                        });
                    }
                }
                expected_roots.push(reference.apply_event(&ops).unwrap());
                events.push(ops);
            }
            let (cand, roots, _) = apply_and_promote(&mut kv, &mut cache, &events);
            assert_eq!(roots, expected_roots);
            assert_eq!(cand, *expected_roots.last().unwrap());
            assert!(cache.bytes() <= 64 * 1024);
        }
        kv.flush().unwrap();
    }

    // Reopen completely cold and apply another block + verify witnesses!
    let mut kv = KvStore::open(dir.path(), 64 * 1024).unwrap();
    let mut cache = NodeCache::new(64 * 1024);
    let cold_root = kv.durable_root().unwrap();
    assert_closure_intact(&kv, cold_root);

    // Check membership proofs for 50 live keys and non-membership proofs for 50 absent keys!
    for key in live.iter().take(50) {
        let w = prove_witness(cold_root, key, WitnessMode::Membership, |h| kv.get_node(h)).unwrap();
        assert!(w.found);
        let opened = verify_cbor_proof(key, w.value.as_deref(), &w.proof_cbor, true);
        assert_eq!(opened, cold_root);
    }
    for absent_idx in next_key..next_key + 50 {
        let key = key_of(absent_idx);
        let w = prove_witness(cold_root, &key, WitnessMode::NonMembership, |h| {
            kv.get_node(h)
        })
        .unwrap();
        assert!(!w.found);
        assert!(w.value.is_none());
        let opened = verify_cbor_proof(&key, None, &w.proof_cbor, false);
        assert_eq!(opened, cold_root);
    }

    // Also prove non-membership against EMPTY_ROOT.
    let empty_w = prove_witness(EMPTY_ROOT, &key_of(1), WitnessMode::NonMembership, |h| {
        kv.get_node(h)
    })
    .unwrap();
    assert_eq!(empty_w.proof_cbor, vec![0x9f, 0xff]);
    assert_eq!(
        verify_cbor_proof(&key_of(1), None, &empty_w.proof_cbor, false),
        EMPTY_ROOT
    );

    // Apply one more block on cold reopened store.
    let extra_ops = vec![vec![Op::Insert {
        key: key_of(next_key),
        value: val_of(next_key, 99),
    }]];
    let expected = reference.apply_event(&extra_ops[0]).unwrap();
    let (cand, _, _) = apply_and_promote(&mut kv, &mut cache, &extra_ops);
    assert_eq!(cand, expected);
}

#[test]
fn incremental_apply_rolls_back_failed_chunk_and_promotes_exact_delta() {
    let dir = TempDir::new("incremental");
    let mut kv = KvStore::open(dir.path(), 4 * 1024 * 1024).unwrap();
    kv.ensure_durable_root(EMPTY_ROOT).unwrap();
    let mut cache = NodeCache::new(4 * 1024 * 1024);

    let init_ops: Vec<Op> = (0..50)
        .map(|i| Op::Insert {
            key: key_of(i),
            value: val_of(i, 0),
        })
        .collect();
    let (base, _, _) = apply_and_promote(&mut kv, &mut cache, &[init_ops.clone()]);

    let mut reference = Arena::new();
    assert_eq!(reference.apply_event(&init_ops).unwrap(), base);

    let mut tree = WorkingTree::new(base);
    // Chunk 1 succeeds
    let c1 = vec![vec![
        Op::Delete { key: key_of(1) },
        Op::Insert {
            key: key_of(100),
            value: val_of(100, 1),
        },
    ]];
    let (r1, _, _) = tree.apply_events_kv(&c1, &mut cache, &kv, true).unwrap();
    let exp1 = reference.apply_event(&c1[0]).unwrap();
    assert_eq!(r1, vec![exp1]);

    // Chunk 2 fails on duplicate insert (after mutating key 2 first!) -> must roll back atomically!
    let bad = vec![
        vec![Op::Delete { key: key_of(2) }],
        vec![Op::Insert {
            key: key_of(100),
            value: val_of(100, 2),
        }],
    ];
    assert!(tree.apply_events_kv(&bad, &mut cache, &kv, true).is_err());
    assert_eq!(tree.current_root(), exp1);

    // Chunk 3 deletes key 2 (which was rolled back!) and inserts key 101 -> succeeds!
    let c3 = vec![vec![
        Op::Delete { key: key_of(2) },
        Op::Insert {
            key: key_of(101),
            value: val_of(101, 1),
        },
    ]];
    let (r3, _, _) = tree.apply_events_kv(&c3, &mut cache, &kv, true).unwrap();
    let exp3 = reference.apply_event(&c3[0]).unwrap();
    assert_eq!(r3, vec![exp3]);

    let (new_nodes, retired) = tree.extract_delta().unwrap();
    kv.promote_epoch(base, exp3, &new_nodes, &retired, 0)
        .unwrap();
    assert_closure_intact(&kv, exp3);
    assert_closure_intact(&kv, base);
}

#[test]
fn epoch_gc_protects_resurrected_content_addressed_nodes_and_reclaims_truly_dead_ones() {
    let dir = TempDir::new("resurrect");
    let mut kv = KvStore::open(dir.path(), 4 * 1024 * 1024).unwrap();
    kv.ensure_durable_root(EMPTY_ROOT).unwrap();
    let mut cache = NodeCache::new(4 * 1024 * 1024);

    // E1: Insert K0..K30 (K0 has value V0).
    let e1_ops: Vec<Op> = (0..30)
        .map(|i| Op::Insert {
            key: key_of(i),
            value: val_of(i, 1),
        })
        .collect();
    let (r1, _, ep1) = apply_and_promote(&mut kv, &mut cache, &[e1_ops]);

    // E2: Delete K0 and K1 (their leaves and ancestor branches are retired at E2!).
    let (r2, _, ep2) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![
            Op::Delete { key: key_of(0) },
            Op::Delete { key: key_of(1) },
        ]],
    );
    assert_ne!(r1, r2);

    // E3: Insert K100 (advances epoch).
    let (_, _, ep3) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: key_of(100),
            value: val_of(100, 1),
        }]],
    );

    // E4: Re-insert K0 with EXACT same value V0 -> resurrects K0's exact content-addressed leaf hash!
    let (r4, _, ep4) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: key_of(0),
            value: val_of(0, 1),
        }]],
    );

    // E5: Delete K100 and re-insert K1 with V1 -> resurrects the EXACT original R1 root hash!!
    let (r5, _, ep5) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![
            Op::Delete { key: key_of(100) },
            Op::Insert {
                key: key_of(1),
                value: val_of(1, 1),
            },
        ]],
    );
    assert_eq!(r5, r1, "resurrected exact root hash R1");

    // Prune everything before E4 (dropping E1, E2, E3 — including E2 where K0 and K1 were retired!).
    let prune1 = kv.prune_before_epoch(ep4).unwrap();
    assert!(
        prune1.skipped_resurrected > 0,
        "must detect and protect resurrected nodes"
    );
    assert!(
        prune1.deleted_nodes > 0,
        "must still reclaim dead nodes like K100"
    );
    assert!(!kv.has_root(&r2).unwrap());
    assert!(kv.has_root(&r1).unwrap(), "R1 is still retained via E5!");
    assert_closure_intact(&kv, r4);
    assert_closure_intact(&kv, r5);

    // Now delete K0 again at E6, advance to E7, and prune to E7 -> K0's leaf must finally be deleted!
    let (r6, _, ep6) =
        apply_and_promote(&mut kv, &mut cache, &[vec![Op::Delete { key: key_of(0) }]]);
    let _ = (ep1, ep2, ep3, ep5);
    let prune2 = kv.prune_before_epoch(ep6).unwrap();
    assert!(prune2.deleted_nodes > 0);
    let live_in_r6 = assert_closure_intact(&kv, r6);
    let all_stored = kv.list_all_node_hashes().unwrap();
    assert_eq!(
        all_stored, live_in_r6,
        "after pruning to tip E6, stored nodes must equal exactly R6's closure"
    );
}

#[test]
fn rollback_120_blocks_and_double_rewind_with_resurrection_preserves_all_live_nodes() {
    let dir = TempDir::new("rewind");
    let mut kv = KvStore::open(dir.path(), 4 * 1024 * 1024).unwrap();
    kv.ensure_durable_root(EMPTY_ROOT).unwrap();
    let mut cache = NodeCache::new(4 * 1024 * 1024);

    // Part A: 120 blocks forward, rewind to block 15, branch forward 10 blocks, prune!
    let mut roots = Vec::new();
    let mut epochs = Vec::new();
    for b in 0u64..120 {
        let mut ops = vec![Op::Insert {
            key: key_of(b),
            value: val_of(b, 1),
        }];
        if b >= 10 && b % 3 == 0 {
            ops.push(Op::Delete {
                key: key_of(b - 10),
            });
        }
        let (r, _, ep) = apply_and_promote(&mut kv, &mut cache, &[ops]);
        roots.push(r);
        epochs.push(ep);
    }

    // Rewind 105 blocks back to block 15!
    let target_root = roots[15];
    let target_ep = kv
        .rewind_to_root(target_root, Some(roots[119]), None)
        .unwrap();
    assert_eq!(target_ep, epochs[15]);
    assert_eq!(kv.durable_root(), Some(target_root));
    assert!(!kv.has_root(&roots[119]).unwrap());
    assert!(!kv.has_root(&roots[16]).unwrap());
    for &r in &roots[..=15] {
        assert!(kv.has_root(&r).unwrap());
        assert_closure_intact(&kv, r);
    }

    // Prune before target_ep -> reclaims all orphaned future nodes AND older < 15 nodes!
    let prune = kv.prune_before_epoch(target_ep).unwrap();
    assert!(prune.deleted_nodes > 50);
    let stored = kv.list_all_node_hashes().unwrap();
    let live = assert_closure_intact(&kv, target_root);
    assert_eq!(
        stored, live,
        "exact node closure after 105-block rewind + prune"
    );

    // Part B: Adversarial double-rewind with resurrection:
    // E_a: W live in R_a -> E_b: delete W -> E_c: resurrect W -> rewind to R_b -> rewind to R_a -> promote E_d -> prune!
    let w_key = key_of(9_999);
    let w_val = val_of(9_999, 7);
    let (r_a, _, ep_a) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: w_key.clone(),
            value: w_val.clone(),
        }]],
    );
    let (r_b, _, _ep_b) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Delete { key: w_key.clone() }]],
    );
    let (_r_c, _, _ep_c) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: w_key.clone(),
            value: w_val.clone(),
        }]],
    );

    // First rewind to R_b (while R_a is still retained!).
    kv.rewind_to_root(r_b, None, None).unwrap();
    assert_closure_intact(&kv, r_a);
    assert_closure_intact(&kv, r_b);

    // Second rewind all the way back to R_a (W is live again!).
    kv.rewind_to_root(r_a, None, None).unwrap();
    assert_closure_intact(&kv, r_a);

    // Promote a new block on top of R_a (untouched W) and prune past everything before it!
    let (r_d, _, ep_d) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: key_of(8_888),
            value: val_of(8_888, 1),
        }]],
    );
    let _ = ep_a;
    kv.prune_before_epoch(ep_d).unwrap();
    let live_d = assert_closure_intact(&kv, r_d);
    assert_eq!(kv.list_all_node_hashes().unwrap(), live_d);
    // Prove W is still present in R_d!
    let proof_w = prove_witness(r_d, &w_key, WitnessMode::Membership, |h| kv.get_node(h)).unwrap();
    assert!(proof_w.found);
    assert_eq!(proof_w.value.as_deref(), Some(w_val.as_slice()));
}

#[test]
fn retain_roots_handles_interior_holes_and_side_roots_with_exact_gc() {
    let dir = TempDir::new("retain-holes");
    let mut kv = KvStore::open(dir.path(), 4 * 1024 * 1024).unwrap();
    kv.ensure_durable_root(EMPTY_ROOT).unwrap();
    let mut cache = NodeCache::new(4 * 1024 * 1024);

    let (r1, _, _) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[(0..20)
            .map(|i| Op::Insert {
                key: key_of(i),
                value: val_of(i, 0),
            })
            .collect()],
    );
    let (r2, _, _) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![
            Op::Delete { key: key_of(5) },
            Op::Insert {
                key: key_of(5),
                value: val_of(5, 1),
            },
        ]],
    );
    let (r3, _, _) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![
            Op::Delete { key: key_of(5) },
            Op::Insert {
                key: key_of(5),
                value: val_of(5, 2),
            },
        ]],
    );
    let (r4, _, _) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![
            Op::Delete { key: key_of(5) },
            Op::Insert {
                key: key_of(5),
                value: val_of(5, 3),
            },
        ]],
    );

    // Keep R1, R3, R4 (drop interior hole R2!).
    let keep: HashSet<Hash> = [r1, r3, r4].into_iter().collect();
    let stats = kv.retain_roots(&keep).unwrap();
    assert!(stats.not_retained.is_empty());
    assert!(stats.deleted_nodes > 0);
    assert!(!kv.has_root(&r2).unwrap());

    let mut expected_live = HashSet::new();
    for r in [r1, r3, r4] {
        expected_live.extend(assert_closure_intact(&kv, r));
    }
    assert_eq!(kv.list_all_node_hashes().unwrap(), expected_live);

    // Now drop R1 and R3, keeping only R4!
    let keep_tip: HashSet<Hash> = [r4].into_iter().collect();
    kv.retain_roots(&keep_tip).unwrap();
    let live4 = assert_closure_intact(&kv, r4);
    assert_eq!(kv.list_all_node_hashes().unwrap(), live4);
}

#[test]
fn missing_cold_node_reports_unavailable_frontier_and_unaffected_block_applies() {
    let dir = TempDir::new("missing_node");
    let mut kv = KvStore::open(dir.path(), 4 * 1024 * 1024).unwrap();
    kv.ensure_durable_root(EMPTY_ROOT).unwrap();
    let mut cache = NodeCache::new(4 * 1024 * 1024);

    let init_ops: Vec<Op> = (0..64)
        .map(|i| Op::Insert {
            key: key_of(i),
            value: val_of(i, 1),
        })
        .collect();
    let (base, _, _) = apply_and_promote(&mut kv, &mut cache, &[init_ops]);

    // Find leaf hash of key_of(0), delete it from kv.nodes and evict from cache.
    let all = kv.list_all_node_hashes().unwrap();
    let lost_hash = all
        .into_iter()
        .find(|h| {
            matches!(
                kv.get_node(h).unwrap(),
                Some(Node::Leaf { ref key, .. }) if *key == key_of(0)
            )
        })
        .expect("leaf for key 0");
    kv.nodes.remove(lost_hash.as_slice()).unwrap();
    cache.remove(&lost_hash);

    let mut failing_tree = WorkingTree::new(base);
    let err = failing_tree
        .apply_events_kv(
            &[vec![Op::Delete { key: key_of(0) }]],
            &mut cache,
            &kv,
            false,
        )
        .unwrap_err();
    assert!(
        err.contains(&crate::hex(&lost_hash)),
        "expected missing hash in error, got: {err}"
    );
    assert_eq!(kv.durable_root(), Some(base));

    // Unaffected keys on different branches still apply and promote cleanly!
    let (next_root, _, _) = apply_and_promote(
        &mut kv,
        &mut cache,
        &[vec![Op::Insert {
            key: key_of(5000),
            value: val_of(5000, 1),
        }]],
    );
    assert_ne!(next_root, base);
}
