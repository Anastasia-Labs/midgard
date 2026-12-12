use crate::{
    arena::Arena,
    hashing::{digest, path_nibbles},
    Hash, Node, EMPTY_ROOT, ZERO_HASH,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum WitnessMode {
    Auto = 0,
    Membership = 1,
    NonMembership = 2,
}

impl TryFrom<u8> for WitnessMode {
    type Error = String;

    fn try_from(value: u8) -> Result<Self, String> {
        match value {
            0 => Ok(Self::Auto),
            1 => Ok(Self::Membership),
            2 => Ok(Self::NonMembership),
            _ => Err(format!("Unknown MPF witness mode {value}")),
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct WitnessResult {
    pub found: bool,
    pub value: Option<Vec<u8>>,
    pub proof_cbor: Vec<u8>,
}

enum ProofStep {
    Branch {
        skip: usize,
        neighbors: [Hash; 4],
    },
    Fork {
        skip: usize,
        nibble: u8,
        prefix: Vec<u8>,
        root: Hash,
    },
    Leaf {
        skip: usize,
        key_digest: Hash,
        value_digest: Hash,
    },
}

fn cbor_uint(out: &mut Vec<u8>, value: u64) {
    if value < 24 {
        out.push(value as u8);
    } else if value < 256 {
        out.push(24);
        out.push(value as u8);
    } else if value < 65536 {
        out.push(25);
        out.extend_from_slice(&(value as u16).to_be_bytes());
    } else if value < (1u64 << 32) {
        out.push(26);
        out.extend_from_slice(&(value as u32).to_be_bytes());
    } else {
        out.push(27);
        out.extend_from_slice(&value.to_be_bytes());
    }
}

fn cbor_tag(out: &mut Vec<u8>, tag: u64) {
    if tag < 24 {
        out.push((6 << 5) | (tag as u8));
    } else if tag < 256 {
        out.push((6 << 5) | 24);
        out.push(tag as u8);
    } else {
        out.push((6 << 5) | 25);
        out.extend_from_slice(&(tag as u16).to_be_bytes());
    }
}

fn cbor_bytes(out: &mut Vec<u8>, bytes: &[u8]) {
    let len = bytes.len() as u64;
    if len < 24 {
        out.push((2 << 5) | (len as u8));
    } else if len < 256 {
        out.push((2 << 5) | 24);
        out.push(len as u8);
    } else if len < 65536 {
        out.push((2 << 5) | 25);
        out.extend_from_slice(&(len as u16).to_be_bytes());
    } else {
        out.push((2 << 5) | 26);
        out.extend_from_slice(&(len as u32).to_be_bytes());
    }
    out.extend_from_slice(bytes);
}

fn encode_steps_cbor(steps: &[ProofStep]) -> Vec<u8> {
    let mut out = Vec::with_capacity(2 + steps.len() * 140);
    out.push(0x9f); // beginList()
    for step in steps {
        match step {
            ProofStep::Branch { skip, neighbors } => {
                cbor_tag(&mut out, 121);
                out.push(0x9f);
                cbor_uint(&mut out, *skip as u64);
                out.push(0x5f); // beginBytes()
                let mut first64 = [0u8; 64];
                first64[..32].copy_from_slice(&neighbors[0]);
                first64[32..].copy_from_slice(&neighbors[1]);
                cbor_bytes(&mut out, &first64);
                let mut second64 = [0u8; 64];
                second64[..32].copy_from_slice(&neighbors[2]);
                second64[32..].copy_from_slice(&neighbors[3]);
                cbor_bytes(&mut out, &second64);
                out.push(0xff); // end bytes
                out.push(0xff); // end constr list
            }
            ProofStep::Fork {
                skip,
                nibble,
                prefix,
                root,
            } => {
                cbor_tag(&mut out, 122);
                out.push(0x9f);
                cbor_uint(&mut out, *skip as u64);
                cbor_tag(&mut out, 121);
                out.push(0x9f);
                cbor_uint(&mut out, *nibble as u64);
                cbor_bytes(&mut out, prefix);
                cbor_bytes(&mut out, root);
                out.push(0xff); // end Neighbor list
                out.push(0xff); // end Fork list
            }
            ProofStep::Leaf {
                skip,
                key_digest,
                value_digest,
            } => {
                cbor_tag(&mut out, 123);
                out.push(0x9f);
                cbor_uint(&mut out, *skip as u64);
                cbor_bytes(&mut out, key_digest);
                cbor_bytes(&mut out, value_digest);
                out.push(0xff);
            }
        }
    }
    out.push(0xff); // end outer list
    out
}

/// Computes the 4-level sibling Merkle proof for child `me` in a 16-child
/// branch using its precomputed 15-node internal Merkle tree.
fn branch_merkle_proof(children: &[Option<Hash>; 16], merkle: &[Hash; 15], me: usize) -> [Hash; 4] {
    let lvl1 = if me < 8 { merkle[2] } else { merkle[1] };
    let lvl2 = merkle[((4 + (me >> 2)) ^ 1) - 1];
    let lvl3 = merkle[((8 + (me >> 1)) ^ 1) - 1];
    let lvl4 = children[me ^ 1].unwrap_or(ZERO_HASH);
    [lvl1, lvl2, lvl3, lvl4]
}

fn load_into_arena(
    arena: &mut Arena,
    hash: &Hash,
    load_node: &mut impl FnMut(&Hash) -> Result<Option<Node>, String>,
) -> Result<usize, String> {
    if let Some(&id) = arena.ids.get(hash) {
        return Ok(id);
    }
    let node = load_node(hash)?.ok_or_else(|| {
        format!(
            "LedgerNodeMissing: witness node {} not found",
            crate::hex(hash)
        )
    })?;
    arena.append(node)
}

fn build_steps_for_present(
    arena: &Arena,
    root_id: usize,
    path: &[u8; 64],
    load_node: &mut impl FnMut(&Hash) -> Result<Option<Node>, String>,
) -> Result<Vec<ProofStep>, String> {
    let mut steps = Vec::new();
    let mut current_id = root_id;
    let mut cursor = 0usize;
    loop {
        match &arena.nodes[current_id] {
            Node::Leaf { prefix, .. } => {
                if prefix.as_slice() != &path[cursor..] {
                    return Err("MPF witness internal error: leaf path mismatch".to_owned());
                }
                return Ok(steps);
            }
            Node::Branch {
                prefix,
                children,
                merkle,
                ..
            } => {
                if !path[cursor..].starts_with(prefix) {
                    return Err("MPF witness internal error: branch prefix mismatch".to_owned());
                }
                let skip = prefix.len();
                let next_cursor = cursor + skip;
                let me = path[next_cursor] as usize;
                let Some(child_hash) = children[me] else {
                    return Err("MPF witness internal error: missing target child".to_owned());
                };
                let mut non_empty_neighbors = 0usize;
                let mut only_neighbor: Option<(usize, Hash)> = None;
                for (index, slot) in children.iter().enumerate() {
                    if index == me {
                        continue;
                    }
                    if let Some(hash) = *slot {
                        non_empty_neighbors += 1;
                        only_neighbor = Some((index, hash));
                    }
                }
                if non_empty_neighbors == 1 {
                    let (other_nibble, other_hash) = only_neighbor.unwrap();
                    let other_node = if let Some(&id) = arena.ids.get(&other_hash) {
                        arena.nodes[id].clone()
                    } else {
                        load_node(&other_hash)?.ok_or_else(|| {
                            format!(
                                "LedgerNodeMissing: witness neighbor {} not found",
                                crate::hex(&other_hash)
                            )
                        })?
                    };
                    match other_node {
                        Node::Leaf { key, value, .. } => {
                            steps.push(ProofStep::Leaf {
                                skip,
                                key_digest: digest(&[&key]),
                                value_digest: digest(&[&value]),
                            });
                        }
                        Node::Branch {
                            prefix: other_prefix,
                            merkle: other_merkle,
                            ..
                        } => {
                            steps.push(ProofStep::Fork {
                                skip,
                                nibble: other_nibble as u8,
                                prefix: other_prefix,
                                root: other_merkle[0],
                            });
                        }
                    }
                } else {
                    steps.push(ProofStep::Branch {
                        skip,
                        neighbors: branch_merkle_proof(children, merkle, me),
                    });
                }
                current_id = arena.resolve(&child_hash)?;
                cursor = next_cursor + 1;
            }
        }
    }
}

/// Generates a canonical Aiken/Plutus CBOR MPF inclusion or non-inclusion proof
/// for `key` against `root` by loading only the single path (plus at most one
/// sibling per 2-child branch) through `load_node`.
pub fn prove_witness(
    root: Hash,
    key: &[u8],
    mode: WitnessMode,
    mut load_node: impl FnMut(&Hash) -> Result<Option<Node>, String>,
) -> Result<WitnessResult, String> {
    if root == EMPTY_ROOT {
        if mode == WitnessMode::Membership {
            return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
        }
        return Ok(WitnessResult {
            found: false,
            value: None,
            proof_cbor: encode_steps_cbor(&[]),
        });
    }

    let path = path_nibbles(key);
    let mut arena = Arena::new();
    let root_id = load_into_arena(&mut arena, &root, &mut load_node)?;
    arena.root = Some(root_id);

    // Descend along `path`, loading only nodes on the path into `arena`.
    let mut current_id = root_id;
    let mut cursor = 0usize;
    let mut found_value: Option<Vec<u8>> = None;
    loop {
        let next = match &arena.nodes[current_id] {
            Node::Leaf {
                prefix,
                key: node_key,
                value,
                ..
            } => {
                if node_key.as_slice() == key && prefix.as_slice() == &path[cursor..] {
                    found_value = Some(value.clone());
                }
                None
            }
            Node::Branch {
                prefix, children, ..
            } => {
                if !path[cursor..].starts_with(prefix) {
                    None
                } else {
                    let next_cursor = cursor + prefix.len();
                    if next_cursor >= path.len() {
                        None
                    } else {
                        let branch = path[next_cursor] as usize;
                        children[branch].map(|h| (h, next_cursor + 1))
                    }
                }
            }
        };
        match next {
            Some((child_hash, next_cursor)) => {
                current_id = load_into_arena(&mut arena, &child_hash, &mut load_node)?;
                cursor = next_cursor;
            }
            None => break,
        }
    }

    if let Some(value) = found_value {
        if mode == WitnessMode::NonMembership {
            return Err(format!(
                "Architecture F key already exists: {}",
                crate::hex(key)
            ));
        }
        let steps = build_steps_for_present(&arena, root_id, &path, &mut load_node)?;
        return Ok(WitnessResult {
            found: true,
            value: Some(value),
            proof_cbor: encode_steps_cbor(&steps),
        });
    }

    if mode == WitnessMode::Membership {
        return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
    }

    // Non-membership proof: insert dummy empty value into the tiny local arena
    // and walk the resulting trie (identical to Aiken MPF `Trie.prove(key, true)`).
    let inserted_root = arena.insert_at(Some(root_id), 0, &path, key, &[])?;
    let steps = build_steps_for_present(&arena, inserted_root, &path, &mut load_node)?;
    Ok(WitnessResult {
        found: false,
        value: None,
        proof_cbor: encode_steps_cbor(&steps),
    })
}
