use crate::{
    hashing::{branch_hash, branch_merkle, leaf_hash, path_nibbles},
    Hash, Node, Reader, MAX_SAFE_TRIE_SIZE,
};

const KIND_LEAF: u8 = 1;
const KIND_BRANCH: u8 = 2;

pub(crate) fn read_last_written_epoch(bytes: &[u8]) -> Result<u64, String> {
    if bytes.len() < 8 {
        return Err("KV stored MPF node is truncated before epoch header".to_owned());
    }
    Ok(u64::from_le_bytes(bytes[0..8].try_into().unwrap()))
}

pub(crate) fn encode_stored_utxo(epoch: u64, value: &[u8]) -> Vec<u8> {
    let mut out = Vec::with_capacity(8 + value.len());
    out.extend_from_slice(&epoch.to_le_bytes());
    out.extend_from_slice(value);
    out
}

pub(crate) fn decode_stored_utxo(bytes: &[u8]) -> Result<(u64, &[u8]), String> {
    if bytes.len() < 8 {
        return Err("KV stored UTxO record is truncated before epoch header".to_owned());
    }
    let epoch = u64::from_le_bytes(bytes[0..8].try_into().unwrap());
    Ok((epoch, &bytes[8..]))
}

/// Fast-path inspection of a stored node record: returns `Ok(Some((epoch, key)))`
/// for leaves without decoding or hashing values, and `Ok(None)` for branches.
pub(crate) fn decode_leaf_epoch_and_key(bytes: &[u8]) -> Result<Option<(u64, Vec<u8>)>, String> {
    let mut reader = Reader::new(bytes);
    let epoch = reader.u64()?;
    let kind = reader.u8()?;
    if kind != KIND_LEAF {
        return Ok(None);
    }
    let prefix_len = reader.u8()? as usize;
    if prefix_len > 64 {
        return Err("KV stored MPF node prefix exceeds 64 nibbles".to_owned());
    }
    let _ = reader.take(prefix_len.div_ceil(2))?;
    let key_len = reader.u16()? as usize;
    let _value_len = reader.u32()?;
    let key = reader.take(key_len)?.to_vec();
    Ok(Some((epoch, key)))
}

fn pack_prefix_into(prefix: &[u8], out: &mut Vec<u8>) -> Result<(), String> {
    if prefix.len() > 64 {
        return Err("KV MPF node prefix exceeds 64 nibbles".to_owned());
    }
    out.push(prefix.len() as u8);
    let mut chunks = prefix.chunks_exact(2);
    for pair in &mut chunks {
        if pair[0] > 0x0f || pair[1] > 0x0f {
            return Err("KV MPF node prefix contains non-nibble".to_owned());
        }
        out.push((pair[0] << 4) | pair[1]);
    }
    if let Some(&last) = chunks.remainder().first() {
        if last > 0x0f {
            return Err("KV MPF node prefix contains non-nibble".to_owned());
        }
        out.push(last << 4);
    }
    Ok(())
}

fn unpack_prefix(reader: &mut Reader<'_>) -> Result<Vec<u8>, String> {
    let prefix_len = reader.u8()? as usize;
    if prefix_len > 64 {
        return Err("KV stored MPF node prefix exceeds 64 nibbles".to_owned());
    }
    let packed_len = prefix_len.div_ceil(2);
    let packed = reader.take(packed_len)?;
    let mut prefix = Vec::with_capacity(prefix_len);
    for (index, &byte) in packed.iter().enumerate() {
        prefix.push(byte >> 4);
        if index * 2 + 1 < prefix_len {
            prefix.push(byte & 0x0f);
        } else if (byte & 0x0f) != 0 {
            return Err("KV stored MPF node odd packed prefix has non-zero low nibble".to_owned());
        }
    }
    Ok(prefix)
}

/// Encodes a `Node` with its `last_written_epoch` header into canonical packed
/// binary storage bytes (no JSON, 2 nibbles per byte for prefix).
pub(crate) fn encode_stored_node(node: &Node, epoch: u64) -> Result<Vec<u8>, String> {
    let prefix = node.prefix();
    let packed_prefix_len = prefix.len().div_ceil(2);
    match node {
        Node::Leaf { key, value, .. } => {
            let key_len = u16::try_from(key.len())
                .map_err(|_| "KV MPF leaf key length exceeds u16".to_owned())?;
            let value_len = u32::try_from(value.len())
                .map_err(|_| "KV MPF leaf value length exceeds u32".to_owned())?;
            let mut out =
                Vec::with_capacity(8 + 2 + packed_prefix_len + 6 + key.len() + value.len());
            out.extend_from_slice(&epoch.to_le_bytes());
            out.push(KIND_LEAF);
            pack_prefix_into(prefix, &mut out)?;
            out.extend_from_slice(&key_len.to_le_bytes());
            out.extend_from_slice(&value_len.to_le_bytes());
            out.extend_from_slice(key);
            out.extend_from_slice(value);
            Ok(out)
        }
        Node::Branch { children, size, .. } => {
            let mut bitmap = 0u16;
            let mut count = 0usize;
            for (index, child) in children.iter().enumerate() {
                if child.is_some() {
                    bitmap |= 1 << index;
                    count += 1;
                }
            }
            if count < 2 || !(2..=MAX_SAFE_TRIE_SIZE).contains(size) {
                return Err("KV MPF branch has an invalid shape".to_owned());
            }
            let mut out = Vec::with_capacity(8 + 2 + packed_prefix_len + 10 + count * 32);
            out.extend_from_slice(&epoch.to_le_bytes());
            out.push(KIND_BRANCH);
            pack_prefix_into(prefix, &mut out)?;
            out.extend_from_slice(&size.to_le_bytes());
            out.extend_from_slice(&bitmap.to_le_bytes());
            for child in children.iter().flatten() {
                out.extend_from_slice(child);
            }
            Ok(out)
        }
    }
}

/// Decodes a canonical packed binary storage record and authenticates its
/// content hash against `hash`.
pub(crate) fn decode_stored_node(
    hash: Hash,
    bytes: &[u8],
    verify_hash: bool,
) -> Result<(u64, Node), String> {
    let mut reader = Reader::new(bytes);
    let epoch = reader.u64()?;
    let kind = reader.u8()?;
    let prefix = unpack_prefix(&mut reader)?;
    let node = match kind {
        KIND_LEAF => {
            let key_len = reader.u16()? as usize;
            let value_len = reader.u32()? as usize;
            let key = reader.take(key_len)?.to_vec();
            let value = reader.take(value_len)?.to_vec();
            if reader.remaining() != 0 {
                return Err("KV stored MPF leaf has trailing bytes".to_owned());
            }
            if verify_hash {
                let key_path = path_nibbles(&key);
                if !key_path.ends_with(&prefix) {
                    return Err("KV stored MPF leaf prefix does not match key path".to_owned());
                }
                if leaf_hash(&prefix, &value)? != hash {
                    return Err("KV stored MPF leaf content hash mismatch".to_owned());
                }
            }
            Node::Leaf {
                hash,
                prefix,
                key,
                value,
            }
        }
        KIND_BRANCH => {
            let size = reader.u64()?;
            let bitmap = reader.u16()?;
            if bitmap.count_ones() < 2 || !(2..=MAX_SAFE_TRIE_SIZE).contains(&size) {
                return Err("KV stored MPF branch has an invalid shape".to_owned());
            }
            let mut children = [None; 16];
            for (index, slot) in children.iter_mut().enumerate() {
                if bitmap & (1 << index) != 0 {
                    *slot = Some(reader.hash()?);
                }
            }
            if reader.remaining() != 0 {
                return Err("KV stored MPF branch has trailing bytes".to_owned());
            }
            let merkle = branch_merkle(&children);
            if verify_hash && branch_hash(&prefix, &merkle) != hash {
                return Err("KV stored MPF branch content hash mismatch".to_owned());
            }
            Node::Branch {
                hash,
                prefix,
                children,
                size,
                merkle,
            }
        }
        _ => return Err(format!("KV stored MPF node has unknown kind {kind}")),
    };
    Ok((epoch, node))
}

pub(crate) fn encode_epoch_key(epoch: u64) -> [u8; 8] {
    epoch.to_be_bytes()
}

pub(crate) fn decode_epoch_key(bytes: &[u8]) -> Result<u64, String> {
    if bytes.len() != 8 {
        return Err("KV epoch key length is invalid".to_owned());
    }
    Ok(u64::from_be_bytes(bytes.try_into().unwrap()))
}

pub(crate) fn encode_epoch_chunk_key(epoch: u64, chunk_idx: u32) -> [u8; 12] {
    let mut key = [0u8; 12];
    key[0..8].copy_from_slice(&epoch.to_be_bytes());
    key[8..12].copy_from_slice(&chunk_idx.to_be_bytes());
    key
}

pub(crate) fn encode_side_chunk_key(root: &Hash, chunk_idx: u32) -> [u8; 36] {
    let mut key = [0u8; 36];
    key[0..32].copy_from_slice(root);
    key[32..36].copy_from_slice(&chunk_idx.to_be_bytes());
    key
}

pub(crate) fn encode_hash_chunk(hashes: &[Hash]) -> Vec<u8> {
    let mut out = Vec::with_capacity(hashes.len() * 32);
    for hash in hashes {
        out.extend_from_slice(hash);
    }
    out
}

pub(crate) fn decode_hash_chunk(bytes: &[u8]) -> Result<Vec<Hash>, String> {
    if bytes.len() % 32 != 0 {
        return Err("KV hash chunk length is not a multiple of 32".to_owned());
    }
    let mut out = Vec::with_capacity(bytes.len() / 32);
    for chunk in bytes.chunks_exact(32) {
        out.push(chunk.try_into().unwrap());
    }
    Ok(out)
}
