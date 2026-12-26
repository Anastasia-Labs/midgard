use rayon::prelude::*;

use crate::{
    hashing::{branch_hash, branch_merkle, digest, leaf_hash_from_value_hash},
    Hash, ABSOLUTE_MAX_OPS, EMPTY_ROOT,
};

#[derive(Clone, Copy)]
struct PhasEntry {
    path_bytes: [u8; 32],
    value_hash: [u8; 32],
}

#[inline]
fn nibble_at(path: &[u8; 32], depth: usize) -> u8 {
    let byte = path[depth >> 1];
    if depth & 1 == 0 {
        byte >> 4
    } else {
        byte & 0x0f
    }
}

#[inline]
fn extract_nibbles(path: &[u8; 32], start: usize, end: usize) -> [u8; 64] {
    let mut out = [0u8; 64];
    for (i, d) in (start..end).enumerate() {
        out[i] = nibble_at(path, d);
    }
    out
}

/// Computes the exact first differing nibble index across all `entries`, starting
/// at `depth`, using a branchless XOR-OR scan. Returns `None` if all entries share
/// an identical 64-nibble path (duplicate key).
fn first_diff_nibble(entries: &[PhasEntry], depth: usize) -> Option<usize> {
    let first = &entries[0].path_bytes;
    let start_byte = depth >> 1;
    let mut diff_or = [0u8; 32];
    for entry in &entries[1..] {
        for b in start_byte..32 {
            diff_or[b] |= entry.path_bytes[b] ^ first[b];
        }
    }
    for (b, &byte) in diff_or.iter().enumerate().skip(start_byte) {
        if byte == 0 {
            continue;
        }
        let hi_depth = b * 2;
        if (byte & 0xf0) != 0 && hi_depth >= depth {
            return Some(hi_depth);
        }
        let lo_depth = b * 2 + 1;
        if (byte & 0x0f) != 0 && lo_depth >= depth {
            return Some(lo_depth);
        }
    }
    None
}

/// In-place 16-way radix partition of `entries` by the nibble at `split_depth`.
/// Returns `(starts, ends)` slice bounds for each nibble `0..16`.
fn partition_by_nibble(
    entries: &mut [PhasEntry],
    split_depth: usize,
) -> ([usize; 16], [usize; 16]) {
    let mut counts = [0usize; 16];
    for entry in entries.iter() {
        counts[nibble_at(&entry.path_bytes, split_depth) as usize] += 1;
    }
    let mut starts = [0usize; 16];
    let mut ends = [0usize; 16];
    let mut offset = 0usize;
    for i in 0..16 {
        starts[i] = offset;
        offset += counts[i];
        ends[i] = offset;
    }
    let mut cursors = starts;
    for bucket in 0..16 {
        while cursors[bucket] < ends[bucket] {
            let target = nibble_at(&entries[cursors[bucket]].path_bytes, split_depth) as usize;
            if target == bucket {
                cursors[bucket] += 1;
            } else {
                let dst = cursors[target];
                entries.swap(cursors[bucket], dst);
                cursors[target] += 1;
            }
        }
    }
    (starts, ends)
}

const PARALLEL_THRESHOLD: usize = 512;

fn build_subtree(entries: &mut [PhasEntry], depth: usize) -> Result<Option<Hash>, String> {
    match entries.len() {
        0 => Ok(None),
        1 => {
            let entry = &entries[0];
            let len = 64 - depth;
            let prefix = extract_nibbles(&entry.path_bytes, depth, 64);
            let hash = leaf_hash_from_value_hash(&prefix[..len], &entry.value_hash)?;
            Ok(Some(hash))
        }
        _ => {
            let Some(split_depth) = first_diff_nibble(entries, depth) else {
                return Err("Architecture F key already exists: duplicate PHAS key".to_owned());
            };
            let prefix_len = split_depth - depth;
            let prefix = extract_nibbles(&entries[0].path_bytes, depth, split_depth);
            let (starts, ends) = partition_by_nibble(entries, split_depth);

            let child_depth = split_depth + 1;
            let mut children = [None; 16];

            if entries.len() >= PARALLEL_THRESHOLD && depth <= 4 {
                // Split `entries` into disjoint mutable buckets and hash in parallel.
                let mut slices: Vec<(usize, &mut [PhasEntry])> = Vec::with_capacity(16);
                let mut rest = entries;
                let mut consumed = 0usize;
                for nibble in 0..16 {
                    let count = ends[nibble] - starts[nibble];
                    debug_assert_eq!(starts[nibble], consumed);
                    let (head, tail) = rest.split_at_mut(count);
                    rest = tail;
                    consumed += count;
                    if !head.is_empty() {
                        slices.push((nibble, head));
                    }
                }
                let results: Vec<(usize, Result<Option<Hash>, String>)> = slices
                    .into_par_iter()
                    .map(|(nibble, slice)| (nibble, build_subtree(slice, child_depth)))
                    .collect();
                for (nibble, res) in results {
                    children[nibble] = res?;
                }
            } else {
                for nibble in 0..16 {
                    let start = starts[nibble];
                    let end = ends[nibble];
                    if start < end {
                        children[nibble] = build_subtree(&mut entries[start..end], child_depth)?;
                    }
                }
            }

            let merkle = branch_merkle(&children);
            Ok(Some(branch_hash(&prefix[..prefix_len], &merkle)))
        }
    }
}

/// Builds the exact MPF PHAS root for `(key, value)` slices using Rayon
/// parallel hashing and zero-allocation bottom-up 16-way radix construction.
/// Rejects duplicate keys with an error matching `Arena::insert_at`.
pub fn build_phas_root(entries: &[(&[u8], &[u8])]) -> Result<Hash, String> {
    if entries.len() > ABSOLUTE_MAX_OPS {
        return Err(format!(
            "Architecture G scratch entry count {} exceeds cap {ABSOLUTE_MAX_OPS}",
            entries.len()
        ));
    }
    if entries.is_empty() {
        return Ok(EMPTY_ROOT);
    }

    let mut hashed: Vec<PhasEntry> = if entries.len() >= PARALLEL_THRESHOLD {
        entries
            .par_iter()
            .map(|(key, value)| PhasEntry {
                path_bytes: digest(&[key]),
                value_hash: digest(&[value]),
            })
            .collect()
    } else {
        entries
            .iter()
            .map(|(key, value)| PhasEntry {
                path_bytes: digest(&[key]),
                value_hash: digest(&[value]),
            })
            .collect()
    };

    Ok(build_subtree(&mut hashed, 0)?.unwrap_or(EMPTY_ROOT))
}

fn read_le_u32(payload: &[u8], cursor: &mut usize, label: &str) -> Result<u32, String> {
    let end = cursor
        .checked_add(4)
        .filter(|&end| end <= payload.len())
        .ok_or_else(|| format!("Architecture G BuildScratchRoot truncated {label}"))?;
    let value = u32::from_le_bytes(payload[*cursor..end].try_into().unwrap());
    *cursor = end;
    Ok(value)
}

fn read_slice<'a>(
    payload: &'a [u8],
    cursor: &mut usize,
    len: usize,
    label: &str,
) -> Result<&'a [u8], String> {
    let end = cursor
        .checked_add(len)
        .filter(|&end| end <= payload.len())
        .ok_or_else(|| format!("Architecture G BuildScratchRoot truncated {label}"))?;
    let slice = &payload[*cursor..end];
    *cursor = end;
    Ok(slice)
}

/// Wire-compatible parser + Rayon-parallel builder for `RpcKind::BuildScratchRoot`.
pub(crate) fn build_scratch_root_from_payload(payload: &[u8]) -> Result<Hash, String> {
    let mut cursor = 0usize;
    let count = read_le_u32(payload, &mut cursor, "entry count")? as usize;
    if count > ABSOLUTE_MAX_OPS {
        return Err(format!(
            "Architecture G scratch entry count {count} exceeds cap {ABSOLUTE_MAX_OPS}"
        ));
    }
    if count == 0 {
        if cursor != payload.len() {
            return Err("Architecture G BuildScratchRoot has trailing bytes".to_owned());
        }
        return Ok(EMPTY_ROOT);
    }
    let mut entries = Vec::with_capacity(count);
    for _ in 0..count {
        let key_len = read_le_u32(payload, &mut cursor, "key length")? as usize;
        let key = read_slice(payload, &mut cursor, key_len, "key")?;
        let val_len = read_le_u32(payload, &mut cursor, "value length")? as usize;
        let value = read_slice(payload, &mut cursor, val_len, "value")?;
        entries.push((key, value));
    }
    if cursor != payload.len() {
        return Err("Architecture G BuildScratchRoot has trailing bytes".to_owned());
    }
    build_phas_root(&entries)
}
