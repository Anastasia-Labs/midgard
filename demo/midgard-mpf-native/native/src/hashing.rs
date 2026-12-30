use super::*;

pub(crate) fn digest(parts: &[&[u8]]) -> Hash {
    let mut hasher = Blake2bVar::new(32).expect("BLAKE2b-256 output size is valid");
    for part in parts {
        hasher.update(part);
    }
    let mut output = [0u8; 32];
    hasher
        .finalize_variable(&mut output)
        .expect("BLAKE2b-256 output buffer is valid");
    output
}

fn pack_nibbles_into(nibbles: &[u8], out: &mut [u8; 32]) -> Result<usize, String> {
    if nibbles.len() > 64 || nibbles.len() % 2 != 0 || nibbles.iter().any(|nibble| *nibble > 0x0f) {
        return Err("Architecture F leaf tail is not canonical nibbles".to_owned());
    }
    let len = nibbles.len() / 2;
    for (index, pair) in nibbles.chunks_exact(2).enumerate() {
        out[index] = (pair[0] << 4) | pair[1];
    }
    Ok(len)
}

pub(crate) fn leaf_hash_from_value_hash(prefix: &[u8], value_hash: &Hash) -> Result<Hash, String> {
    let mut head_buf = [0u8; 2];
    let mut tail_buf = [0u8; 32];
    let (head_len, tail_len) = if prefix.len() % 2 == 1 {
        head_buf[0] = 0x10;
        head_buf[1] = prefix[0];
        (2, pack_nibbles_into(&prefix[1..], &mut tail_buf)?)
    } else {
        head_buf[0] = 0xff;
        (1, pack_nibbles_into(prefix, &mut tail_buf)?)
    };
    Ok(digest(&[
        &head_buf[..head_len],
        &tail_buf[..tail_len],
        value_hash,
    ]))
}

pub(crate) fn leaf_hash(prefix: &[u8], value: &[u8]) -> Result<Hash, String> {
    let value_hash = digest(&[value]);
    leaf_hash_from_value_hash(prefix, &value_hash)
}

// Merkle nodes over 2, 4, 8 and 16 absent children.
const EMPTY_PAIR: Hash = [
    0x0e, 0xb9, 0x23, 0xb0, 0xcb, 0xd2, 0x4d, 0xf5, 0x44, 0x01, 0xd9, 0x98, 0x53, 0x1f, 0xee, 0xad,
    0x35, 0xa4, 0x7a, 0x99, 0xf4, 0xde, 0xed, 0x20, 0x5d, 0xe4, 0xaf, 0x81, 0x12, 0x0f, 0x97, 0x61,
];
const EMPTY_QUAD: Hash = [
    0x85, 0xc0, 0x9a, 0xf9, 0x29, 0x49, 0x2a, 0x87, 0x1e, 0x4f, 0xae, 0x32, 0xd9, 0xd5, 0xc3, 0x6e,
    0x35, 0x24, 0x71, 0xcd, 0x65, 0x9b, 0xcd, 0xb6, 0x1d, 0xe0, 0x8f, 0x17, 0x22, 0xac, 0xc3, 0xb1,
];
const EMPTY_HALF: Hash = [
    0xb2, 0x2d, 0xf1, 0xa1, 0x26, 0xb5, 0xba, 0x4e, 0x33, 0xc1, 0x6f, 0xd6, 0x15, 0x75, 0x07, 0x61,
    0x0e, 0x55, 0xff, 0xce, 0x20, 0xda, 0xe7, 0xac, 0x44, 0xca, 0xe1, 0x68, 0xa4, 0x63, 0x61, 0x2a,
];
const EMPTY_ROW: Hash = [
    0x20, 0x91, 0x55, 0xa2, 0x76, 0xca, 0x3c, 0x24, 0x17, 0xe3, 0x87, 0x69, 0x71, 0xdd, 0x58, 0x7d,
    0xd6, 0x4e, 0xd9, 0xfc, 0xb8, 0xef, 0x1f, 0xd6, 0xe7, 0x58, 0x9e, 0xf4, 0x25, 0x5c, 0x96, 0x7f,
];
pub(crate) const EMPTY_MERKLE: [Hash; 15] = [
    EMPTY_ROW, EMPTY_HALF, EMPTY_HALF, EMPTY_QUAD, EMPTY_QUAD, EMPTY_QUAD, EMPTY_QUAD, EMPTY_PAIR,
    EMPTY_PAIR, EMPTY_PAIR, EMPTY_PAIR, EMPTY_PAIR, EMPTY_PAIR, EMPTY_PAIR, EMPTY_PAIR,
];

pub(crate) fn branch_merkle(children: &[Option<Hash>; 16]) -> [Hash; 15] {
    let mut merkle = EMPTY_MERKLE;
    let mut present = 0;
    let hashes = std::array::from_fn(|index| {
        present |= u16::from(children[index].is_some()) << index;
        children[index].unwrap_or(ZERO_HASH)
    });
    update_branch_merkle(&mut merkle, &hashes, present);
    merkle
}

/// Rehashes only the merkle nodes above the `changed` children. An absent
/// child is `ZERO_HASH`.
pub(crate) fn update_branch_merkle(merkle: &mut [Hash; 15], children: &[Hash; 16], changed: u16) {
    // Bit `n` is node `n` of a heap rooted at 1, with the children at 16..32.
    let mut dirty = u32::from(changed) << 16;
    for index in (1..16).rev() {
        let left = index * 2;
        if dirty & (0b11 << left) == 0 {
            continue;
        }
        dirty |= 1 << index;
        merkle[index - 1] = if left >= 16 {
            digest(&[&children[left - 16], &children[left - 15]])
        } else {
            digest(&[&merkle[left - 1], &merkle[left]])
        };
    }
}

pub(crate) fn branch_hash(prefix: &[u8], merkle: &[Hash; 15]) -> Hash {
    digest(&[prefix, &merkle[0]])
}

pub(crate) fn path_nibbles(key: &[u8]) -> [u8; 64] {
    let hashed = digest(&[key]);
    let mut out = [0u8; 64];
    for (index, byte) in hashed.iter().enumerate() {
        out[index * 2] = byte >> 4;
        out[index * 2 + 1] = byte & 0x0f;
    }
    out
}

pub(crate) fn common_prefix_length(left: &[u8], right: &[u8]) -> usize {
    left.iter()
        .zip(right)
        .take_while(|(left, right)| left == right)
        .count()
}
