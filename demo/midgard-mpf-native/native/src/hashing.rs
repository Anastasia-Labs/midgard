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

pub(crate) fn branch_merkle(children: &[Option<Hash>; 16]) -> [Hash; 15] {
    let mut nodes = [[0u8; 32]; 31];
    for (index, child) in children.iter().enumerate() {
        nodes[15 + index] = child.unwrap_or(ZERO_HASH);
    }
    for index in (0..15).rev() {
        nodes[index] = digest(&[&nodes[index * 2 + 1], &nodes[index * 2 + 2]]);
    }
    nodes[..15].try_into().unwrap()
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
