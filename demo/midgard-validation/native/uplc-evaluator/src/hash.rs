use blake2b_simd::Params;

/// Exact `blake2b_256(encodeCbor(null))` (`blake2b_256(&[0xf6])`), matching
/// `EMPTY_NULL_ROOT` in `demo/midgard-core/src/codec/native-constants.ts`.
pub const EMPTY_NULL_ROOT: [u8; 32] = [
    0x01, 0xf4, 0xb7, 0x88, 0x59, 0x3d, 0x4f, 0x70, 0xde, 0x2a, 0x45, 0xc2, 0xe1, 0xe8, 0x70, 0x88,
    0xbf, 0xbd, 0xfa, 0x29, 0x57, 0x7a, 0xe1, 0xb6, 0x2a, 0xba, 0x60, 0xe0, 0x95, 0xe3, 0xab, 0x53,
];

#[inline]
pub fn blake2b_256(data: &[u8]) -> [u8; 32] {
    let hash = Params::new().hash_length(32).hash(data);
    let mut out = [0u8; 32];
    out.copy_from_slice(hash.as_bytes());
    out
}

#[inline]
pub fn blake2b_256_parts(parts: &[&[u8]]) -> [u8; 32] {
    let mut state = Params::new().hash_length(32).to_state();
    for part in parts {
        state.update(part);
    }
    let hash = state.finalize();
    let mut out = [0u8; 32];
    out.copy_from_slice(hash.as_bytes());
    out
}

#[inline]
pub fn blake2b_224(data: &[u8]) -> [u8; 28] {
    let hash = Params::new().hash_length(28).hash(data);
    let mut out = [0u8; 28];
    out.copy_from_slice(hash.as_bytes());
    out
}

#[inline]
pub fn blake2b_224_prefixed(prefix: u8, data: &[u8]) -> [u8; 28] {
    let mut state = Params::new().hash_length(28).to_state();
    state.update(&[prefix]);
    state.update(data);
    let hash = state.finalize();
    let mut out = [0u8; 28];
    out.copy_from_slice(hash.as_bytes());
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn blake2b_simd_matches_pallas_crypto() {
        use pallas_crypto::hash::Hasher;

        assert_eq!(EMPTY_NULL_ROOT, blake2b_256(&[0xf6]));
        for input in [
            &[][..],
            &[0x80][..],
            &[0xf6][..],
            b"midgard-v1-test-payload",
        ] {
            let expected_256 = Hasher::<256>::hash(input);
            assert_eq!(blake2b_256(input), *expected_256);
            assert_eq!(blake2b_256_parts(&[input]), *expected_256);

            let expected_224 = Hasher::<224>::hash(input);
            assert_eq!(blake2b_224(input), *expected_224);

            let mut prefixed = vec![0x03];
            prefixed.extend_from_slice(input);
            assert_eq!(
                blake2b_224_prefixed(0x03, input),
                *Hasher::<224>::hash(&prefixed)
            );
        }
    }
}
