use std::{
    collections::{HashMap, HashSet},
    hash::{BuildHasherDefault, Hasher},
};

/// Zero-cost identity hasher for keys that are already cryptographic
/// BLAKE2b-256 digests (`[u8; 32]`). Avoids running SipHash over 32 random bytes.
#[derive(Default)]
pub(crate) struct IdentityHashHasher(u64);

impl Hasher for IdentityHashHasher {
    #[inline]
    fn finish(&self) -> u64 {
        self.0
    }

    #[inline]
    fn write(&mut self, bytes: &[u8]) {
        if bytes.len() >= 8 {
            self.0 = u64::from_ne_bytes(bytes[..8].try_into().unwrap());
        } else {
            let mut buf = [0u8; 8];
            buf[..bytes.len()].copy_from_slice(bytes);
            self.0 = u64::from_ne_bytes(buf);
        }
    }

    #[inline]
    fn write_u32(&mut self, i: u32) {
        self.0 = (i as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    }

    #[inline]
    fn write_u64(&mut self, i: u64) {
        self.0 = i.wrapping_mul(0x9e37_79b9_7f4a_7c15);
    }

    #[inline]
    fn write_usize(&mut self, i: usize) {
        self.0 = (i as u64).wrapping_mul(0x9e37_79b9_7f4a_7c15);
    }
}

pub(crate) type FastHasher = BuildHasherDefault<IdentityHashHasher>;
pub(crate) type FastHashMap<K, V> = HashMap<K, V, FastHasher>;
pub(crate) type FastHashSet<K> = HashSet<K, FastHasher>;
