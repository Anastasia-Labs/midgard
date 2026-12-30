use std::collections::HashMap;

use blake2::{
    digest::{Update, VariableOutput},
    Blake2bVar,
};

mod fast_hash;
mod owner;
pub mod phas;
mod rpc;
pub mod storage;
pub mod witness;
mod working_tree;

pub use owner::{run_owner_rpc, run_owner_rpc_with_db};
pub use storage::inspect_db_root;

pub type Hash = [u8; 32];

const EVENT_STREAM_MAGIC: &[u8; 4] = b"MEGO";
const ABI_VERSION: u16 = 1;
pub const EMPTY_ROOT: Hash = [
    0x0e, 0x57, 0x51, 0xc0, 0x26, 0xe5, 0x43, 0xb2, 0xe8, 0xab, 0x2e, 0xb0, 0x60, 0x99, 0xda, 0xa1,
    0xd1, 0xe5, 0xdf, 0x47, 0x77, 0x8f, 0x77, 0x87, 0xfa, 0xab, 0x45, 0xcd, 0xf1, 0x2f, 0xe3, 0xa8,
];
const ZERO_HASH: Hash = [0; 32];
pub const ABSOLUTE_MAX_EVENTS: usize = 250_000;
pub const ABSOLUTE_MAX_OPS: usize = 1_000_000;
const ABSOLUTE_MAX_INPUT_BYTES: usize = 536_870_912;
pub const ABSOLUTE_MAX_ARENA_NODES: usize = 4_000_000;
const MAX_SAFE_TRIE_SIZE: u64 = 9_007_199_254_740_991;

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Node {
    Leaf {
        hash: Hash,
        prefix: Vec<u8>,
        key: Vec<u8>,
        value: Vec<u8>,
    },
    Branch {
        hash: Hash,
        prefix: Vec<u8>,
        // Boxed so that a leaf does not take the room of a branch.
        branch: Box<Branch>,
    },
}

/// What a branch commits to below its prefix.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Branch {
    size: u64,
    bitmap: u16,
    /// Only the present children, in nibble order.
    pub children: Box<[Hash]>,
    /// Kept so that an update rehashes one path, not 15 nodes.
    merkle: [Hash; 15],
}

impl Branch {
    fn new(children: &[Option<Hash>; 16], size: u64) -> Self {
        let bitmap = (0..16).fold(0, |bits, index| {
            bits | u16::from(children[index].is_some()) << index
        });
        Self::from_present(bitmap, children.iter().flatten().copied().collect(), size)
    }

    fn from_present(bitmap: u16, children: Box<[Hash]>, size: u64) -> Self {
        let mut branch = Self {
            size,
            bitmap,
            children,
            merkle: EMPTY_MERKLE,
        };
        let hashes = branch.child_hashes();
        update_branch_merkle(&mut branch.merkle, &hashes, bitmap);
        branch
    }

    /// `hashes` and `merkle` already agree.
    fn from_hashes(bitmap: u16, hashes: &[Hash; 16], size: u64, merkle: [Hash; 15]) -> Self {
        let mut children = Vec::with_capacity(bitmap.count_ones() as usize);
        children.extend(
            (0..16)
                .filter(|index| bitmap & (1 << index) != 0)
                .map(|index| hashes[index]),
        );
        Self {
            size,
            bitmap,
            children: children.into_boxed_slice(),
            merkle,
        }
    }

    fn read(reader: &mut Reader<'_>, bitmap: u16, size: u64) -> Result<Self, String> {
        let bytes = reader.take(bitmap.count_ones() as usize * 32)?;
        let (children, _) = bytes.as_chunks();
        Ok(Self::from_present(bitmap, children.into(), size))
    }

    fn child(&self, index: usize) -> Option<Hash> {
        let bit = 1u16 << index;
        (self.bitmap & bit != 0)
            .then(|| self.children[(self.bitmap & (bit - 1)).count_ones() as usize])
    }

    fn children_by_nibble(&self) -> [Option<Hash>; 16] {
        std::array::from_fn(|index| self.child(index))
    }

    /// One hash for each nibble, `ZERO_HASH` where the child is absent.
    fn child_hashes(&self) -> [Hash; 16] {
        let mut hashes = [ZERO_HASH; 16];
        let mut bits = self.bitmap;
        for child in &self.children {
            hashes[bits.trailing_zeros() as usize] = *child;
            bits &= bits - 1;
        }
        hashes
    }

    fn with_child(&self, index: usize, child: Option<Hash>, size: u64) -> Self {
        let mut hashes = self.child_hashes();
        hashes[index] = child.unwrap_or(ZERO_HASH);
        let bit = 1 << index;
        let bitmap = match child {
            Some(_) => self.bitmap | bit,
            None => self.bitmap & !bit,
        };
        let mut merkle = self.merkle;
        update_branch_merkle(&mut merkle, &hashes, bit);
        Self::from_hashes(bitmap, &hashes, size, merkle)
    }
}

impl Node {
    fn hash(&self) -> Hash {
        match self {
            Self::Leaf { hash, .. } | Self::Branch { hash, .. } => *hash,
        }
    }

    fn prefix(&self) -> &[u8] {
        match self {
            Self::Leaf { prefix, .. } | Self::Branch { prefix, .. } => prefix,
        }
    }
}

#[derive(Clone, Debug)]
enum Op {
    Insert { key: Vec<u8>, value: Vec<u8> },
    Delete { key: Vec<u8> },
}

struct Reader<'a> {
    bytes: &'a [u8],
    offset: usize,
}

impl<'a> Reader<'a> {
    fn new(bytes: &'a [u8]) -> Self {
        Self { bytes, offset: 0 }
    }

    fn remaining(&self) -> usize {
        self.bytes.len().saturating_sub(self.offset)
    }

    fn take(&mut self, length: usize) -> Result<&'a [u8], String> {
        let end = self
            .offset
            .checked_add(length)
            .ok_or_else(|| "Architecture F input offset overflow".to_owned())?;
        if end > self.bytes.len() {
            return Err("Architecture F input is truncated".to_owned());
        }
        let value = &self.bytes[self.offset..end];
        self.offset = end;
        Ok(value)
    }

    fn u8(&mut self) -> Result<u8, String> {
        Ok(self.take(1)?[0])
    }

    fn u16(&mut self) -> Result<u16, String> {
        Ok(u16::from_le_bytes(self.take(2)?.try_into().unwrap()))
    }

    fn u32(&mut self) -> Result<u32, String> {
        Ok(u32::from_le_bytes(self.take(4)?.try_into().unwrap()))
    }

    fn u64(&mut self) -> Result<u64, String> {
        Ok(u64::from_le_bytes(self.take(8)?.try_into().unwrap()))
    }

    fn hash(&mut self) -> Result<Hash, String> {
        Ok(self.take(32)?.try_into().unwrap())
    }
}

mod hashing;
use hashing::*;
mod arena;
use arena::*;
mod input;
use input::*;

fn hex(bytes: &[u8]) -> String {
    const DIGITS: &[u8; 16] = b"0123456789abcdef";
    let mut output = String::with_capacity(bytes.len() * 2);
    for byte in bytes {
        output.push(DIGITS[(byte >> 4) as usize] as char);
        output.push(DIGITS[(byte & 0x0f) as usize] as char);
    }
    output
}

#[cfg(test)]
mod tests;
