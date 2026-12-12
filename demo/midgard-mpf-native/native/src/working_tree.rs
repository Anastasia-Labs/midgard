use std::collections::BTreeSet;

use rayon::prelude::*;

use crate::{
    fast_hash::FastHashSet,
    hashing::{branch_hash, branch_merkle, common_prefix_length, digest, leaf_hash, path_nibbles},
    owner::NodeCache,
    storage::KvStore,
    Hash, Node, Op, ABSOLUTE_MAX_ARENA_NODES, EMPTY_ROOT, MAX_SAFE_TRIE_SIZE, ZERO_HASH,
};

const NO_SLOT: u32 = u32::MAX;
const PAR_SUBTREE_THRESHOLD: usize = 1_024;
const PAR_LEVEL2_THRESHOLD: usize = 16_384;

#[derive(Clone, Copy, Debug)]
enum RootRef {
    Slot(u32),
    Cold(Hash),
}

#[derive(Clone, Debug)]
struct WorkingLeaf {
    hash: Option<Hash>,
    prefix: Vec<u8>,
    key: Vec<u8>,
    value: Vec<u8>,
}

#[derive(Clone, Debug)]
struct WorkingBranch {
    hash: Option<Hash>,
    prefix: Vec<u8>,
    /// `NO_SLOT` means either absent (bit clear in `present_mask`) or cold (hash in `child_hashes[i]`).
    child_slots: [u32; 16],
    child_hashes: [Hash; 16],
    present_mask: u16,
    size: u64,
    merkle: [Hash; 15],
    dirty_mask: u16,
    merkle_valid: bool,
}

impl WorkingBranch {
    #[inline]
    fn child_ref(&self, b: usize) -> Option<RootRef> {
        if (self.present_mask & (1 << b)) == 0 {
            return None;
        }
        let s = self.child_slots[b];
        if s != NO_SLOT {
            Some(RootRef::Slot(s))
        } else {
            Some(RootRef::Cold(self.child_hashes[b]))
        }
    }

    #[inline]
    fn set_child_slot(&mut self, b: usize, slot_id: Option<u32>) {
        match slot_id {
            Some(id) => {
                self.present_mask |= 1 << b;
                self.child_slots[b] = id;
                self.child_hashes[b] = ZERO_HASH;
            }
            None => {
                self.present_mask &= !(1 << b);
                self.child_slots[b] = NO_SLOT;
                self.child_hashes[b] = ZERO_HASH;
            }
        }
        self.hash = None;
        self.dirty_mask |= 1 << b;
    }

    #[inline]
    fn option_child_hashes(&self) -> [Option<Hash>; 16] {
        let mut out = [None; 16];
        for i in 0..16 {
            if (self.present_mask & (1 << i)) != 0 {
                out[i] = Some(self.child_hashes[i]);
            }
        }
        out
    }
}

#[derive(Clone, Debug)]
enum WorkingNode {
    Leaf(WorkingLeaf),
    Branch(Box<WorkingBranch>),
}

impl WorkingNode {
    fn from_node(node: Node) -> Self {
        match node {
            Node::Leaf {
                hash,
                prefix,
                key,
                value,
            } => Self::Leaf(WorkingLeaf {
                hash: Some(hash),
                prefix,
                key,
                value,
            }),
            Node::Branch {
                hash,
                prefix,
                children,
                size,
                merkle,
            } => {
                let mut child_hashes = [ZERO_HASH; 16];
                let mut present_mask = 0u16;
                for (i, c) in children.iter().enumerate() {
                    if let Some(h) = c {
                        child_hashes[i] = *h;
                        present_mask |= 1 << i;
                    }
                }
                Self::Branch(Box::new(WorkingBranch {
                    hash: Some(hash),
                    prefix,
                    child_slots: [NO_SLOT; 16],
                    child_hashes,
                    present_mask,
                    size,
                    merkle,
                    dirty_mask: 0,
                    merkle_valid: true,
                }))
            }
        }
    }

    #[inline]
    fn hash(&self) -> Option<Hash> {
        match self {
            Self::Leaf(leaf) => leaf.hash,
            Self::Branch(branch) => branch.hash,
        }
    }

    #[inline]
    fn prefix(&self) -> &[u8] {
        match self {
            Self::Leaf(leaf) => &leaf.prefix,
            Self::Branch(branch) => &branch.prefix,
        }
    }

    fn to_node(&self) -> Result<Node, String> {
        match self {
            Self::Leaf(leaf) => {
                let hash = leaf
                    .hash
                    .ok_or_else(|| "WorkingTree leaf was not flushed before export".to_owned())?;
                Ok(Node::Leaf {
                    hash,
                    prefix: leaf.prefix.clone(),
                    key: leaf.key.clone(),
                    value: leaf.value.clone(),
                })
            }
            Self::Branch(branch) => {
                let hash = branch
                    .hash
                    .ok_or_else(|| "WorkingTree branch was not flushed before export".to_owned())?;
                Ok(Node::Branch {
                    hash,
                    prefix: branch.prefix.clone(),
                    children: branch.option_child_hashes(),
                    size: branch.size,
                    merkle: branch.merkle,
                })
            }
        }
    }

    fn into_node(self) -> Result<Node, String> {
        match self {
            Self::Leaf(leaf) => {
                let hash = leaf
                    .hash
                    .ok_or_else(|| "WorkingTree leaf was not flushed before export".to_owned())?;
                Ok(Node::Leaf {
                    hash,
                    prefix: leaf.prefix,
                    key: leaf.key,
                    value: leaf.value,
                })
            }
            Self::Branch(branch) => {
                let hash = branch
                    .hash
                    .ok_or_else(|| "WorkingTree branch was not flushed before export".to_owned())?;
                let children = branch.option_child_hashes();
                Ok(Node::Branch {
                    hash,
                    prefix: branch.prefix,
                    children,
                    size: branch.size,
                    merkle: branch.merkle,
                })
            }
        }
    }
}

#[derive(Clone, Debug)]
struct Slot {
    original_base_hash: Option<Hash>,
    node: WorkingNode,
}

struct UndoLog {
    saved_root: Option<RootRef>,
    saved_len: usize,
    saved_slots: Vec<(u32, Slot)>,
    recorded: FastHashSet<u32>,
}

impl UndoLog {
    fn new(root: Option<RootRef>, len: usize) -> Self {
        Self {
            saved_root: root,
            saved_len: len,
            saved_slots: Vec::new(),
            recorded: FastHashSet::default(),
        }
    }

    #[inline]
    fn record_before_write(&mut self, slot_id: u32, slots: &[Slot]) {
        if (slot_id as usize) < self.saved_len && self.recorded.insert(slot_id) {
            self.saved_slots
                .push((slot_id, slots[slot_id as usize].clone()));
        }
    }
}

/// Compact, cache-friendly `u32`-slot mutable working trie with:
/// - Boxed branches (leaves stay ~96 bytes inline, 17× less RAM than unboxed),
/// - Lock-free parallel 16/256-way subtree mutation + hashing for large batch events,
/// - Zero-allocation radix-partitioned cold node prefetch from `NodeCache` + `KvStore`,
/// - Per-event incremental 4-hash Merkle updates for multi-event streams,
/// - Atomic undo rollback for `apply_incremental`,
/// - Zero-clone `into_delta()` extraction for Epoch GC.
pub(crate) struct WorkingTree {
    slots: Vec<Slot>,
    root: Option<RootRef>,
    current_root_hash: Hash,
    /// Optional pre-extracted delta from a parallel batch run (avoids merging
    /// 256 subtrees back into one giant `slots` Vec when the generation will be
    /// promoted directly!).
    parallel_subtrees: Vec<WorkingTree>,
    /// Indices of `parallel_subtrees` attached to the top branch(es) if any.
    detached_children: Option<ParallelRootState>,
}

struct ParallelL1Branch {
    old_hash: Hash,
    new_hash: Hash,
    children: [Option<Hash>; 16],
    size: u64,
    merkle: [Hash; 15],
}

struct ParallelRootState {
    /// Nodes created at the top 1–2 stitch levels (not in `parallel_subtrees`).
    top_new_nodes: Vec<Node>,
    /// Base hashes at the top 1–2 stitch levels that were replaced/retired.
    top_retired_hashes: Vec<Hash>,
    /// Original base root hash before the parallel batch.
    old_root_hash: Hash,
    /// Post-batch root children hashes.
    root_children: [Option<Hash>; 16],
    /// Post-batch root subtree size.
    root_size: u64,
    /// Post-batch root merkle cache.
    root_merkle: [Hash; 15],
    /// Metadata for level-1 branches split into level-2 subtrees.
    l1_info: [Option<ParallelL1Branch>; 16],
    /// `(l0, l1)` coordinate for each entry in `parallel_subtrees`.
    subtree_coords: Vec<(usize, Option<usize>)>,
    /// Estimated generated bytes for diagnostics.
    generated_bytes: usize,
    /// Total generated slot count for diagnostics.
    generated_slots: usize,
}

impl WorkingTree {
    pub(crate) fn new(base_root: Hash) -> Self {
        Self {
            slots: Vec::new(),
            root: if base_root == EMPTY_ROOT {
                None
            } else {
                Some(RootRef::Cold(base_root))
            },
            current_root_hash: base_root,
            parallel_subtrees: Vec::new(),
            detached_children: None,
        }
    }

    fn new_subtree(root_ref: Option<RootRef>) -> Self {
        let h = match root_ref {
            Some(RootRef::Cold(h)) => h,
            _ => EMPTY_ROOT,
        };
        Self {
            slots: Vec::new(),
            root: root_ref,
            current_root_hash: h,
            parallel_subtrees: Vec::new(),
            detached_children: None,
        }
    }

    pub(crate) fn current_root(&self) -> Hash {
        self.current_root_hash
    }

    pub(crate) fn slot_count(&self) -> usize {
        if let Some(par) = &self.detached_children {
            return par.generated_slots;
        }
        self.slots.len()
    }

    pub(crate) fn estimated_generated_bytes(&self) -> usize {
        if let Some(par) = &self.detached_children {
            return par.generated_bytes;
        }
        let mut total = 0usize;
        for slot in &self.slots {
            if slot.original_base_hash.is_some() && slot.node.hash() == slot.original_base_hash {
                continue;
            }
            total += match &slot.node {
                WorkingNode::Leaf(leaf) => {
                    40 + leaf.prefix.len() + leaf.key.len() + leaf.value.len()
                }
                WorkingNode::Branch(branch) => {
                    44 + branch.prefix.len() + (branch.present_mask.count_ones() as usize) * 32
                }
            };
        }
        total
    }

    #[inline]
    fn alloc_slot(
        &mut self,
        original_base_hash: Option<Hash>,
        node: WorkingNode,
    ) -> Result<u32, String> {
        if self.slots.len() >= ABSOLUTE_MAX_ARENA_NODES {
            return Err("Architecture F arena node cap exceeded".to_owned());
        }
        let id = self.slots.len() as u32;
        self.slots.push(Slot {
            original_base_hash,
            node,
        });
        Ok(id)
    }

    /// Materializes a cold hash into a slot, reading lock-free from `&NodeCache`
    /// first and falling back to `&KvStore` (recording any newly fetched cold
    /// nodes in `fetched_cold` if provided).
    #[inline]
    fn materialize_ref_readonly(
        &mut self,
        child_ref: RootRef,
        cache: &NodeCache,
        kv: &KvStore,
        fetched_cold: &mut Vec<Node>,
    ) -> Result<u32, String> {
        match child_ref {
            RootRef::Slot(id) => Ok(id),
            RootRef::Cold(hash) => {
                let node = if let Some(cached) = cache.peek_node(&hash) {
                    cached
                } else {
                    let loaded = kv.get_node(&hash)?.ok_or_else(|| {
                        format!(
                            "Architecture F mutation crossed unavailable frontier {}",
                            crate::hex(&hash)
                        )
                    })?;
                    fetched_cold.push(loaded.clone());
                    loaded
                };
                self.alloc_slot(Some(hash), WorkingNode::from_node(node))
            }
        }
    }

    /// Membership in a persisted root. The fresh tree has no mutation slots,
    /// so the same frontier used to prepare an apply visits all candidate leaves.
    pub(crate) fn read_membership(
        root: Hash,
        keys: &[&[u8]],
        cache: &mut NodeCache,
        kv: &KvStore,
    ) -> Result<Vec<u8>, String> {
        let touched: Vec<_> = keys
            .par_iter()
            .map(|key| (path_nibbles(key), false))
            .collect();
        let mut held = vec![0; keys.len()];
        Self::new(root).walk_cold_nodes(&touched, cache, kv, |cursor, indices, key, prefix| {
            for &i in indices {
                if touched[i].0[cursor..] == *prefix {
                    if key != keys[i] {
                        return Err("KV stored MPF leaf key differs from its path".to_owned());
                    }
                    held[i] = 1;
                }
            }
            Ok(())
        })?;
        Ok(held)
    }

    /// Walk touched paths level by level, fetching missing nodes in parallel.
    /// The visitor receives original key indices for every reached cold leaf.
    fn walk_cold_nodes(
        &self,
        touched: &[([u8; 64], bool)],
        cache: &mut NodeCache,
        kv: &KvStore,
        mut visit_leaf: impl FnMut(usize, &[usize], &[u8], &[u8]) -> Result<(), String>,
    ) -> Result<(), String> {
        let Some(root_ref) = self.root else {
            return Ok(());
        };
        if touched.is_empty() {
            return Ok(());
        }
        let mut indices: Vec<usize> = (0..touched.len()).collect();
        let mut frontier: Vec<(RootRef, usize, usize, usize)> =
            vec![(root_ref, 0, 0, touched.len())];
        let mut next_frontier: Vec<(RootRef, usize, usize, usize)> = Vec::new();

        for _ in 0..66 {
            if frontier.is_empty() {
                break;
            }
            let mut missing = BTreeSet::new();
            for &(node_ref, _, _, _) in &frontier {
                if let RootRef::Cold(hash) = node_ref {
                    if !cache.contains_hash(&hash) {
                        missing.insert(hash);
                    }
                }
            }
            if !missing.is_empty() {
                let hashes: Vec<Hash> = missing.into_iter().collect();
                let fetched = kv.get_nodes_parallel(&hashes)?;
                cache.reserve_young(hashes.len());
                for (hash, opt) in hashes.into_iter().zip(fetched) {
                    let Some(node) = opt else {
                        return Err(format!(
                            "Architecture F mutation crossed unavailable frontier {}",
                            crate::hex(&hash)
                        ));
                    };
                    cache.insert(node);
                }
            }

            next_frontier.clear();
            let mut extra_collapse_fetch = BTreeSet::new();

            for &(node_ref, cursor, start, end) in &frontier {
                match node_ref {
                    RootRef::Slot(slot_id) => {
                        let WorkingNode::Branch(branch) = &self.slots[slot_id as usize].node else {
                            continue;
                        };
                        let prefix = &branch.prefix;
                        let next_cursor = cursor + prefix.len();
                        let (starts, ends) = partition_touched_slice(
                            &mut indices[start..end],
                            touched,
                            cursor,
                            prefix,
                            next_cursor,
                        );
                        for b in 0..16 {
                            if starts[b] < ends[b] {
                                if let Some(cref) = branch.child_ref(b) {
                                    next_frontier.push((
                                        cref,
                                        next_cursor + 1,
                                        start + starts[b],
                                        start + ends[b],
                                    ));
                                }
                            }
                        }
                    }
                    RootRef::Cold(hash) => {
                        let cached = cache.peek(&hash).ok_or_else(|| {
                            format!("Missing prefetched MPF node {}", crate::hex(&hash))
                        })?;
                        let Some(children) = cached.branch_children() else {
                            let key = cached.leaf_key().expect("a non-branch is a leaf");
                            visit_leaf(cursor, &indices[start..end], key, cached.prefix_slice())?;
                            continue;
                        };
                        let prefix = cached.prefix_slice();
                        let next_cursor = cursor + prefix.len();
                        let (starts, ends) = partition_touched_slice(
                            &mut indices[start..end],
                            touched,
                            cursor,
                            prefix,
                            next_cursor,
                        );
                        let mut any_delete = false;
                        let mut deletes_by_branch = [0u64; 16];
                        for b in 0..16 {
                            for &idx in &indices[start + starts[b]..start + ends[b]] {
                                if touched[idx].1 {
                                    deletes_by_branch[b] += 1;
                                    any_delete = true;
                                }
                            }
                        }
                        if any_delete {
                            let mut guaranteed = 0usize;
                            for (b, &dels) in deletes_by_branch.iter().enumerate() {
                                let Some(child_hash) = children[b] else {
                                    continue;
                                };
                                if dels == 0 {
                                    guaranteed += 1;
                                } else if cache
                                    .peek(&child_hash)
                                    .is_some_and(|n| n.subtree_size() > dels)
                                {
                                    guaranteed += 1;
                                }
                            }
                            if guaranteed < 2 {
                                for child_hash in children.iter().flatten() {
                                    if !cache.contains_hash(child_hash) {
                                        extra_collapse_fetch.insert(*child_hash);
                                    }
                                }
                            }
                        }
                        for b in 0..16 {
                            if starts[b] < ends[b] {
                                if let Some(child_hash) = children[b] {
                                    next_frontier.push((
                                        RootRef::Cold(child_hash),
                                        next_cursor + 1,
                                        start + starts[b],
                                        start + ends[b],
                                    ));
                                }
                            }
                        }
                    }
                }
            }

            if !extra_collapse_fetch.is_empty() {
                let hashes: Vec<Hash> = extra_collapse_fetch.into_iter().collect();
                let fetched = kv.get_nodes_parallel(&hashes)?;
                cache.reserve_young(hashes.len());
                for opt in fetched.into_iter().flatten() {
                    cache.insert(opt);
                }
            }

            std::mem::swap(&mut frontier, &mut next_frontier);
        }
        Ok(())
    }

    #[allow(clippy::too_many_arguments)]
    fn insert_at(
        &mut self,
        target: Option<RootRef>,
        cursor: usize,
        path: &[u8; 64],
        key: &[u8],
        value: &[u8],
        cache: &NodeCache,
        kv: &KvStore,
        fetched_cold: &mut Vec<Node>,
        undo: &mut Option<UndoLog>,
    ) -> Result<u32, String> {
        let Some(target_ref) = target else {
            return self.alloc_slot(
                None,
                WorkingNode::Leaf(WorkingLeaf {
                    hash: None,
                    prefix: path[cursor..].to_vec(),
                    key: key.to_vec(),
                    value: value.to_vec(),
                }),
            );
        };
        let slot_id = self.materialize_ref_readonly(target_ref, cache, kv, fetched_cold)?;

        enum Plan {
            LeafSplit {
                shared: usize,
                old_nibble: usize,
                new_nibble: usize,
            },
            BranchSplit {
                shared: usize,
                old_nibble: usize,
                new_nibble: usize,
                inserted_size: u64,
            },
            BranchDescend {
                path_index: usize,
                branch: usize,
                child_ref: Option<RootRef>,
                inserted_size: u64,
            },
        }

        let plan = match &self.slots[slot_id as usize].node {
            WorkingNode::Leaf(leaf) => {
                if leaf.key.as_slice() == key {
                    return Err(format!(
                        "Architecture F key already exists: {}",
                        crate::hex(key)
                    ));
                }
                let remaining = &path[cursor..];
                let shared = common_prefix_length(&leaf.prefix, remaining);
                if shared >= leaf.prefix.len()
                    || shared >= remaining.len()
                    || leaf.prefix[shared] == remaining[shared]
                {
                    return Err("Architecture F leaf split did not diverge".to_owned());
                }
                Plan::LeafSplit {
                    shared,
                    old_nibble: leaf.prefix[shared] as usize,
                    new_nibble: remaining[shared] as usize,
                }
            }
            WorkingNode::Branch(branch) => {
                let inserted_size = branch
                    .size
                    .checked_add(1)
                    .filter(|v| *v <= MAX_SAFE_TRIE_SIZE)
                    .ok_or_else(|| "Architecture F trie size overflow".to_owned())?;
                let remaining = &path[cursor..];
                let shared = common_prefix_length(&branch.prefix, remaining);
                if shared < branch.prefix.len() {
                    if shared >= remaining.len() || branch.prefix[shared] == remaining[shared] {
                        return Err("Architecture F branch split did not diverge".to_owned());
                    }
                    Plan::BranchSplit {
                        shared,
                        old_nibble: branch.prefix[shared] as usize,
                        new_nibble: remaining[shared] as usize,
                        inserted_size,
                    }
                } else {
                    let path_index = cursor + branch.prefix.len();
                    if path_index >= path.len() {
                        return Err("Architecture F path ended at a branch".to_owned());
                    }
                    let b = path[path_index] as usize;
                    Plan::BranchDescend {
                        path_index,
                        branch: b,
                        child_ref: branch.child_ref(b),
                        inserted_size,
                    }
                }
            }
        };

        match plan {
            Plan::LeafSplit {
                shared,
                old_nibble,
                new_nibble,
            } => {
                if let Some(u) = undo.as_mut() {
                    u.record_before_write(slot_id, &self.slots);
                }
                let (shared_prefix, old_tail, old_key, old_val) =
                    match &self.slots[slot_id as usize].node {
                        WorkingNode::Leaf(leaf) => (
                            leaf.prefix[..shared].to_vec(),
                            leaf.prefix[shared + 1..].to_vec(),
                            leaf.key.clone(),
                            leaf.value.clone(),
                        ),
                        _ => unreachable!(),
                    };
                let old_leaf = self.alloc_slot(
                    None,
                    WorkingNode::Leaf(WorkingLeaf {
                        hash: None,
                        prefix: old_tail,
                        key: old_key,
                        value: old_val,
                    }),
                )?;
                let new_leaf = self.alloc_slot(
                    None,
                    WorkingNode::Leaf(WorkingLeaf {
                        hash: None,
                        prefix: path[cursor + shared + 1..].to_vec(),
                        key: key.to_vec(),
                        value: value.to_vec(),
                    }),
                )?;
                let mut child_slots = [NO_SLOT; 16];
                child_slots[old_nibble] = old_leaf;
                child_slots[new_nibble] = new_leaf;
                let present_mask = (1u16 << old_nibble) | (1u16 << new_nibble);
                self.slots[slot_id as usize].node = WorkingNode::Branch(Box::new(WorkingBranch {
                    hash: None,
                    prefix: shared_prefix,
                    child_slots,
                    child_hashes: [ZERO_HASH; 16],
                    present_mask,
                    size: 2,
                    merkle: [ZERO_HASH; 15],
                    dirty_mask: 0,
                    merkle_valid: false,
                }));
                Ok(slot_id)
            }
            Plan::BranchSplit {
                shared,
                old_nibble,
                new_nibble,
                inserted_size,
            } => {
                if let Some(u) = undo.as_mut() {
                    u.record_before_write(slot_id, &self.slots);
                }
                let (shared_prefix, old_branch_node) = match &mut self.slots[slot_id as usize].node
                {
                    WorkingNode::Branch(branch) => {
                        let shared_prefix = branch.prefix[..shared].to_vec();
                        let old_tail = branch.prefix[shared + 1..].to_vec();
                        let moved = WorkingNode::Branch(Box::new(WorkingBranch {
                            hash: None,
                            prefix: old_tail,
                            child_slots: branch.child_slots,
                            child_hashes: branch.child_hashes,
                            present_mask: branch.present_mask,
                            size: branch.size,
                            merkle: branch.merkle,
                            dirty_mask: branch.dirty_mask,
                            merkle_valid: branch.merkle_valid,
                        }));
                        (shared_prefix, moved)
                    }
                    _ => unreachable!(),
                };
                let old_branch_slot = self.alloc_slot(None, old_branch_node)?;
                let new_leaf = self.alloc_slot(
                    None,
                    WorkingNode::Leaf(WorkingLeaf {
                        hash: None,
                        prefix: path[cursor + shared + 1..].to_vec(),
                        key: key.to_vec(),
                        value: value.to_vec(),
                    }),
                )?;
                let mut child_slots = [NO_SLOT; 16];
                child_slots[old_nibble] = old_branch_slot;
                child_slots[new_nibble] = new_leaf;
                let present_mask = (1u16 << old_nibble) | (1u16 << new_nibble);
                self.slots[slot_id as usize].node = WorkingNode::Branch(Box::new(WorkingBranch {
                    hash: None,
                    prefix: shared_prefix,
                    child_slots,
                    child_hashes: [ZERO_HASH; 16],
                    present_mask,
                    size: inserted_size,
                    merkle: [ZERO_HASH; 15],
                    dirty_mask: 0,
                    merkle_valid: false,
                }));
                Ok(slot_id)
            }
            Plan::BranchDescend {
                path_index,
                branch,
                child_ref,
                inserted_size,
            } => {
                let updated_child = self.insert_at(
                    child_ref,
                    path_index + 1,
                    path,
                    key,
                    value,
                    cache,
                    kv,
                    fetched_cold,
                    undo,
                )?;
                if let Some(u) = undo.as_mut() {
                    u.record_before_write(slot_id, &self.slots);
                }
                if let WorkingNode::Branch(b) = &mut self.slots[slot_id as usize].node {
                    b.set_child_slot(branch, Some(updated_child));
                    b.size = inserted_size;
                } else {
                    unreachable!();
                }
                Ok(slot_id)
            }
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn delete_at(
        &mut self,
        target_ref: RootRef,
        cursor: usize,
        path: &[u8; 64],
        key: &[u8],
        cache: &NodeCache,
        kv: &KvStore,
        fetched_cold: &mut Vec<Node>,
        undo: &mut Option<UndoLog>,
    ) -> Result<Option<u32>, String> {
        let slot_id = self.materialize_ref_readonly(target_ref, cache, kv, fetched_cold)?;
        let (path_index, branch, child_ref, size) = match &self.slots[slot_id as usize].node {
            WorkingNode::Leaf(leaf) => {
                if leaf.key.as_slice() != key || leaf.prefix.as_slice() != &path[cursor..] {
                    return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
                }
                return Ok(None);
            }
            WorkingNode::Branch(b) => {
                if !path[cursor..].starts_with(&b.prefix) {
                    return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
                }
                let path_index = cursor + b.prefix.len();
                if path_index >= path.len() {
                    return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
                }
                let br = path[path_index] as usize;
                let Some(cref) = b.child_ref(br) else {
                    return Err(format!("Architecture F key is absent: {}", crate::hex(key)));
                };
                (path_index, br, cref, b.size)
            }
        };

        let deleted_child = self.delete_at(
            child_ref,
            path_index + 1,
            path,
            key,
            cache,
            kv,
            fetched_cold,
            undo,
        )?;

        let (remaining_count, only) = match &self.slots[slot_id as usize].node {
            WorkingNode::Branch(b) => {
                let next_mask = if deleted_child.is_some() {
                    b.present_mask | (1 << branch)
                } else {
                    b.present_mask & !(1 << branch)
                };
                let count = next_mask.count_ones() as usize;
                let only = if count == 1 {
                    let only_index = next_mask.trailing_zeros() as usize;
                    let cref = if only_index == branch {
                        RootRef::Slot(deleted_child.unwrap())
                    } else {
                        b.child_ref(only_index).unwrap()
                    };
                    Some((only_index, cref))
                } else {
                    None
                };
                (count, only)
            }
            _ => unreachable!(),
        };

        match remaining_count {
            0 => Ok(None),
            1 => {
                let (only_index, only_ref) = only.unwrap();
                let only_slot = self.materialize_ref_readonly(only_ref, cache, kv, fetched_cold)?;
                if let Some(u) = undo.as_mut() {
                    u.record_before_write(slot_id, &self.slots);
                    u.record_before_write(only_slot, &self.slots);
                }
                let parent_prefix = self.slots[slot_id as usize].node.prefix();
                let child_prefix = self.slots[only_slot as usize].node.prefix();
                let mut collapsed_prefix =
                    Vec::with_capacity(parent_prefix.len() + 1 + child_prefix.len());
                collapsed_prefix.extend_from_slice(parent_prefix);
                collapsed_prefix.push(only_index as u8);
                collapsed_prefix.extend_from_slice(child_prefix);

                match &mut self.slots[only_slot as usize].node {
                    WorkingNode::Leaf(leaf) => {
                        leaf.prefix = collapsed_prefix;
                        leaf.hash = None;
                    }
                    WorkingNode::Branch(b) => {
                        b.prefix = collapsed_prefix;
                        b.hash = None;
                    }
                }
                Ok(Some(only_slot))
            }
            _ => {
                if let Some(u) = undo.as_mut() {
                    u.record_before_write(slot_id, &self.slots);
                }
                if let WorkingNode::Branch(b) = &mut self.slots[slot_id as usize].node {
                    b.set_child_slot(branch, deleted_child);
                    b.size = size - 1;
                } else {
                    unreachable!();
                }
                Ok(Some(slot_id))
            }
        }
    }

    fn flush_slot_recursive(&mut self, slot_id: u32) -> Result<Hash, String> {
        if let Some(h) = self.slots[slot_id as usize].node.hash() {
            return Ok(h);
        }
        if let WorkingNode::Branch(branch) = &self.slots[slot_id as usize].node {
            let mut mask = if branch.merkle_valid {
                branch.dirty_mask & branch.present_mask
            } else {
                branch.present_mask
            };
            let mut dirty_children = [NO_SLOT; 16];
            let mut dirty_count = 0usize;
            while mask != 0 {
                let b = mask.trailing_zeros() as usize;
                mask &= mask - 1;
                let cid = branch.child_slots[b];
                if cid != NO_SLOT && self.slots[cid as usize].node.hash().is_none() {
                    dirty_children[dirty_count] = cid;
                    dirty_count += 1;
                }
            }
            for &cid in &dirty_children[..dirty_count] {
                self.flush_slot_recursive(cid)?;
            }
        }
        self.flush_one_slot_seq(slot_id)?;
        Ok(self.slots[slot_id as usize].node.hash().unwrap())
    }

    fn flush_root(&mut self, use_parallel: bool) -> Result<Hash, String> {
        let Some(root_ref) = self.root else {
            self.current_root_hash = EMPTY_ROOT;
            return Ok(EMPTY_ROOT);
        };
        let root_slot = match root_ref {
            RootRef::Cold(hash) => {
                self.current_root_hash = hash;
                return Ok(hash);
            }
            RootRef::Slot(id) => id,
        };
        if let Some(h) = self.slots[root_slot as usize].node.hash() {
            self.current_root_hash = h;
            return Ok(h);
        }

        if !use_parallel {
            let h = self.flush_slot_recursive(root_slot)?;
            self.current_root_hash = h;
            return Ok(h);
        }

        let mut levels: Vec<Vec<u32>> = vec![vec![root_slot]];
        let mut d = 0usize;
        while d < levels.len() {
            let mut next_level = Vec::new();
            for &slot_id in &levels[d] {
                if let WorkingNode::Branch(branch) = &self.slots[slot_id as usize].node {
                    let mut mask = branch.present_mask;
                    while mask != 0 {
                        let b = mask.trailing_zeros() as usize;
                        mask &= mask - 1;
                        let cid = branch.child_slots[b];
                        if cid != NO_SLOT && self.slots[cid as usize].node.hash().is_none() {
                            next_level.push(cid);
                        }
                    }
                }
            }
            if !next_level.is_empty() {
                levels.push(next_level);
            }
            d += 1;
        }

        const PAR_LEVEL_THRESHOLD: usize = 64;

        for level in levels.into_iter().rev() {
            if level.len() < PAR_LEVEL_THRESHOLD {
                for slot_id in level {
                    self.flush_one_slot_seq(slot_id)?;
                }
            } else {
                for &slot_id in &level {
                    self.refresh_branch_child_hashes(slot_id);
                }
                let slots_ref = &self.slots;
                let computed: Vec<(u32, Hash, Option<[Hash; 15]>)> = level
                    .par_iter()
                    .map(|&slot_id| {
                        let (hash, merkle) = compute_node_hash(&slots_ref[slot_id as usize].node)?;
                        Ok((slot_id, hash, merkle))
                    })
                    .collect::<Result<Vec<_>, String>>()?;
                for (slot_id, hash, merkle) in computed {
                    match &mut self.slots[slot_id as usize].node {
                        WorkingNode::Leaf(leaf) => leaf.hash = Some(hash),
                        WorkingNode::Branch(branch) => {
                            if let Some(m) = merkle {
                                branch.merkle = m;
                            }
                            branch.merkle_valid = true;
                            branch.dirty_mask = 0;
                            branch.hash = Some(hash);
                        }
                    }
                }
            }
        }

        let final_hash = self.slots[root_slot as usize].node.hash().unwrap();
        self.current_root_hash = final_hash;
        Ok(final_hash)
    }

    #[inline]
    fn refresh_branch_child_hashes(&mut self, slot_id: u32) {
        let updates: Option<[Hash; 16]> = match &self.slots[slot_id as usize].node {
            WorkingNode::Leaf(_) => None,
            WorkingNode::Branch(branch) => {
                let mut hashes = branch.child_hashes;
                let mut mask = if branch.merkle_valid {
                    branch.dirty_mask & branch.present_mask
                } else {
                    branch.present_mask
                };
                while mask != 0 {
                    let i = mask.trailing_zeros() as usize;
                    mask &= mask - 1;
                    let cid = branch.child_slots[i];
                    if cid != NO_SLOT {
                        hashes[i] = self.slots[cid as usize].node.hash().unwrap();
                    }
                }
                Some(hashes)
            }
        };
        if let Some(hashes) = updates {
            if let WorkingNode::Branch(branch) = &mut self.slots[slot_id as usize].node {
                branch.child_hashes = hashes;
            }
        }
    }

    #[inline]
    fn flush_one_slot_seq(&mut self, slot_id: u32) -> Result<(), String> {
        self.refresh_branch_child_hashes(slot_id);
        let (hash, merkle) = compute_node_hash(&self.slots[slot_id as usize].node)?;
        match &mut self.slots[slot_id as usize].node {
            WorkingNode::Leaf(leaf) => leaf.hash = Some(hash),
            WorkingNode::Branch(branch) => {
                if let Some(m) = merkle {
                    branch.merkle = m;
                }
                branch.merkle_valid = true;
                branch.dirty_mask = 0;
                branch.hash = Some(hash);
            }
        }
        Ok(())
    }

    fn root_subtree_size(&self, cache: &NodeCache, kv: &KvStore) -> Result<u64, String> {
        let Some(root_ref) = self.root else {
            return Ok(0);
        };
        match root_ref {
            RootRef::Slot(id) => Ok(match &self.slots[id as usize].node {
                WorkingNode::Leaf(_) => 1,
                WorkingNode::Branch(b) => b.size,
            }),
            RootRef::Cold(h) => {
                if let Some(c) = cache.peek(&h) {
                    return Ok(c.subtree_size());
                }
                let node = kv
                    .get_node(&h)?
                    .ok_or_else(|| format!("missing cold subtree {}", crate::hex(&h)))?;
                Ok(match node {
                    Node::Leaf { .. } => 1,
                    Node::Branch { size, .. } => size,
                })
            }
        }
    }

    /// Disjoint children of a zero-prefix root can advance independently.
    /// Keep the child hash at each event boundary so stitching also produces
    /// every intermediate root used by the transition trace.
    fn try_apply_parallel(
        &mut self,
        ops: &[&Op],
        events: &[Vec<Op>],
        paths: &[[u8; 64]],
        cache: &mut NodeCache,
        kv: &KvStore,
    ) -> Result<Option<Vec<Hash>>, String> {
        let Some(RootRef::Cold(root_hash)) = self.root else {
            return Ok(None);
        };
        let root_node = if let Some(n) = cache.peek_node(&root_hash) {
            n
        } else if let Some(n) = kv.get_node(&root_hash)? {
            cache.insert(n.clone());
            n
        } else {
            return Ok(None);
        };
        let Node::Branch {
            prefix: root_prefix,
            children: root_children,
            ..
        } = root_node
        else {
            return Ok(None);
        };
        if !root_prefix.is_empty() {
            return Ok(None);
        }

        // Partition ops by top nibble `path[0]` preserving exact relative order inside each bucket.
        let mut buckets: [Vec<usize>; 16] = std::array::from_fn(|_| Vec::new());
        for (idx, path) in paths.iter().enumerate() {
            buckets[path[0] as usize].push(idx);
        }
        let non_empty_buckets = buckets.iter().filter(|b| !b.is_empty()).count();
        if non_empty_buckets < 2 {
            return Ok(None);
        }

        // Determine if we can split 2 levels deep (up to 256 independent tasks!).
        // A second split only pays for a single final root. For traces we
        // stitch 16 child histories in parallel over event indices.
        let use_level2 = events.len() == 1 && ops.len() >= PAR_LEVEL2_THRESHOLD;
        let event_indices: Vec<usize> = if events.len() > 1 {
            events
                .iter()
                .enumerate()
                .flat_map(|(index, event)| std::iter::repeat_n(index, event.len()))
                .collect()
        } else {
            Vec::new()
        };

        // Preload any level-1 branch nodes into `cache` when using level-2 parallelism.
        let mut l1_branches: [Option<(Hash, [Option<Hash>; 16])>; 16] = [None; 16];
        if use_level2 {
            let mut l1_missing = Vec::new();
            for (b, child_opt) in root_children.iter().enumerate() {
                if buckets[b].len() >= 512 {
                    if let Some(ch) = *child_opt {
                        if !cache.contains_hash(&ch) {
                            l1_missing.push(ch);
                        }
                    }
                }
            }
            if !l1_missing.is_empty() {
                for node in kv.get_nodes_parallel(&l1_missing)?.into_iter().flatten() {
                    cache.insert(node);
                }
            }
            for (b, child_opt) in root_children.iter().enumerate() {
                if buckets[b].len() >= 512 {
                    if let Some(ch) = *child_opt {
                        if let Some(cached) = cache.peek(&ch) {
                            if cached.prefix_slice().is_empty() {
                                if let Some(grand) = cached.branch_children() {
                                    l1_branches[b] = Some((ch, grand));
                                }
                            }
                        }
                    }
                }
            }
        }

        // Build independent subtree work units: `(top_nibble, opt_l1_nibble, base_ref, cursor, op_indices)`.
        struct SubTask {
            l0: usize,
            l1: Option<usize>,
            base_ref: Option<RootRef>,
            cursor: usize,
            op_indices: Vec<usize>,
        }
        let mut tasks: Vec<SubTask> = Vec::with_capacity(if use_level2 { 256 } else { 16 });
        for l0 in 0..16 {
            if buckets[l0].is_empty() {
                continue;
            }
            if let Some((_, grand_children)) = l1_branches[l0] {
                let mut sub_buckets: [Vec<usize>; 16] = std::array::from_fn(|_| Vec::new());
                for &idx in &buckets[l0] {
                    sub_buckets[paths[idx][1] as usize].push(idx);
                }
                for (l1, sub_ops) in sub_buckets.into_iter().enumerate() {
                    if !sub_ops.is_empty() {
                        tasks.push(SubTask {
                            l0,
                            l1: Some(l1),
                            base_ref: grand_children[l1].map(RootRef::Cold),
                            cursor: 2,
                            op_indices: sub_ops,
                        });
                    }
                }
            } else {
                tasks.push(SubTask {
                    l0,
                    l1: None,
                    base_ref: root_children[l0].map(RootRef::Cold),
                    cursor: 1,
                    op_indices: std::mem::take(&mut buckets[l0]),
                });
            }
        }

        // Execute all 16..256 subtrees in parallel across Rayon threads!
        struct SubOutcome {
            l0: usize,
            l1: Option<usize>,
            tree: WorkingTree,
            new_hash: Option<Hash>,
            new_size: u64,
            history: Vec<Option<Hash>>,
            fetched_cold: Vec<Node>,
        }

        let cache_ref: &NodeCache = cache;
        let outcomes: Vec<SubOutcome> = tasks
            .into_par_iter()
            .map(|task| {
                let mut sub = WorkingTree::new_subtree(task.base_ref);
                sub.slots.reserve(task.op_indices.len() * 2);
                let mut fetched_cold = Vec::new();
                let mut no_undo = None;
                let mut history = Vec::new();
                if events.len() > 1 {
                    history.reserve(events.len());
                    history.resize(event_indices[task.op_indices[0]], root_children[task.l0]);
                }
                for (position, &idx) in task.op_indices.iter().enumerate() {
                    let path = &paths[idx];
                    let res = match &ops[idx] {
                        Op::Insert { key, value } => sub
                            .insert_at(
                                sub.root,
                                task.cursor,
                                path,
                                key,
                                value,
                                cache_ref,
                                kv,
                                &mut fetched_cold,
                                &mut no_undo,
                            )
                            .map(|id| Some(RootRef::Slot(id))),
                        Op::Delete { key } => {
                            if let Some(rref) = sub.root {
                                sub.delete_at(
                                    rref,
                                    task.cursor,
                                    path,
                                    key,
                                    cache_ref,
                                    kv,
                                    &mut fetched_cold,
                                    &mut no_undo,
                                )
                                .map(|opt| opt.map(RootRef::Slot))
                            } else {
                                Err(format!("Architecture F key is absent: {}", crate::hex(key)))
                            }
                        }
                    };
                    sub.root = res?;
                    if events.len() > 1 {
                        let next = task
                            .op_indices
                            .get(position + 1)
                            .map_or(events.len(), |&i| event_indices[i]);
                        if next != event_indices[idx] {
                            let hash = sub.flush_root(false)?;
                            history.resize(next, sub.root.map(|_| hash));
                        }
                    }
                }
                let flushed = sub.flush_root(false)?;
                let (new_hash, new_size) = if sub.root.is_none() {
                    (None, 0)
                } else {
                    (Some(flushed), sub.root_subtree_size(cache_ref, kv)?)
                };
                Ok(SubOutcome {
                    l0: task.l0,
                    l1: task.l1,
                    tree: sub,
                    new_hash,
                    new_size,
                    history,
                    fetched_cold,
                })
            })
            .collect::<Result<Vec<_>, String>>()?;

        let mut roots = Vec::new();
        if events.len() > 1 {
            let mut histories = [None; 16];
            for out in &outcomes {
                histories[out.l0] = Some(out.history.as_slice());
            }
            let stitched: Option<Vec<_>> = (0..events.len())
                .into_par_iter()
                .map(|event| {
                    let children = std::array::from_fn(|i| {
                        histories[i].map_or(root_children[i], |h| h[event])
                    });
                    // A collapsed branch changes the compressed prefix, so the
                    // independent child representation is no longer valid.
                    if children.iter().flatten().nth(1).is_none() {
                        return None;
                    }
                    Some(branch_hash(&[], &branch_merkle(&children)))
                })
                .collect();
            let Some(stitched) = stitched else {
                return Ok(None);
            };
            roots = stitched;
        }

        // Check if any level-1 or root branch collapsed to < 2 children; if so,
        // bail cleanly to the sequential path (happens only when deleting almost
        // the entire trie in one batch!).
        let mut l0_children = root_children;
        let mut l1_children_mut: [Option<[Option<Hash>; 16]>; 16] =
            l1_branches.map(|opt| opt.map(|(_, c)| c));
        let mut l1_sizes: [Option<[u64; 16]>; 16] = [None; 16];
        let mut l0_sizes = [0u64; 16];

        // Populate initial unchanged child sizes for modified branches.
        for (l0, opt) in l1_branches.iter().enumerate() {
            if let Some((_, grand)) = opt {
                let mut sizes = [0u64; 16];
                for (l1, g) in grand.iter().enumerate() {
                    if let Some(gh) = g {
                        if let Some(c) = cache.peek(gh) {
                            sizes[l1] = c.subtree_size();
                        } else if let Some(n) = kv.get_node(gh)? {
                            sizes[l1] = match &n {
                                Node::Leaf { .. } => 1,
                                Node::Branch { size, .. } => *size,
                            };
                            cache.insert(n);
                        }
                    }
                }
                l1_sizes[l0] = Some(sizes);
            } else if let Some(ch) = root_children[l0] {
                if let Some(c) = cache.peek(&ch) {
                    l0_sizes[l0] = c.subtree_size();
                } else if let Some(n) = kv.get_node(&ch)? {
                    l0_sizes[l0] = match &n {
                        Node::Leaf { .. } => 1,
                        Node::Branch { size, .. } => *size,
                    };
                    cache.insert(n);
                }
            }
        }

        let mut subtrees = Vec::with_capacity(outcomes.len());
        let mut subtree_coords = Vec::with_capacity(outcomes.len());
        let mut fetched_total = Vec::new();
        for mut out in outcomes {
            if let Some(l1) = out.l1 {
                l1_children_mut[out.l0].as_mut().unwrap()[l1] = out.new_hash;
                l1_sizes[out.l0].as_mut().unwrap()[l1] = out.new_size;
            } else {
                l0_children[out.l0] = out.new_hash;
                l0_sizes[out.l0] = out.new_size;
            }
            fetched_total.append(&mut out.fetched_cold);
            subtree_coords.push((out.l0, out.l1));
            subtrees.push(out.tree);
        }

        // Check no level-1 branch collapsed to < 2 children.
        for l0 in 0..16 {
            if let Some(grand) = l1_children_mut[l0] {
                if grand.iter().flatten().count() < 2 {
                    cache.insert_many(fetched_total);
                    return Ok(None);
                }
            }
        }

        let mut top_new_nodes = Vec::new();
        let mut top_retired_hashes = Vec::new();
        let mut l1_info: [Option<ParallelL1Branch>; 16] = std::array::from_fn(|_| None);

        // Stitch updated level-1 branches.
        for l0 in 0..16 {
            if let Some((old_l1_hash, _)) = l1_branches[l0] {
                let grand = l1_children_mut[l0].unwrap();
                let sz: u64 = l1_sizes[l0].unwrap().iter().sum();
                let merkle = branch_merkle(&grand);
                let new_l1_hash = branch_hash(&[], &merkle);
                l0_children[l0] = Some(new_l1_hash);
                l0_sizes[l0] = sz;
                l1_info[l0] = Some(ParallelL1Branch {
                    old_hash: old_l1_hash,
                    new_hash: new_l1_hash,
                    children: grand,
                    size: sz,
                    merkle,
                });
                if new_l1_hash != old_l1_hash {
                    top_retired_hashes.push(old_l1_hash);
                    top_new_nodes.push(Node::Branch {
                        hash: new_l1_hash,
                        prefix: Vec::new(),
                        children: grand,
                        size: sz,
                        merkle,
                    });
                }
            }
        }

        // Check root did not collapse to < 2 children.
        if l0_children.iter().flatten().count() < 2 {
            cache.insert_many(fetched_total);
            return Ok(None);
        }

        let total_size: u64 = l0_sizes.iter().sum();
        let root_merkle = branch_merkle(&l0_children);
        let new_root_hash = branch_hash(&[], &root_merkle);
        if new_root_hash != root_hash {
            top_retired_hashes.push(root_hash);
            top_new_nodes.push(Node::Branch {
                hash: new_root_hash,
                prefix: Vec::new(),
                children: l0_children,
                size: total_size,
                merkle: root_merkle,
            });
        }

        let generated_slots: usize =
            top_new_nodes.len() + subtrees.iter().map(|t| t.slots.len()).sum::<usize>();
        let generated_bytes: usize = top_new_nodes.len() * 256
            + subtrees
                .iter()
                .map(|t| t.estimated_generated_bytes())
                .sum::<usize>();

        cache.insert_many(fetched_total);
        self.current_root_hash = new_root_hash;
        self.root = Some(RootRef::Cold(new_root_hash));
        self.parallel_subtrees = subtrees;
        self.detached_children = Some(ParallelRootState {
            top_new_nodes,
            top_retired_hashes,
            old_root_hash: root_hash,
            root_children: l0_children,
            root_size: total_size,
            root_merkle,
            l1_info,
            subtree_coords,
            generated_bytes,
            generated_slots,
        });
        if roots.is_empty() {
            roots.push(new_root_hash);
        }
        Ok(Some(roots))
    }

    /// Merges detached parallel batch subtrees back into `self.slots` so a
    /// subsequent `ApplyIncremental` call on the same generation sees all
    /// uncommitted nodes in-memory with exact rollback and delta semantics.
    fn reattach_parallel_state(&mut self) -> Result<(), String> {
        let Some(par) = self.detached_children.take() else {
            return Ok(());
        };
        let subtrees = std::mem::take(&mut self.parallel_subtrees);
        self.slots.reserve(par.generated_slots + 17);

        let mut l0_refs: [Option<Option<RootRef>>; 16] = [None; 16];
        let mut l1_refs: [[Option<Option<RootRef>>; 16]; 16] = [[None; 16]; 16];

        for (mut sub, (l0, l1)) in subtrees.into_iter().zip(par.subtree_coords) {
            let offset = u32::try_from(self.slots.len())
                .map_err(|_| "Architecture F arena node cap exceeded".to_owned())?;
            if self.slots.len() + sub.slots.len() >= ABSOLUTE_MAX_ARENA_NODES {
                return Err("Architecture F arena node cap exceeded".to_owned());
            }
            for slot in &mut sub.slots {
                if let WorkingNode::Branch(branch) = &mut slot.node {
                    for s in &mut branch.child_slots {
                        if *s != NO_SLOT {
                            *s += offset;
                        }
                    }
                }
            }
            self.slots.append(&mut sub.slots);
            let remapped_root = match sub.root {
                Some(RootRef::Slot(id)) => Some(RootRef::Slot(id + offset)),
                other => other,
            };
            if let Some(l1_idx) = l1 {
                l1_refs[l0][l1_idx] = Some(remapped_root);
            } else {
                l0_refs[l0] = Some(remapped_root);
            }
        }

        let build_branch = |hash: Hash,
                            size: u64,
                            merkle: [Hash; 15],
                            child_hashes_opt: &[Option<Hash>; 16],
                            slot_overrides: &[Option<Option<RootRef>>; 16]|
         -> WorkingBranch {
            let mut child_slots = [NO_SLOT; 16];
            let mut child_hashes = [ZERO_HASH; 16];
            let mut present_mask = 0u16;
            for i in 0..16 {
                let effective = match slot_overrides[i] {
                    Some(r) => r,
                    None => child_hashes_opt[i].map(RootRef::Cold),
                };
                if let Some(rref) = effective {
                    present_mask |= 1 << i;
                    child_hashes[i] = child_hashes_opt[i].unwrap_or(ZERO_HASH);
                    if let RootRef::Slot(id) = rref {
                        child_slots[i] = id;
                    }
                }
            }
            WorkingBranch {
                hash: Some(hash),
                prefix: Vec::new(),
                child_slots,
                child_hashes,
                present_mask,
                size,
                merkle,
                dirty_mask: 0,
                merkle_valid: true,
            }
        };

        for (l0, opt) in par.l1_info.iter().enumerate() {
            if let Some(info) = opt {
                let branch = build_branch(
                    info.new_hash,
                    info.size,
                    info.merkle,
                    &info.children,
                    &l1_refs[l0],
                );
                let l1_slot =
                    self.alloc_slot(Some(info.old_hash), WorkingNode::Branch(Box::new(branch)))?;
                l0_refs[l0] = Some(Some(RootRef::Slot(l1_slot)));
            }
        }

        let root_branch = build_branch(
            self.current_root_hash,
            par.root_size,
            par.root_merkle,
            &par.root_children,
            &l0_refs,
        );
        let root_slot = self.alloc_slot(
            Some(par.old_root_hash),
            WorkingNode::Branch(Box::new(root_branch)),
        )?;
        self.root = Some(RootRef::Slot(root_slot));
        Ok(())
    }

    pub(crate) fn apply_events_kv(
        &mut self,
        events: &[Vec<Op>],
        cache: &mut NodeCache,
        kv: &KvStore,
        transactional: bool,
    ) -> Result<(Vec<Hash>, u64, u64), String> {
        let proof_started = std::time::Instant::now();
        let total_ops: usize = events.iter().map(Vec::len).sum();
        let ops_flat: Vec<&Op> = events.iter().flatten().collect();
        let all_paths: Vec<[u8; 64]> = if total_ops >= 512 {
            ops_flat
                .par_iter()
                .map(|op| match op {
                    Op::Insert { key, .. } | Op::Delete { key } => path_nibbles(key),
                })
                .collect()
        } else {
            ops_flat
                .iter()
                .map(|op| match op {
                    Op::Insert { key, .. } | Op::Delete { key } => path_nibbles(key),
                })
                .collect()
        };

        if total_ops >= PAR_SUBTREE_THRESHOLD
            && !transactional
            && self.slots.is_empty()
            && self.detached_children.is_none()
        {
            let proof_duration_ns =
                u64::try_from(proof_started.elapsed().as_nanos()).unwrap_or(u64::MAX);
            let mutation_started = std::time::Instant::now();
            // Subtrees can encounter different refusals. On an error replay
            // in stream order to report the first invalid operation.
            if let Ok(Some(roots)) =
                self.try_apply_parallel(&ops_flat, events, &all_paths, cache, kv)
            {
                let mutation_duration_ns =
                    u64::try_from(mutation_started.elapsed().as_nanos()).unwrap_or(u64::MAX);
                return Ok((roots, proof_duration_ns, mutation_duration_ns));
            }
        }

        if self.detached_children.is_some() {
            self.reattach_parallel_state()?;
        }

        let touched: Vec<([u8; 64], bool)> = ops_flat
            .iter()
            .zip(all_paths.iter())
            .map(|(op, path)| (*path, matches!(op, Op::Delete { .. })))
            .collect();

        if self.slots.capacity() < self.slots.len() + total_ops * 2 {
            self.slots.reserve(total_ops * 2);
        }
        self.walk_cold_nodes(&touched, cache, kv, |_, _, _, _| Ok(()))?;
        let proof_duration_ns =
            u64::try_from(proof_started.elapsed().as_nanos()).unwrap_or(u64::MAX);

        let mutation_started = std::time::Instant::now();
        let saved_root_hash = self.current_root_hash;
        let mut undo = if transactional {
            Some(UndoLog::new(self.root, self.slots.len()))
        } else {
            None
        };

        let mut path_offset = 0usize;
        let mut roots = Vec::with_capacity(events.len());
        let mut result: Result<(), String> = Ok(());
        let mut fetched_cold = Vec::new();
        let cache_ref: &NodeCache = cache;

        for event in events {
            let end = path_offset + event.len();
            for (op, path) in event.iter().zip(&all_paths[path_offset..end]) {
                let res = match op {
                    Op::Insert { key, value } => self
                        .insert_at(
                            self.root,
                            0,
                            path,
                            key,
                            value,
                            cache_ref,
                            kv,
                            &mut fetched_cold,
                            &mut undo,
                        )
                        .map(|id| Some(RootRef::Slot(id))),
                    Op::Delete { key } => {
                        if let Some(root_ref) = self.root {
                            self.delete_at(
                                root_ref,
                                0,
                                path,
                                key,
                                cache_ref,
                                kv,
                                &mut fetched_cold,
                                &mut undo,
                            )
                            .map(|opt| opt.map(RootRef::Slot))
                        } else {
                            Err(format!("Architecture F key is absent: {}", crate::hex(key)))
                        }
                    }
                };
                match res {
                    Ok(next_root) => self.root = next_root,
                    Err(error) => {
                        result = Err(error);
                        break;
                    }
                }
            }
            if result.is_err() {
                break;
            }
            match self.flush_root(event.len() >= 64) {
                Ok(root_hash) => roots.push(root_hash),
                Err(error) => {
                    result = Err(error);
                    break;
                }
            }
            path_offset = end;
        }

        if !fetched_cold.is_empty() {
            cache.insert_many(fetched_cold);
        }

        if let Err(error) = result {
            if let Some(undo_log) = undo {
                self.slots.truncate(undo_log.saved_len);
                for (id, saved) in undo_log.saved_slots {
                    self.slots[id as usize] = saved;
                }
                self.root = undo_log.saved_root;
                self.current_root_hash = saved_root_hash;
            }
            return Err(error);
        }

        let mutation_duration_ns =
            u64::try_from(mutation_started.elapsed().as_nanos()).unwrap_or(u64::MAX);
        Ok((roots, proof_duration_ns, mutation_duration_ns))
    }

    /// Consumes this `WorkingTree` to extract `(new_reachable_nodes, retired_hashes)`
    /// with ZERO node clones (and in parallel across subtrees when parallel batch
    /// mode was used!).
    pub(crate) fn into_delta(self) -> Result<(Vec<Vec<Node>>, Vec<Hash>), String> {
        if let Some(par) = self.detached_children {
            let sub_deltas: Vec<(Vec<Node>, Vec<Hash>)> = self
                .parallel_subtrees
                .into_par_iter()
                .map(WorkingTree::into_delta_single)
                .collect::<Result<Vec<_>, String>>()?;
            // Keep each worker's allocation. Flattening hundreds of thousands
            // of inline branch nodes copies hundreds of MiB on the owner thread.
            let mut parts = Vec::with_capacity(sub_deltas.len() + 1);
            parts.push(par.top_new_nodes);
            let mut retired = par.top_retired_hashes;
            retired.reserve(sub_deltas.iter().map(|(_, r)| r.len()).sum());
            for (nodes, hashes) in sub_deltas {
                parts.push(nodes);
                retired.extend(hashes);
            }
            return Ok((parts, retired));
        }
        let (nodes, retired) = self.into_delta_single()?;
        Ok((vec![nodes], retired))
    }

    fn into_delta_single(self) -> Result<(Vec<Node>, Vec<Hash>), String> {
        let mut base_hashes: FastHashSet<Hash> = FastHashSet::default();
        base_hashes.reserve(self.slots.len() / 2);
        for slot in &self.slots {
            if let Some(h) = slot.original_base_hash {
                base_hashes.insert(h);
            }
        }

        let mut live_hashes: FastHashSet<Hash> = FastHashSet::default();
        live_hashes.reserve(self.slots.len());
        let mut visited_slots = vec![false; self.slots.len()];
        let mut new_slots = vec![false; self.slots.len()];
        let mut new_count = 0;

        if let Some(root_ref) = self.root {
            let mut pending = vec![root_ref];
            while let Some(cref) = pending.pop() {
                match cref {
                    RootRef::Cold(hash) => {
                        live_hashes.insert(hash);
                    }
                    RootRef::Slot(slot_id) => {
                        let idx = slot_id as usize;
                        if visited_slots[idx] {
                            continue;
                        }
                        visited_slots[idx] = true;
                        let slot = &self.slots[idx];
                        let hash = slot.node.hash().ok_or_else(|| {
                            "WorkingTree node was not flushed before into_delta".to_owned()
                        })?;
                        let is_first = live_hashes.insert(hash);
                        if is_first && !base_hashes.contains(&hash) {
                            new_slots[idx] = true;
                            new_count += 1;
                        }
                        if let WorkingNode::Branch(branch) = &slot.node {
                            let mut mask = branch.present_mask;
                            while mask != 0 {
                                let b = mask.trailing_zeros() as usize;
                                mask &= mask - 1;
                                pending.push(branch.child_ref(b).unwrap());
                            }
                        }
                    }
                }
            }
        }

        let mut new_nodes = Vec::with_capacity(new_count);
        for (slot, is_new) in self.slots.into_iter().zip(new_slots) {
            if is_new {
                new_nodes.push(slot.node.into_node()?);
            }
        }

        let retired_hashes: Vec<Hash> = base_hashes
            .into_iter()
            .filter(|h| !live_hashes.contains(h))
            .collect();

        Ok((new_nodes, retired_hashes))
    }

    /// Non-consuming delta extraction (used only by legacy `PreparePromotion` RPC).
    pub(crate) fn extract_delta(&self) -> Result<(Vec<Node>, Vec<Hash>), String> {
        if let Some(par) = &self.detached_children {
            let mut new_nodes = par.top_new_nodes.clone();
            let mut retired = par.top_retired_hashes.clone();
            for sub in &self.parallel_subtrees {
                let (n, r) = sub.extract_delta()?;
                new_nodes.extend(n);
                retired.extend(r);
            }
            return Ok((new_nodes, retired));
        }
        let mut base_hashes: FastHashSet<Hash> = FastHashSet::default();
        for slot in &self.slots {
            if let Some(h) = slot.original_base_hash {
                base_hashes.insert(h);
            }
        }
        let mut live_hashes: FastHashSet<Hash> = FastHashSet::default();
        let mut new_nodes: Vec<Node> = Vec::new();
        let mut visited_slots = vec![false; self.slots.len()];

        if let Some(root_ref) = self.root {
            let mut pending = vec![root_ref];
            while let Some(cref) = pending.pop() {
                match cref {
                    RootRef::Cold(hash) => {
                        live_hashes.insert(hash);
                    }
                    RootRef::Slot(slot_id) => {
                        let idx = slot_id as usize;
                        if visited_slots[idx] {
                            continue;
                        }
                        visited_slots[idx] = true;
                        let slot = &self.slots[idx];
                        let hash = slot.node.hash().ok_or_else(|| {
                            "WorkingTree node was not flushed before extract_delta".to_owned()
                        })?;
                        let is_first = live_hashes.insert(hash);
                        if is_first && !base_hashes.contains(&hash) {
                            new_nodes.push(slot.node.to_node()?);
                        }
                        if let WorkingNode::Branch(branch) = &slot.node {
                            let mut mask = branch.present_mask;
                            while mask != 0 {
                                let b = mask.trailing_zeros() as usize;
                                mask &= mask - 1;
                                pending.push(branch.child_ref(b).unwrap());
                            }
                        }
                    }
                }
            }
        }

        let retired_hashes: Vec<Hash> = base_hashes
            .into_iter()
            .filter(|h| !live_hashes.contains(h))
            .collect();

        Ok((new_nodes, retired_hashes))
    }
}

/// In-place 17-way partition of `indices` (0..16 for matching nibble branches,
/// bucket 16 for non-matching paths) with ZERO heap allocations!
#[inline]
fn partition_touched_slice(
    indices: &mut [usize],
    touched: &[([u8; 64], bool)],
    cursor: usize,
    prefix: &[u8],
    next_cursor: usize,
) -> ([usize; 16], [usize; 16]) {
    let mut counts = [0usize; 17];
    let classify = |idx: usize| -> usize {
        let path = &touched[idx].0;
        if cursor <= path.len() && path[cursor..].starts_with(prefix) && next_cursor < path.len() {
            path[next_cursor] as usize
        } else {
            16
        }
    };
    for &idx in indices.iter() {
        counts[classify(idx)] += 1;
    }
    let mut starts = [0usize; 17];
    let mut ends = [0usize; 17];
    let mut offset = 0usize;
    for b in 0..17 {
        starts[b] = offset;
        offset += counts[b];
        ends[b] = offset;
    }
    let mut cursors = starts;
    for b in 0..17 {
        while cursors[b] < ends[b] {
            let target = classify(indices[cursors[b]]);
            if target == b {
                cursors[b] += 1;
            } else {
                let dst = cursors[target];
                indices.swap(cursors[b], dst);
                cursors[target] += 1;
            }
        }
    }
    (
        starts[..16].try_into().unwrap(),
        ends[..16].try_into().unwrap(),
    )
}

#[inline]
fn compute_node_hash(node: &WorkingNode) -> Result<(Hash, Option<[Hash; 15]>), String> {
    match node {
        WorkingNode::Leaf(leaf) => Ok((leaf_hash(&leaf.prefix, &leaf.value)?, None)),
        WorkingNode::Branch(branch) => {
            let merkle = if branch.merkle_valid && branch.dirty_mask == 0 {
                branch.merkle
            } else if branch.merkle_valid && branch.dirty_mask.count_ones() <= 3 {
                let mut m = branch.merkle;
                let mut mask = branch.dirty_mask;
                while mask != 0 {
                    let b = mask.trailing_zeros() as usize;
                    mask &= mask - 1;
                    let mut index = 16 + b;
                    let mut current = if (branch.present_mask & (1 << b)) != 0 {
                        branch.child_hashes[b]
                    } else {
                        ZERO_HASH
                    };
                    while index > 1 {
                        let sibling_index = index ^ 1;
                        let sibling = if sibling_index >= 16 {
                            let s = sibling_index - 16;
                            if (branch.present_mask & (1 << s)) != 0 {
                                branch.child_hashes[s]
                            } else {
                                ZERO_HASH
                            }
                        } else {
                            m[sibling_index - 1]
                        };
                        current = if index % 2 == 0 {
                            digest(&[&current, &sibling])
                        } else {
                            digest(&[&sibling, &current])
                        };
                        index >>= 1;
                        m[index - 1] = current;
                    }
                }
                m
            } else {
                branch_merkle(&branch.option_child_hashes())
            };
            let hash = branch_hash(&branch.prefix, &merkle);
            Ok((hash, Some(merkle)))
        }
    }
}
