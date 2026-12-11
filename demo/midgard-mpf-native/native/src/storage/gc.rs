use std::collections::{HashMap, HashSet};
use std::sync::atomic::Ordering;

use fjall::PersistMode;

use super::{
    codec::*, decode_root_value, encode_epoch_value, encode_root_value, fjall_err, EpochEntry,
    KvStore, PruneStats, RetainStats, RootEntry, EPOCH_KIND_ADOPTED, EPOCH_KIND_PROMOTED,
    EPOCH_KIND_REWIND, HASH_CHUNK_LEN, META_DURABLE_ROOT, META_MIN_RETAINED_EPOCH, META_NEXT_EPOCH,
    META_RECOVERY_PREFIX, META_TIP_EPOCH, ROOT_FLAG_CANONICAL, ROOT_FLAG_SIDE,
};
use crate::{hashing::path_nibbles, Hash, Node, EMPTY_ROOT};

const DELETE_BATCH_LIMIT: usize = 50_000;

fn recovery_meta_key(recovery_id: &Hash) -> Vec<u8> {
    let mut key = Vec::with_capacity(META_RECOVERY_PREFIX.len() + 32);
    key.extend_from_slice(META_RECOVERY_PREFIX);
    key.extend_from_slice(recovery_id);
    key
}

impl KvStore {
    /// Collects all node hashes reachable from `roots` by traversing the KV store.
    /// Used only in rare discontinuity / side-root GC paths (never on the normal
    /// linear-epoch hot path).
    pub(crate) fn reachable_from_roots(&self, roots: &[Hash]) -> Result<HashSet<Hash>, String> {
        let mut reachable = HashSet::new();
        let mut pending: Vec<Hash> = roots.iter().copied().filter(|r| *r != EMPTY_ROOT).collect();
        while let Some(hash) = pending.pop() {
            if !reachable.insert(hash) {
                continue;
            }
            if let Some(Node::Branch { children, .. }) = self.get_node(&hash)? {
                for child in children.iter().flatten() {
                    if !reachable.contains(child) {
                        pending.push(*child);
                    }
                }
            }
        }
        Ok(reachable)
    }

    /// Looks up `key` across `roots` and returns the highest `last_written_epoch`
    /// of any surviving leaf matching `key` (used only by rare non-monotonic UTxO
    /// GC paths such as rewinds, side-root drops, and interior holes).
    fn find_leaf_epoch_in_roots(&self, roots: &[Hash], key: &[u8]) -> Result<Option<u64>, String> {
        let path = path_nibbles(key);
        let mut max_epoch: Option<u64> = None;
        for &root in roots {
            if root == EMPTY_ROOT {
                continue;
            }
            let mut cur = root;
            let mut cursor = 0usize;
            loop {
                let Some(bytes) = self
                    .nodes
                    .get(cur.as_slice())
                    .map_err(|e| fjall_err("utxo gc root lookup", e))?
                else {
                    break;
                };
                let (ep, node) = decode_stored_node(cur, bytes.as_ref(), false)?;
                match node {
                    Node::Leaf { key: leaf_key, .. } => {
                        if leaf_key.as_slice() == key {
                            max_epoch = Some(max_epoch.map_or(ep, |m| m.max(ep)));
                        }
                        break;
                    }
                    Node::Branch {
                        prefix, children, ..
                    } => {
                        if cursor + prefix.len() >= 64 || !path[cursor..].starts_with(&prefix) {
                            break;
                        }
                        let nibble = path[cursor + prefix.len()] as usize;
                        if let Some(child) = children[nibble] {
                            cur = child;
                            cursor += prefix.len() + 1;
                        } else {
                            break;
                        }
                    }
                }
            }
        }
        Ok(max_epoch)
    }

    fn delete_nodes_batched(
        &self,
        to_delete: &[Hash],
        exact_surviving_roots: Option<&[Hash]>,
    ) -> Result<u64, String> {
        let track_utxos = self.has_utxos.load(Ordering::Relaxed);
        let mut deleted = 0u64;
        for chunk in to_delete.chunks(DELETE_BATCH_LIMIT) {
            let mut utxo_candidates: HashMap<Vec<u8>, u64> = HashMap::new();
            if track_utxos {
                for hash in chunk {
                    let Some(bytes) = self
                        .nodes
                        .get(hash.as_slice())
                        .map_err(|e| fjall_err("utxo gc node read", e))?
                    else {
                        continue;
                    };
                    if let Some((leaf_epoch, key)) = decode_leaf_epoch_and_key(bytes.as_ref())? {
                        utxo_candidates
                            .entry(key)
                            .and_modify(|e| *e = (*e).max(leaf_epoch))
                            .or_insert(leaf_epoch);
                    }
                }
            }

            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for hash in chunk {
                batch.remove(&self.nodes, hash.as_slice());
            }
            for (key, leaf_epoch) in utxo_candidates {
                let Some(raw) = self
                    .utxos
                    .get(key.as_slice())
                    .map_err(|e| fjall_err("utxo gc read", e))?
                else {
                    continue;
                };
                let (utxo_epoch, payload) = decode_stored_utxo(raw.as_ref())?;
                if leaf_epoch >= utxo_epoch {
                    match exact_surviving_roots {
                        None => {
                            batch.remove(&self.utxos, key.as_slice());
                        }
                        Some(roots) => match self.find_leaf_epoch_in_roots(roots, &key)? {
                            None => {
                                batch.remove(&self.utxos, key.as_slice());
                            }
                            Some(live_epoch) => {
                                if live_epoch < utxo_epoch {
                                    batch.insert(
                                        &self.utxos,
                                        key.as_slice(),
                                        encode_stored_utxo(live_epoch, payload),
                                    );
                                }
                            }
                        },
                    }
                }
            }
            batch
                .commit()
                .map_err(|e| fjall_err("batched node delete", e))?;
            deleted += chunk.len() as u64;
        }
        Ok(deleted)
    }

    /// Rewinds `durable_root` to any retained `target_root` (canonical or side).
    ///
    /// Preserves resurrection safety across arbitrary nested rewinds:
    /// - Walks orphaned epochs `> target_epoch` in ascending order, separating
    ///   `live_before_target` (nodes retired after `target_epoch` that are live
    ///   again in `target_root`) from `born_after_target` (nodes created after
    ///   `target_epoch` that are disjoint from `target_root`).
    /// - Deletes all orphaned epoch metadata `> target_epoch` and records
    ///   `born_after_target` under a new monotonic `EPOCH_KIND_REWIND` tombstone
    ///   so earlier retained roots `< target_epoch` remain 100% protected until
    ///   `min_retained_epoch >= target_epoch`.
    pub fn rewind_to_root(
        &mut self,
        target_root: Hash,
        expected_root: Option<Hash>,
        recovery: Option<(Hash, Vec<u8>)>,
    ) -> Result<u64, String> {
        if let Some((recovery_id, ref receipt)) = recovery {
            let key = recovery_meta_key(&recovery_id);
            if let Some(previous) = self.get_meta(&key)? {
                if previous != *receipt {
                    return Err(
                        "Native MPF canonical recovery identifier conflicts with retained plan"
                            .to_owned(),
                    );
                }
                if self.durable_root == Some(target_root) {
                    return Ok(self.tip_epoch);
                }
            }
        }

        if let Some(expected) = expected_root {
            if self.durable_root != Some(expected) {
                return Err("Native MPF canonical recovery base changed".to_owned());
            }
        }

        let (target_epoch, is_side) = if target_root == EMPTY_ROOT {
            (0u64, false)
        } else {
            let Some(raw) = self
                .roots
                .get(target_root.as_slice())
                .map_err(|e| fjall_err("rewind root lookup", e))?
            else {
                return Err(format!(
                    "RootNotRetained: target root {} is not retained",
                    crate::hex(&target_root)
                ));
            };
            let entry = decode_root_value(raw.as_ref())?;
            if entry.flags & ROOT_FLAG_CANONICAL != 0 {
                (entry.latest_epoch, false)
            } else {
                (entry.latest_epoch, true)
            }
        };

        if is_side {
            // Promote the persisted side-branch root onto the canonical chain.
            let new_epoch = self.next_epoch;
            let next_epoch = new_epoch
                .checked_add(1)
                .ok_or_else(|| "KV epoch counter overflow".to_owned())?;
            let (side_keys, side_hashes) = self.read_side_hashes(&target_root)?;
            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for key in side_keys {
                batch.remove(&self.side_created, key);
            }
            for (chunk_idx, chunk) in side_hashes.chunks(HASH_CHUNK_LEN).enumerate() {
                batch.insert(
                    &self.created_by_epoch,
                    encode_epoch_chunk_key(new_epoch, chunk_idx as u32),
                    encode_hash_chunk(chunk),
                );
            }
            batch.insert(
                &self.epochs,
                encode_epoch_key(new_epoch),
                encode_epoch_value(EpochEntry {
                    kind: EPOCH_KIND_ADOPTED,
                    root: target_root,
                    rewind_target_epoch: 0,
                }),
            );
            batch.insert(
                &self.roots,
                target_root.as_slice(),
                encode_root_value(RootEntry {
                    flags: ROOT_FLAG_CANONICAL,
                    latest_epoch: new_epoch,
                }),
            );
            batch.insert(&self.meta, META_DURABLE_ROOT, target_root);
            batch.insert(&self.meta, META_TIP_EPOCH, new_epoch.to_le_bytes());
            batch.insert(&self.meta, META_NEXT_EPOCH, next_epoch.to_le_bytes());
            if let Some((recovery_id, receipt)) = recovery {
                batch.insert(&self.meta, recovery_meta_key(&recovery_id), receipt);
            }
            batch
                .commit()
                .map_err(|e| fjall_err("rewind side root", e))?;
            self.durable_root = Some(target_root);
            self.tip_epoch = new_epoch;
            self.next_epoch = next_epoch;
            return Ok(new_epoch);
        }

        // Canonical rewind: walk all epochs strictly > target_epoch in ascending order.
        let all_epochs = self.read_all_epochs()?;
        let mut live_before_target: HashSet<Hash> = HashSet::new();
        let mut born_after_target: HashSet<Hash> = HashSet::new();
        let mut orphaned_epoch_keys: Vec<[u8; 8]> = Vec::new();
        let mut orphaned_created_keys: Vec<[u8; 12]> = Vec::new();
        let mut orphaned_retired_keys: Vec<[u8; 12]> = Vec::new();
        let mut orphaned_roots: HashSet<Hash> = HashSet::new();

        for (&epoch, entry) in all_epochs.range((target_epoch + 1)..) {
            orphaned_epoch_keys.push(encode_epoch_key(epoch));
            match entry.kind {
                EPOCH_KIND_PROMOTED | EPOCH_KIND_ADOPTED => {
                    let (ret_keys, ret_hashes) =
                        self.read_epoch_hashes(&self.retired_by_epoch, epoch)?;
                    orphaned_retired_keys.extend(ret_keys);
                    for hash in ret_hashes {
                        if !born_after_target.contains(&hash) {
                            live_before_target.insert(hash);
                        }
                    }
                    let (cre_keys, cre_hashes) =
                        self.read_epoch_hashes(&self.created_by_epoch, epoch)?;
                    orphaned_created_keys.extend(cre_keys);
                    for hash in cre_hashes {
                        if !live_before_target.contains(&hash) {
                            born_after_target.insert(hash);
                        }
                    }
                    if entry.root != EMPTY_ROOT {
                        orphaned_roots.insert(entry.root);
                    }
                }
                EPOCH_KIND_REWIND => {
                    let (ret_keys, ret_hashes) =
                        self.read_epoch_hashes(&self.retired_by_epoch, epoch)?;
                    orphaned_retired_keys.extend(ret_keys);
                    for hash in ret_hashes {
                        if !live_before_target.contains(&hash) {
                            born_after_target.insert(hash);
                        }
                    }
                }
                _ => {}
            }
        }

        // Determine which orphaned root hashes still exist at some canonical epoch <= target_epoch.
        let mut still_canonical_latest: HashMap<Hash, u64> = HashMap::new();
        for (&epoch, entry) in all_epochs.range(..=target_epoch) {
            if entry.kind != EPOCH_KIND_REWIND && entry.root != EMPTY_ROOT {
                still_canonical_latest.insert(entry.root, epoch);
            }
        }

        let mut next_epoch = self.next_epoch;
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        for key in orphaned_epoch_keys {
            batch.remove(&self.epochs, key);
        }
        for key in orphaned_created_keys {
            batch.remove(&self.created_by_epoch, key);
        }
        for key in orphaned_retired_keys {
            batch.remove(&self.retired_by_epoch, key);
        }
        for root in orphaned_roots {
            if root == target_root {
                continue;
            }
            if let Some(&prev_epoch) = still_canonical_latest.get(&root) {
                batch.insert(
                    &self.roots,
                    root.as_slice(),
                    encode_root_value(RootEntry {
                        flags: ROOT_FLAG_CANONICAL,
                        latest_epoch: prev_epoch,
                    }),
                );
            } else {
                batch.remove(&self.roots, root.as_slice());
            }
        }
        if !born_after_target.is_empty() {
            let rewind_epoch = next_epoch;
            next_epoch = rewind_epoch
                .checked_add(1)
                .ok_or_else(|| "KV epoch counter overflow".to_owned())?;
            let mut born_vec: Vec<Hash> = born_after_target.into_iter().collect();
            born_vec.sort_unstable();
            for (chunk_idx, chunk) in born_vec.chunks(HASH_CHUNK_LEN).enumerate() {
                batch.insert(
                    &self.retired_by_epoch,
                    encode_epoch_chunk_key(rewind_epoch, chunk_idx as u32),
                    encode_hash_chunk(chunk),
                );
            }
            batch.insert(
                &self.epochs,
                encode_epoch_key(rewind_epoch),
                encode_epoch_value(EpochEntry {
                    kind: EPOCH_KIND_REWIND,
                    root: target_root,
                    rewind_target_epoch: target_epoch,
                }),
            );
        }
        batch.insert(&self.meta, META_DURABLE_ROOT, target_root);
        batch.insert(&self.meta, META_TIP_EPOCH, target_epoch.to_le_bytes());
        batch.insert(&self.meta, META_NEXT_EPOCH, next_epoch.to_le_bytes());
        if let Some((recovery_id, receipt)) = recovery {
            batch.insert(&self.meta, recovery_meta_key(&recovery_id), receipt);
        }
        batch.commit().map_err(|e| fjall_err("rewind_to_root", e))?;

        self.durable_root = Some(target_root);
        self.tip_epoch = target_epoch;
        self.next_epoch = next_epoch;
        Ok(target_epoch)
    }

    /// Epoch-watermark GC: drops every canonical epoch `< min_retained_epoch`
    /// and deletes retired nodes whose `last_written_epoch < retire_epoch`
    /// (preventing deletion of any resurrected content-addressed node).
    pub fn prune_before_epoch(&mut self, min_retained_epoch: u64) -> Result<PruneStats, String> {
        if self.tip_epoch > 0 && min_retained_epoch > self.tip_epoch {
            return Err(format!(
                "KV prune_before_epoch {min_retained_epoch} exceeds active tip epoch {}",
                self.tip_epoch
            ));
        }

        let all_epochs = self.read_all_epochs()?;
        let mut side_roots: Vec<Hash> = Vec::new();
        for item in self.roots.iter() {
            let (k, v) = item
                .into_inner()
                .map_err(|e| fjall_err("prune iter roots", e))?;
            if k.len() == 32 {
                let entry = decode_root_value(v.as_ref())?;
                if entry.flags == ROOT_FLAG_SIDE {
                    side_roots.push(k.as_ref().try_into().unwrap());
                }
            }
        }
        let side_protected = if side_roots.is_empty() {
            HashSet::new()
        } else {
            self.reachable_from_roots(&side_roots)?
        };

        let mut dropped_canonical_epochs: Vec<(u64, Hash)> = Vec::new();
        let mut prunable_retire_epochs: Vec<(u64, bool)> = Vec::new(); // (epoch, is_rewind)
        let mut kept_canonical_latest: HashMap<Hash, u64> = HashMap::new();

        for (&epoch, entry) in &all_epochs {
            if entry.kind == EPOCH_KIND_REWIND {
                if entry.rewind_target_epoch <= min_retained_epoch {
                    prunable_retire_epochs.push((epoch, true));
                }
            } else if epoch < min_retained_epoch {
                dropped_canonical_epochs.push((epoch, entry.root));
                prunable_retire_epochs.push((epoch, false));
            } else {
                if entry.root != EMPTY_ROOT {
                    kept_canonical_latest.insert(entry.root, epoch);
                }
                if epoch == min_retained_epoch {
                    prunable_retire_epochs.push((epoch, false));
                }
            }
        }

        // Check if any `EPOCH_KIND_ADOPTED` jump sits after a dropped/pruned epoch
        // (including adopted roots above `min_retained_epoch`, since `adopt_root`
        // reuses existing nodes without bumping `last_written_epoch`).
        let has_adopted_discontinuity = all_epochs.iter().any(|(&ep, entry)| {
            entry.kind == EPOCH_KIND_ADOPTED
                && (dropped_canonical_epochs
                    .iter()
                    .any(|&(e_drop, _)| ep > e_drop)
                    || prunable_retire_epochs.iter().any(|&(e_ret, _)| ep > e_ret))
        });

        let mut to_delete: HashSet<Hash> = HashSet::new();
        let mut skipped_resurrected = 0u64;
        let mut keys_to_remove_retired: Vec<[u8; 12]> = Vec::new();
        let mut rewind_epochs_to_remove: Vec<[u8; 8]> = Vec::new();
        let mut kept_side_tombstones: Vec<(u64, Vec<Hash>)> = Vec::new();

        for (retire_epoch, is_rewind) in &prunable_retire_epochs {
            let (keys, hashes) = self.read_epoch_hashes(&self.retired_by_epoch, *retire_epoch)?;
            keys_to_remove_retired.extend(keys);
            let mut deferred = Vec::new();
            let mut candidates = Vec::with_capacity(hashes.len());
            for hash in hashes {
                if side_protected.contains(&hash) {
                    deferred.push(hash);
                    skipped_resurrected += 1;
                } else {
                    candidates.push(hash);
                }
            }
            let retire_ep = *retire_epoch;
            #[derive(Clone, Copy)]
            enum PruneAction {
                Delete,
                Resurrected,
                Absent,
            }
            let check_one = |hash: Hash| -> Result<(Hash, PruneAction), String> {
                let Some(bytes) = self
                    .nodes
                    .get(hash.as_slice())
                    .map_err(|e| fjall_err("prune node header read", e))?
                else {
                    return Ok((hash, PruneAction::Absent));
                };
                let last_written = read_last_written_epoch(bytes.as_ref())?;
                if last_written < retire_ep {
                    Ok((hash, PruneAction::Delete))
                } else {
                    Ok((hash, PruneAction::Resurrected))
                }
            };
            let checks: Vec<(Hash, PruneAction)> = if candidates.len() >= 256 {
                use rayon::prelude::*;
                candidates
                    .par_iter()
                    .map(|&hash| check_one(hash))
                    .collect::<Result<Vec<_>, String>>()?
            } else {
                candidates
                    .iter()
                    .map(|&hash| check_one(hash))
                    .collect::<Result<Vec<_>, String>>()?
            };
            for (hash, action) in checks {
                match action {
                    PruneAction::Delete => {
                        to_delete.insert(hash);
                    }
                    PruneAction::Resurrected => {
                        skipped_resurrected += 1;
                    }
                    PruneAction::Absent => {}
                }
            }
            if *is_rewind && deferred.is_empty() {
                rewind_epochs_to_remove.push(encode_epoch_key(*retire_epoch));
            }
            if !deferred.is_empty() {
                kept_side_tombstones.push((*retire_epoch, deferred));
            }
        }

        // Collect created_by_epoch keys to delete for dropped epochs.
        let mut keys_to_remove_created: Vec<[u8; 12]> = Vec::new();
        let mut discontinuity_candidates: Vec<Hash> = Vec::new();
        for &(epoch, _) in &dropped_canonical_epochs {
            let (keys, hashes) = self.read_epoch_hashes(&self.created_by_epoch, epoch)?;
            keys_to_remove_created.extend(keys);
            if has_adopted_discontinuity {
                discontinuity_candidates.extend(hashes);
            }
        }

        let mut surviving_roots: Vec<Hash> = kept_canonical_latest.keys().copied().collect();
        surviving_roots.extend(side_roots.iter().copied());
        surviving_roots.sort_unstable();
        surviving_roots.dedup();

        if has_adopted_discontinuity
            && (!discontinuity_candidates.is_empty() || !to_delete.is_empty())
        {
            let live_set = self.reachable_from_roots(&surviving_roots)?;
            let before_len = to_delete.len();
            to_delete.retain(|h| !live_set.contains(h));
            skipped_resurrected += (before_len - to_delete.len()) as u64;
            for hash in discontinuity_candidates {
                if !live_set.contains(&hash) {
                    to_delete.insert(hash);
                }
            }
        }

        let needs_exact_utxo_check = has_adopted_discontinuity
            || !side_roots.is_empty()
            || prunable_retire_epochs
                .iter()
                .any(|&(_, is_rewind)| is_rewind);
        let mut delete_vec: Vec<Hash> = to_delete.into_iter().collect();
        delete_vec.sort_unstable();
        let deleted_nodes = self.delete_nodes_batched(
            &delete_vec,
            needs_exact_utxo_check.then_some(surviving_roots.as_slice()),
        )?;

        // Atomically commit metadata cleanup.
        let new_min_retained = self.min_retained_epoch.max(min_retained_epoch);
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        for &(epoch, root) in &dropped_canonical_epochs {
            batch.remove(&self.epochs, encode_epoch_key(epoch));
            if root != EMPTY_ROOT
                && !kept_canonical_latest.contains_key(&root)
                && !side_roots.contains(&root)
            {
                batch.remove(&self.roots, root.as_slice());
            }
        }
        for key in rewind_epochs_to_remove {
            batch.remove(&self.epochs, key);
        }
        for key in keys_to_remove_created {
            batch.remove(&self.created_by_epoch, key);
        }
        for key in keys_to_remove_retired {
            batch.remove(&self.retired_by_epoch, key);
        }
        for (epoch, deferred) in kept_side_tombstones {
            for (chunk_idx, chunk) in deferred.chunks(HASH_CHUNK_LEN).enumerate() {
                batch.insert(
                    &self.retired_by_epoch,
                    encode_epoch_chunk_key(epoch, chunk_idx as u32),
                    encode_hash_chunk(chunk),
                );
            }
        }
        batch.insert(
            &self.meta,
            META_MIN_RETAINED_EPOCH,
            new_min_retained.to_le_bytes(),
        );
        batch
            .commit()
            .map_err(|e| fjall_err("prune_before_epoch meta", e))?;
        self.min_retained_epoch = new_min_retained;

        Ok(PruneStats {
            deleted_nodes,
            skipped_resurrected,
            dropped_epochs: dropped_canonical_epochs.len() as u64,
            deleted_hashes: delete_vec,
        })
    }

    /// Retains exactly the intersection of currently retained roots with `keep`
    /// (plus `EMPTY_ROOT`), deleting every unreferenced node across dropped
    /// prefixes, interior holes, and dropped side roots.
    pub fn retain_roots(&mut self, keep: &HashSet<Hash>) -> Result<RetainStats, String> {
        let mut current_roots: HashMap<Hash, RootEntry> = HashMap::new();
        for item in self.roots.iter() {
            let (k, v) = item
                .into_inner()
                .map_err(|e| fjall_err("retain iter roots", e))?;
            if k.len() == 32 {
                current_roots.insert(
                    k.as_ref().try_into().unwrap(),
                    decode_root_value(v.as_ref())?,
                );
            }
        }

        let mut not_retained: Vec<Hash> = keep
            .iter()
            .copied()
            .filter(|r| *r != EMPTY_ROOT && !current_roots.contains_key(r))
            .collect();
        not_retained.sort_unstable();

        let mut total_deleted = 0u64;
        let mut deleted_hashes: Vec<Hash> = Vec::new();

        // Step 1: Drop unkept side-branch roots and record their candidate nodes.
        let mut dropped_side_roots: Vec<(Hash, u64)> = Vec::new();
        let mut kept_side_roots: Vec<Hash> = Vec::new();
        for (&root, entry) in &current_roots {
            if entry.flags == ROOT_FLAG_SIDE {
                if keep.contains(&root) {
                    kept_side_roots.push(root);
                } else {
                    dropped_side_roots.push((root, entry.latest_epoch));
                }
            }
        }

        let mut side_delete_candidates: Vec<(Hash, u64)> = Vec::new();
        let mut side_keys_to_remove: Vec<[u8; 36]> = Vec::new();
        for &(root, side_epoch) in &dropped_side_roots {
            let (keys, hashes) = self.read_side_hashes(&root)?;
            side_keys_to_remove.extend(keys);
            for hash in hashes {
                side_delete_candidates.push((hash, side_epoch));
            }
        }
        if !dropped_side_roots.is_empty() {
            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for &(root, _) in &dropped_side_roots {
                batch.remove(&self.roots, root.as_slice());
            }
            for key in side_keys_to_remove {
                batch.remove(&self.side_created, key);
            }
            batch
                .commit()
                .map_err(|e| fjall_err("retain drop side roots", e))?;
        }

        // Step 2: Canonical prefix prune up to oldest kept canonical epoch.
        let all_epochs = self.read_all_epochs()?;
        let canonical_epochs: Vec<(u64, EpochEntry)> = all_epochs
            .iter()
            .filter(|(_, e)| e.kind != EPOCH_KIND_REWIND)
            .map(|(&k, &v)| (k, v))
            .collect();

        // For each root hash that appears in canonical_epochs and is in `keep`,
        // we only need to keep its latest canonical epoch (earlier duplicates
        // can be dropped).
        let mut latest_kept_epoch_by_root: HashMap<Hash, u64> = HashMap::new();
        for &(epoch, entry) in &canonical_epochs {
            if entry.root != EMPTY_ROOT && keep.contains(&entry.root) {
                latest_kept_epoch_by_root.insert(entry.root, epoch);
            }
        }
        let kept_epoch_ids: HashSet<u64> = latest_kept_epoch_by_root.values().copied().collect();

        if let Some(&min_kept_epoch) = kept_epoch_ids.iter().min() {
            let prune_stats = self.prune_before_epoch(min_kept_epoch)?;
            total_deleted += prune_stats.deleted_nodes;
            deleted_hashes.extend(prune_stats.deleted_hashes);
        } else if !canonical_epochs.is_empty() {
            // Every canonical root was dropped (e.g. only EMPTY_ROOT remains).
            let max_epoch = canonical_epochs.last().unwrap().0;
            let mut to_delete: HashSet<Hash> = HashSet::new();
            let mut remove_epoch_keys = Vec::new();
            let mut remove_created_keys = Vec::new();
            let mut remove_retired_keys = Vec::new();
            let side_protected = if kept_side_roots.is_empty() {
                HashSet::new()
            } else {
                self.reachable_from_roots(&kept_side_roots)?
            };
            for (&epoch, _) in &all_epochs {
                remove_epoch_keys.push(encode_epoch_key(epoch));
                let (ck, ch) = self.read_epoch_hashes(&self.created_by_epoch, epoch)?;
                remove_created_keys.extend(ck);
                for h in ch {
                    if !side_protected.contains(&h) {
                        to_delete.insert(h);
                    }
                }
                let (rk, rh) = self.read_epoch_hashes(&self.retired_by_epoch, epoch)?;
                remove_retired_keys.extend(rk);
                for h in rh {
                    if !side_protected.contains(&h) {
                        to_delete.insert(h);
                    }
                }
            }
            let mut del_vec: Vec<Hash> = to_delete.into_iter().collect();
            del_vec.sort_unstable();
            total_deleted += self.delete_nodes_batched(&del_vec, Some(&kept_side_roots))?;
            deleted_hashes.extend(del_vec);
            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for k in remove_epoch_keys {
                batch.remove(&self.epochs, k);
            }
            for k in remove_created_keys {
                batch.remove(&self.created_by_epoch, k);
            }
            for k in remove_retired_keys {
                batch.remove(&self.retired_by_epoch, k);
            }
            for (_, entry) in &canonical_epochs {
                if entry.root != EMPTY_ROOT && !kept_side_roots.contains(&entry.root) {
                    batch.remove(&self.roots, entry.root.as_slice());
                }
            }
            let new_min = self.min_retained_epoch.max(max_epoch + 1);
            batch.insert(&self.meta, META_MIN_RETAINED_EPOCH, new_min.to_le_bytes());
            batch
                .commit()
                .map_err(|e| fjall_err("retain drop all canonical", e))?;
            self.min_retained_epoch = new_min;
        }

        // Step 3: Clean up any interior dropped canonical holes (e.g. E1 kept, E2 dropped, E3 kept).
        let remaining_epochs = self.read_all_epochs()?;
        let remaining_canonical: Vec<(u64, EpochEntry)> = remaining_epochs
            .iter()
            .filter(|(_, e)| e.kind != EPOCH_KIND_REWIND)
            .map(|(&k, &v)| (k, v))
            .collect();

        let has_interior_drops = remaining_canonical
            .iter()
            .any(|(epoch, _)| !kept_epoch_ids.contains(epoch));

        if has_interior_drops {
            let (hole_deleted, hole_hashes) =
                self.prune_interior_holes(&remaining_canonical, &kept_epoch_ids, &kept_side_roots)?;
            total_deleted += hole_deleted;
            deleted_hashes.extend(hole_hashes);
        }

        // Step 4: Clean up exclusively-created nodes from dropped side roots.
        if !side_delete_candidates.is_empty() {
            let mut remaining_roots: Vec<Hash> = self.list_retained_roots()?;
            remaining_roots.retain(|r| *r != EMPTY_ROOT);
            let mut to_delete: Vec<Hash> = Vec::new();
            let mut ambiguous: Vec<Hash> = Vec::new();
            for (hash, side_epoch) in side_delete_candidates {
                let Some(bytes) = self
                    .nodes
                    .get(hash.as_slice())
                    .map_err(|e| fjall_err("retain side node read", e))?
                else {
                    continue;
                };
                let last_written = read_last_written_epoch(bytes.as_ref())?;
                if last_written == side_epoch {
                    if remaining_roots.is_empty() {
                        to_delete.push(hash);
                    } else {
                        ambiguous.push(hash);
                    }
                }
            }
            if !ambiguous.is_empty() {
                let live = self.reachable_from_roots(&remaining_roots)?;
                for hash in ambiguous {
                    if !live.contains(&hash) {
                        to_delete.push(hash);
                    }
                }
            }
            to_delete.sort_unstable();
            to_delete.dedup();
            total_deleted += self.delete_nodes_batched(&to_delete, Some(&remaining_roots))?;
            deleted_hashes.extend(to_delete);
        }

        Ok(RetainStats {
            not_retained,
            deleted_nodes: total_deleted,
            deleted_hashes,
        })
    }

    fn prune_interior_holes(
        &self,
        remaining_canonical: &[(u64, EpochEntry)],
        kept_epoch_ids: &HashSet<u64>,
        kept_side_roots: &[Hash],
    ) -> Result<(u64, Vec<Hash>), String> {
        let side_protected = if kept_side_roots.is_empty() {
            HashSet::new()
        } else {
            self.reachable_from_roots(kept_side_roots)?
        };

        let mut deleted_total = 0u64;
        let mut deleted_hashes: Vec<Hash> = Vec::new();
        let mut retired_before: HashSet<Hash> = HashSet::new();
        let mut idx = 0usize;

        while idx < remaining_canonical.len() {
            let (epoch, entry) = remaining_canonical[idx];
            if kept_epoch_ids.contains(&epoch) {
                let (_, ret) = self.read_epoch_hashes(&self.retired_by_epoch, epoch)?;
                retired_before.extend(ret);
                idx += 1;
                continue;
            }
            // Collect a contiguous run of dropped canonical epochs `remaining_canonical[idx..end]`.
            let gap_start = idx;
            while idx < remaining_canonical.len()
                && !kept_epoch_ids.contains(&remaining_canonical[idx].0)
            {
                idx += 1;
            }
            let gap_end = idx;
            let dropped_slice = &remaining_canonical[gap_start..gap_end];
            let right_kept = remaining_canonical.get(gap_end).copied();

            // Check if any epoch in the gap, `right_kept`, or any later surviving
            // canonical epoch is `EPOCH_KIND_ADOPTED` (since `adopt_root` reuses
            // existing nodes without bumping `last_written_epoch`).
            let gap_has_adopted = dropped_slice
                .iter()
                .any(|(_, e)| e.kind == EPOCH_KIND_ADOPTED);
            let has_adopted = remaining_canonical[gap_start..]
                .iter()
                .any(|(_, e)| e.kind == EPOCH_KIND_ADOPTED);

            let mut first_created_in_gap: HashMap<Hash, u64> = HashMap::new();
            let mut last_created_in_gap: HashMap<Hash, u64> = HashMap::new();
            let mut first_retired_in_gap: HashMap<Hash, u64> = HashMap::new();
            let mut last_retired_in_gap: HashMap<Hash, u64> = HashMap::new();
            let mut created_in_dropped: HashSet<Hash> = HashSet::new();
            let mut remove_epoch_keys: Vec<[u8; 8]> = Vec::new();
            let mut remove_created_keys: Vec<[u8; 12]> = Vec::new();
            let mut remove_retired_keys: Vec<[u8; 12]> = Vec::new();
            let mut dropped_roots: Vec<Hash> = Vec::new();

            for &(e_d, e_entry) in dropped_slice {
                remove_epoch_keys.push(encode_epoch_key(e_d));
                if e_entry.root != EMPTY_ROOT && !kept_side_roots.contains(&e_entry.root) {
                    dropped_roots.push(e_entry.root);
                }
                let (ck, ch) = self.read_epoch_hashes(&self.created_by_epoch, e_d)?;
                remove_created_keys.extend(ck);
                for h in ch {
                    created_in_dropped.insert(h);
                    first_created_in_gap.entry(h).or_insert(e_d);
                    last_created_in_gap.insert(h, e_d);
                }
                let (rk, rh) = self.read_epoch_hashes(&self.retired_by_epoch, e_d)?;
                remove_retired_keys.extend(rk);
                for h in rh {
                    first_retired_in_gap.entry(h).or_insert(e_d);
                    last_retired_in_gap.insert(h, e_d);
                }
            }

            let mut right_created_keys = Vec::new();
            let mut right_retired_keys = Vec::new();
            if let Some((e_right, _)) = right_kept {
                let (ck, ch) = self.read_epoch_hashes(&self.created_by_epoch, e_right)?;
                right_created_keys = ck;
                for h in ch {
                    first_created_in_gap.entry(h).or_insert(e_right);
                    last_created_in_gap.insert(h, e_right);
                }
                let (rk, rh) = self.read_epoch_hashes(&self.retired_by_epoch, e_right)?;
                right_retired_keys = rk;
                for h in rh {
                    first_retired_in_gap.entry(h).or_insert(e_right);
                    last_retired_in_gap.insert(h, e_right);
                }
            }

            let is_live_at_left = |h: &Hash| -> bool {
                match (first_retired_in_gap.get(h), first_created_in_gap.get(h)) {
                    (Some(_), None) => true,
                    (Some(&fr), Some(&fc)) => fr < fc,
                    _ => false,
                }
            };
            let is_live_at_right = |h: &Hash| -> bool {
                match (last_created_in_gap.get(h), last_retired_in_gap.get(h)) {
                    (Some(_), None) => true,
                    (Some(&lc), Some(&lr)) => lc > lr,
                    _ => false,
                }
            };

            let mut surviving_roots: Vec<Hash> = remaining_canonical
                .iter()
                .filter(|(e, _)| kept_epoch_ids.contains(e))
                .map(|(_, entry)| entry.root)
                .filter(|r| *r != EMPTY_ROOT)
                .collect();
            surviving_roots.extend(kept_side_roots.iter().copied());
            surviving_roots.sort_unstable();
            surviving_roots.dedup();

            let mut to_delete: HashSet<Hash> = HashSet::new();
            if has_adopted || right_kept.is_none() {
                // Rare discontinuity or dropped suffix: exact reachability against remaining kept roots.
                let live_set = self.reachable_from_roots(&surviving_roots)?;
                for &h in &created_in_dropped {
                    if !live_set.contains(&h) {
                        to_delete.insert(h);
                    }
                }
            } else {
                // Fast O(gap) interior hole deletion without full trie scan!
                // A node can be deleted iff it was NOT live at `left_kept` (i.e. not
                // retired before its first creation in the gap), NOT live at
                // `right_kept`, NOT live in any earlier kept epoch (`retired_before`),
                // NOT pinned by a kept side root, and NOT resurrected after the gap.
                for &h in &created_in_dropped {
                    if side_protected.contains(&h)
                        || retired_before.contains(&h)
                        || is_live_at_left(&h)
                        || is_live_at_right(&h)
                    {
                        continue;
                    }
                    let Some(&e_c) = last_created_in_gap.get(&h) else {
                        continue;
                    };
                    let Some(bytes) = self
                        .nodes
                        .get(h.as_slice())
                        .map_err(|e| fjall_err("hole node read", e))?
                    else {
                        continue;
                    };
                    let last_written = read_last_written_epoch(bytes.as_ref())?;
                    if last_written == e_c {
                        to_delete.insert(h);
                    }
                }
            }

            let mut del_vec: Vec<Hash> = to_delete.iter().copied().collect();
            del_vec.sort_unstable();
            deleted_total += self.delete_nodes_batched(&del_vec, Some(&surviving_roots))?;
            deleted_hashes.extend(del_vec);

            // Merge surviving gap metadata into `right_kept` so future prunes & rewinds stay exact.
            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for k in remove_epoch_keys {
                batch.remove(&self.epochs, k);
            }
            for k in remove_created_keys {
                batch.remove(&self.created_by_epoch, k);
            }
            for k in remove_retired_keys {
                batch.remove(&self.retired_by_epoch, k);
            }
            for r in dropped_roots {
                if !remaining_canonical
                    .iter()
                    .any(|(e, en)| kept_epoch_ids.contains(e) && en.root == r)
                {
                    batch.remove(&self.roots, r.as_slice());
                }
            }

            if let Some((e_right, right_entry)) = right_kept {
                if gap_has_adopted && right_entry.kind != EPOCH_KIND_ADOPTED {
                    batch.insert(
                        &self.epochs,
                        encode_epoch_key(e_right),
                        encode_epoch_value(EpochEntry {
                            kind: EPOCH_KIND_ADOPTED,
                            root: right_entry.root,
                            rewind_target_epoch: 0,
                        }),
                    );
                }
                for k in right_created_keys {
                    batch.remove(&self.created_by_epoch, k);
                }
                for k in right_retired_keys {
                    batch.remove(&self.retired_by_epoch, k);
                }
                let mut all_touched: HashSet<Hash> =
                    HashSet::with_capacity(first_created_in_gap.len() + first_retired_in_gap.len());
                all_touched.extend(first_created_in_gap.keys().copied());
                all_touched.extend(first_retired_in_gap.keys().copied());

                let mut merged_created: Vec<Hash> = Vec::new();
                let mut merged_retired: Vec<Hash> = Vec::new();
                for h in all_touched {
                    if to_delete.contains(&h) {
                        continue;
                    }
                    let live_left = is_live_at_left(&h);
                    let live_right = is_live_at_right(&h);
                    if live_right && (has_adopted || !live_left) {
                        merged_created.push(h);
                    } else if !live_right {
                        merged_retired.push(h);
                    }
                }
                merged_created.sort_unstable();
                for (chunk_idx, chunk) in merged_created.chunks(HASH_CHUNK_LEN).enumerate() {
                    batch.insert(
                        &self.created_by_epoch,
                        encode_epoch_chunk_key(e_right, chunk_idx as u32),
                        encode_hash_chunk(chunk),
                    );
                }

                merged_retired.sort_unstable();
                for (chunk_idx, chunk) in merged_retired.chunks(HASH_CHUNK_LEN).enumerate() {
                    batch.insert(
                        &self.retired_by_epoch,
                        encode_epoch_chunk_key(e_right, chunk_idx as u32),
                        encode_hash_chunk(chunk),
                    );
                }
                retired_before.extend(merged_retired);
            }
            let _ = entry;
            batch
                .commit()
                .map_err(|e| fjall_err("prune interior holes", e))?;
        }

        Ok((deleted_total, deleted_hashes))
    }
}
