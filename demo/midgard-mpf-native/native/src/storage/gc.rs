use std::collections::{HashMap, HashSet};
use std::sync::atomic::Ordering;

use fjall::PersistMode;

use super::{
    codec::*, decode_root_value, encode_epoch_value, encode_root_value, fjall_err, EpochEntry,
    KvStore, PruneStats, RetainStats, RootEntry, EPOCH_KIND_ADOPTED, EPOCH_KIND_REWIND,
    META_DURABLE_ROOT, META_MIN_RETAINED_EPOCH, META_NEXT_EPOCH, META_RECOVERY_PREFIX,
    META_TIP_EPOCH, ROOT_FLAG_CANONICAL, ROOT_FLAG_STAGED,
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
            let node = self.get_node(&hash)?.ok_or_else(|| {
                format!(
                    "LedgerNodeMissing: missing node {} under retained root",
                    crate::hex(&hash)
                )
            })?;
            if let Node::Branch { children, .. } = node {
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
        to_delete: &[(Hash, u64)],
        exact_surviving_roots: Option<&[Hash]>,
    ) -> Result<u64, String> {
        let track_utxos = self.has_utxos.load(Ordering::Relaxed);
        let mut deleted = 0u64;
        for chunk in to_delete.chunks(DELETE_BATCH_LIMIT) {
            let mut utxo_candidates: HashMap<Vec<u8>, u64> = HashMap::new();
            if track_utxos {
                for &(hash, retire_epoch) in chunk {
                    let Some(bytes) = self
                        .nodes
                        .get(hash.as_slice())
                        .map_err(|e| fjall_err("utxo gc node read", e))?
                    else {
                        continue;
                    };
                    if let Some((_, key)) = decode_leaf_epoch_and_key(bytes.as_ref())? {
                        utxo_candidates
                            .entry(key)
                            .and_modify(|e| *e = (*e).max(retire_epoch))
                            .or_insert(retire_epoch);
                    }
                }
            }

            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
            for (hash, _) in chunk {
                batch.remove(&self.nodes, hash.as_slice());
            }
            for (key, retired_at) in utxo_candidates {
                let Some(raw) = self
                    .utxos
                    .get(key.as_slice())
                    .map_err(|e| fjall_err("utxo gc read", e))?
                else {
                    continue;
                };
                let (utxo_epoch, payload) = decode_stored_utxo(raw.as_ref())?;
                // Re-inserting the same out-ref may refresh the output
                // without changing its leaf. Only an output written at or
                // after the leaf's retirement can belong to a later version.
                if exact_surviving_roots.is_some() || utxo_epoch < retired_at {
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
    /// Remove orphaned root metadata now and defer reclamation to the
    /// next prune. A rollback can reuse any node of an earlier snapshot.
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
            if entry.flags == ROOT_FLAG_STAGED {
                return Err(format!(
                    "RootNotRetained: target root {} is not retained",
                    crate::hex(&target_root)
                ));
            }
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
            let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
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
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        let mut orphaned_roots = HashSet::new();
        for (&epoch, entry) in all_epochs.range((target_epoch + 1)..) {
            batch.remove(&self.epochs, encode_epoch_key(epoch));
            for item in self.retired_by_epoch.prefix(encode_epoch_key(epoch)) {
                let key = item
                    .key()
                    .map_err(|e| fjall_err("rewind retirement keys", e))?;
                batch.remove(&self.retired_by_epoch, key);
            }
            if entry.kind != EPOCH_KIND_REWIND && entry.root != EMPTY_ROOT {
                orphaned_roots.insert(entry.root);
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
        if all_epochs.range((target_epoch + 1)..).next().is_some() {
            let rewind_epoch = next_epoch;
            next_epoch = rewind_epoch
                .checked_add(1)
                .ok_or_else(|| "KV epoch counter overflow".to_owned())?;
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

    /// Linear history has a retirement delta for each step. A rewind,
    /// a removed interior epoch, a side fork or a snapshot jump can share
    /// nodes without a matching delta. Only those cuts need a full walk.
    fn prune(
        &mut self,
        min_epoch: u64,
        requested: Option<&HashSet<Hash>>,
    ) -> Result<(PruneStats, Vec<Hash>), String> {
        let epochs = self.read_all_epochs()?;
        let mut roots = HashMap::new();
        for item in self.roots.iter() {
            let (key, value) = item.into_inner().map_err(|e| fjall_err("prune roots", e))?;
            let root: Hash = key.as_ref().try_into().map_err(|_| "Invalid root key")?;
            roots.insert(root, decode_root_value(value.as_ref())?);
        }
        let mut missing = Vec::new();
        if let Some(keep) = requested {
            missing.extend(keep.iter().copied().filter(|r| {
                *r != EMPTY_ROOT && roots.get(r).is_none_or(|e| e.flags == ROOT_FLAG_STAGED)
            }));
            missing.sort_unstable();
        }
        let mut survivors = Vec::new();
        let mut dropped_roots = Vec::new();
        let mut has_side = false;
        let mut exact = false;
        for (&root, entry) in &roots {
            let canonical = entry.flags == ROOT_FLAG_CANONICAL;
            let keep = entry.flags != ROOT_FLAG_STAGED
                && (!canonical || entry.latest_epoch >= min_epoch)
                && requested.is_none_or(|set| set.contains(&root));
            if keep {
                survivors.push(root);
                has_side |= !canonical;
            } else {
                dropped_roots.push(root);
                exact |= !canonical;
            }
        }

        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        let has_jump = epochs
            .values()
            .skip(1)
            .any(|e| e.kind == EPOCH_KIND_ADOPTED);
        // A surviving hash may carry the write epoch of a rolled-back
        // promotion. Until the retention window passes that fork, a later
        // prefix prune cannot use its timestamp to infer resurrection.
        let rewind_target = epochs
            .values()
            .filter(|e| e.kind == EPOCH_KIND_REWIND)
            .map(|e| e.rewind_target_epoch)
            .max();
        let mut first = None;
        let mut gap = false;
        let mut dropped = 0;
        let mut retirements = Vec::new();
        for (&epoch, entry) in &epochs {
            if entry.kind == EPOCH_KIND_REWIND {
                exact = true;
                batch.remove(&self.epochs, encode_epoch_key(epoch));
                continue;
            }
            let keep = epoch >= min_epoch
                && requested.is_none_or(|set| {
                    (entry.root == EMPTY_ROOT && self.tip_epoch == epoch)
                        || (set.contains(&entry.root)
                            && roots
                                .get(&entry.root)
                                .is_some_and(|e| e.latest_epoch == epoch))
                });
            if !keep {
                dropped += 1;
                gap |= first.is_some();
                batch.remove(&self.epochs, encode_epoch_key(epoch));
            } else if first.is_none() {
                first = Some(epoch);
            } else if gap || Some(epoch) == rewind_target {
                // Mark the discontinuity for future prefix prunes.
                exact = true;
                batch.insert(
                    &self.epochs,
                    encode_epoch_key(epoch),
                    encode_epoch_value(EpochEntry {
                        kind: EPOCH_KIND_ADOPTED,
                        ..*entry
                    }),
                );
            } else {
                continue;
            }
            if keep {
                gap = false;
            }
            let (keys, hashes) = self.read_epoch_hashes(&self.retired_by_epoch, epoch)?;
            for key in keys {
                batch.remove(&self.retired_by_epoch, key);
            }
            if !exact && !hashes.is_empty() {
                retirements.push((epoch, hashes));
            }
        }
        // A later adoption can reuse a retired leaf without rewriting it.
        exact |= gap
            || ((dropped > 0 || !retirements.is_empty()) && (has_side || has_jump))
            || (requested.is_some() && first.is_none());
        let mut skipped_resurrected = 0u64;
        let mut deleted_hashes = Vec::new();
        if exact {
            // A node can outlive its creation epoch through several overlapping
            // roots. Compare against the actual stored keys, not a birth index.
            let live = self.reachable_from_roots(&survivors)?;
            for item in self.nodes.iter() {
                let key = item.key().map_err(|e| fjall_err("prune node keys", e))?;
                let hash: Hash = key.as_ref().try_into().map_err(|_| "Invalid node key")?;
                if !live.contains(&hash) {
                    deleted_hashes.push((hash, 0));
                }
            }
        } else {
            use rayon::prelude::*;
            for (epoch, hashes) in retirements {
                let check =
                    |hash: &Hash| -> Result<Option<(Hash, u64)>, String> {
                        let Some(bytes) = self
                            .nodes
                            .get(hash.as_slice())
                            .map_err(|e| fjall_err("prune node header read", e))?
                        else {
                            return Ok(None);
                        };
                        Ok((read_last_written_epoch(bytes.as_ref())? < epoch)
                            .then_some((*hash, epoch)))
                    };
                let candidates = if hashes.len() >= 256 {
                    hashes
                        .par_iter()
                        .map(check)
                        .collect::<Result<Vec<_>, _>>()?
                } else {
                    hashes.iter().map(check).collect::<Result<Vec<_>, _>>()?
                };
                skipped_resurrected += candidates.iter().filter(|h| h.is_none()).count() as u64;
                deleted_hashes.extend(candidates.into_iter().flatten());
            }
            deleted_hashes.sort_unstable();
            deleted_hashes.dedup();
        }
        for root in dropped_roots {
            batch.remove(&self.roots, root.as_slice());
        }
        let watermark = if requested.is_some() {
            first.unwrap_or(self.next_epoch)
        } else {
            min_epoch
        };
        let new_min = self.min_retained_epoch.max(watermark);
        batch.insert(&self.meta, META_MIN_RETAINED_EPOCH, new_min.to_le_bytes());
        batch.commit().map_err(|e| fjall_err("prune metadata", e))?;
        self.min_retained_epoch = new_min;
        // A crash during batched deletion may strand bytes, but must never
        // leave a published root pointing at a partially deleted trie.
        let deleted_nodes =
            self.delete_nodes_batched(&deleted_hashes, exact.then_some(survivors.as_slice()))?;
        Ok((
            PruneStats {
                deleted_nodes,
                skipped_resurrected,
                dropped_epochs: dropped,
                deleted_hashes: deleted_hashes.into_iter().map(|(hash, _)| hash).collect(),
            },
            missing,
        ))
    }

    pub fn prune_before_epoch(&mut self, min_retained_epoch: u64) -> Result<PruneStats, String> {
        if self.tip_epoch > 0 && min_retained_epoch > self.tip_epoch {
            return Err(format!(
                "KV prune_before_epoch {min_retained_epoch} exceeds active tip epoch {}",
                self.tip_epoch
            ));
        }
        self.prune(min_retained_epoch, None).map(|(stats, _)| stats)
    }

    pub fn retain_roots(&mut self, keep: &HashSet<Hash>) -> Result<RetainStats, String> {
        let (stats, not_retained) = self.prune(0, Some(keep))?;
        Ok(RetainStats {
            not_retained,
            deleted_nodes: stats.deleted_nodes,
            deleted_hashes: stats.deleted_hashes,
        })
    }
}
