use std::{
    collections::{BTreeMap, HashMap, HashSet},
    path::{Path, PathBuf},
    sync::{
        atomic::{AtomicBool, Ordering},
        Arc,
    },
    time::Instant,
};

use fjall::{Database, Keyspace, KeyspaceCreateOptions, PersistMode};
use rayon::prelude::*;

use crate::{Hash, Node, EMPTY_ROOT};

pub(crate) mod codec;
mod gc;

use codec::*;

pub(crate) const HASH_CHUNK_LEN: usize = 4_096;

pub(crate) const EPOCH_KIND_PROMOTED: u8 = 1;
pub(crate) const EPOCH_KIND_REWIND: u8 = 2;
pub(crate) const EPOCH_KIND_ADOPTED: u8 = 3;

pub(crate) const ROOT_FLAG_CANONICAL: u8 = 1;
pub(crate) const ROOT_FLAG_SIDE: u8 = 2;

const META_DURABLE_ROOT: &[u8] = b"durable_root";
const META_NEXT_EPOCH: &[u8] = b"next_epoch";
const META_TIP_EPOCH: &[u8] = b"tip_epoch";
const META_MIN_RETAINED_EPOCH: &[u8] = b"min_retained_epoch";
const META_RECOVERY_PREFIX: &[u8] = b"recovery:";

#[derive(Clone, Debug)]
pub struct PromoteStats {
    pub epoch: u64,
    pub written_nodes: u32,
    pub retired_nodes: u32,
    pub duration_ns: u64,
}

#[derive(Clone, Debug)]
pub struct PruneStats {
    pub deleted_nodes: u64,
    pub skipped_resurrected: u64,
    pub dropped_epochs: u64,
    pub deleted_hashes: Vec<Hash>,
}

#[derive(Clone, Debug)]
pub struct RetainStats {
    pub not_retained: Vec<Hash>,
    pub deleted_nodes: u64,
    pub deleted_hashes: Vec<Hash>,
}

#[derive(Clone, Debug)]
pub struct StoreStats {
    pub durable_root: Option<Hash>,
    pub tip_epoch: u64,
    pub next_epoch: u64,
    pub min_retained_epoch: u64,
    pub retained_root_count: u64,
    pub disk_space_bytes: u64,
    pub node_count: u64,
    pub utxo_count: u64,
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct EpochEntry {
    pub(crate) kind: u8,
    pub(crate) root: Hash,
    /// For `EPOCH_KIND_REWIND`: the epoch of the target root that was rewound to.
    pub(crate) rewind_target_epoch: u64,
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct RootEntry {
    pub(crate) flags: u8,
    pub(crate) latest_epoch: u64,
}

pub struct KvStore {
    pub(crate) path: PathBuf,
    pub(crate) db: Database,
    pub(crate) nodes: Keyspace,
    pub(crate) utxos: Keyspace,
    pub(crate) epochs: Keyspace,
    pub(crate) roots: Keyspace,
    pub(crate) created_by_epoch: Keyspace,
    pub(crate) retired_by_epoch: Keyspace,
    pub(crate) side_created: Keyspace,
    pub(crate) meta: Keyspace,
    pub(crate) durable_root: Option<Hash>,
    pub(crate) next_epoch: u64,
    pub(crate) tip_epoch: u64,
    pub(crate) min_retained_epoch: u64,
    pub(crate) has_utxos: AtomicBool,
}

fn fjall_err(context: &str, error: impl std::fmt::Display) -> String {
    format!("Native MPF KV {context} failed: {error}")
}

fn encode_epoch_value(entry: EpochEntry) -> Vec<u8> {
    if entry.kind == EPOCH_KIND_REWIND {
        let mut out = Vec::with_capacity(41);
        out.push(entry.kind);
        out.extend_from_slice(&entry.root);
        out.extend_from_slice(&entry.rewind_target_epoch.to_le_bytes());
        out
    } else {
        let mut out = Vec::with_capacity(33);
        out.push(entry.kind);
        out.extend_from_slice(&entry.root);
        out
    }
}

fn decode_epoch_value(bytes: &[u8]) -> Result<EpochEntry, String> {
    if bytes.len() < 33 {
        return Err("KV epoch entry is truncated".to_owned());
    }
    let kind = bytes[0];
    let root: Hash = bytes[1..33].try_into().unwrap();
    let rewind_target_epoch = if kind == EPOCH_KIND_REWIND {
        if bytes.len() != 41 {
            return Err("KV rewind epoch entry length is invalid".to_owned());
        }
        u64::from_le_bytes(bytes[33..41].try_into().unwrap())
    } else {
        if bytes.len() != 33 {
            return Err("KV epoch entry length is invalid".to_owned());
        }
        0
    };
    Ok(EpochEntry {
        kind,
        root,
        rewind_target_epoch,
    })
}

pub(crate) fn encode_root_value(entry: RootEntry) -> [u8; 9] {
    let mut out = [0u8; 9];
    out[0] = entry.flags;
    out[1..9].copy_from_slice(&entry.latest_epoch.to_le_bytes());
    out
}

pub(crate) fn decode_root_value(bytes: &[u8]) -> Result<RootEntry, String> {
    if bytes.len() != 9 {
        return Err("KV root entry length is invalid".to_owned());
    }
    Ok(RootEntry {
        flags: bytes[0],
        latest_epoch: u64::from_le_bytes(bytes[1..9].try_into().unwrap()),
    })
}

fn read_u64_meta(meta: &Keyspace, key: &[u8], default: u64) -> Result<u64, String> {
    match meta.get(key).map_err(|e| fjall_err("meta read", e))? {
        Some(bytes) => {
            if bytes.len() != 8 {
                return Err("KV meta u64 value has invalid length".to_owned());
            }
            Ok(u64::from_le_bytes(bytes.as_ref().try_into().unwrap()))
        }
        None => Ok(default),
    }
}

impl KvStore {
    pub fn open(path: impl AsRef<Path>, cache_budget_bytes: u64) -> Result<Self, String> {
        let path = path.as_ref().to_path_buf();
        let fjall_cache = if cache_budget_bytes == 0 {
            4 * 1024 * 1024
        } else {
            (cache_budget_bytes / 8).clamp(8 * 1024 * 1024, 128 * 1024 * 1024)
        };
        let write_buffer = if cache_budget_bytes == 0 {
            32 * 1024 * 1024
        } else {
            (cache_budget_bytes / 4).clamp(32 * 1024 * 1024, 256 * 1024 * 1024)
        };
        let node_memtable = write_buffer.min(256 * 1024 * 1024);
        let worker_threads = std::thread::available_parallelism()
            .map(|n| n.get().clamp(2, 4))
            .unwrap_or(2);

        let db = Database::builder(&path)
            .cache_size(fjall_cache)
            .max_journaling_size(512 * 1024 * 1024)
            .worker_threads(worker_threads)
            .manual_journal_persist(true)
            .open()
            .map_err(|e| fjall_err("open", e))?;

        let nodes = db
            .keyspace("nodes", || {
                KeyspaceCreateOptions::default()
                    .max_memtable_size(node_memtable)
                    .expect_point_read_hits(true)
                    .compaction_strategy(Arc::new(fjall::compaction::Leveled::default()))
            })
            .map_err(|e| fjall_err("open nodes keyspace", e))?;
        let utxos = db
            .keyspace("utxos", || {
                KeyspaceCreateOptions::default()
                    .max_memtable_size(32 * 1024 * 1024)
                    .expect_point_read_hits(true)
            })
            .map_err(|e| fjall_err("open utxos keyspace", e))?;
        let epochs = db
            .keyspace("epochs", KeyspaceCreateOptions::default)
            .map_err(|e| fjall_err("open epochs keyspace", e))?;
        let roots = db
            .keyspace("roots", KeyspaceCreateOptions::default)
            .map_err(|e| fjall_err("open roots keyspace", e))?;
        let created_by_epoch = db
            .keyspace("created_by_epoch", || {
                KeyspaceCreateOptions::default().max_memtable_size(64 * 1024 * 1024)
            })
            .map_err(|e| fjall_err("open created_by_epoch keyspace", e))?;
        let retired_by_epoch = db
            .keyspace("retired_by_epoch", || {
                KeyspaceCreateOptions::default().max_memtable_size(64 * 1024 * 1024)
            })
            .map_err(|e| fjall_err("open retired_by_epoch keyspace", e))?;
        let side_created = db
            .keyspace("side_created", KeyspaceCreateOptions::default)
            .map_err(|e| fjall_err("open side_created keyspace", e))?;
        let meta = db
            .keyspace("meta", KeyspaceCreateOptions::default)
            .map_err(|e| fjall_err("open meta keyspace", e))?;

        let durable_root = match meta
            .get(META_DURABLE_ROOT)
            .map_err(|e| fjall_err("read durable_root", e))?
        {
            Some(bytes) => {
                if bytes.len() != 32 {
                    return Err("KV durable_root has invalid length".to_owned());
                }
                let hash: Hash = bytes.as_ref().try_into().unwrap();
                Some(hash)
            }
            None => None,
        };
        let next_epoch = read_u64_meta(&meta, META_NEXT_EPOCH, 1)?;
        let tip_epoch = read_u64_meta(&meta, META_TIP_EPOCH, 0)?;
        let min_retained_epoch = read_u64_meta(&meta, META_MIN_RETAINED_EPOCH, 0)?;
        let has_utxos = utxos.iter().next().is_some();

        Ok(Self {
            path,
            db,
            nodes,
            utxos,
            epochs,
            roots,
            created_by_epoch,
            retired_by_epoch,
            side_created,
            meta,
            durable_root,
            next_epoch,
            tip_epoch,
            min_retained_epoch,
            has_utxos: AtomicBool::new(has_utxos),
        })
    }

    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn durable_root(&self) -> Option<Hash> {
        self.durable_root
    }

    pub fn tip_epoch(&self) -> u64 {
        self.tip_epoch
    }

    pub fn next_epoch(&self) -> u64 {
        self.next_epoch
    }

    pub fn min_retained_epoch(&self) -> u64 {
        self.min_retained_epoch
    }

    pub fn get_node(&self, hash: &Hash) -> Result<Option<Node>, String> {
        let Some(bytes) = self
            .nodes
            .get(hash)
            .map_err(|e| fjall_err("node read", e))?
        else {
            return Ok(None);
        };
        let (_, node) = decode_stored_node(*hash, bytes.as_ref(), true)?;
        Ok(Some(node))
    }

    /// Reads many cold nodes in parallel across Rayon threads and authenticates
    /// every node's content hash against its key.
    pub fn get_nodes_parallel(&self, hashes: &[Hash]) -> Result<Vec<Option<Node>>, String> {
        if hashes.len() < 32 {
            return hashes.iter().map(|h| self.get_node(h)).collect();
        }
        hashes.par_iter().map(|h| self.get_node(h)).collect()
    }

    pub fn has_root(&self, root: &Hash) -> Result<bool, String> {
        if *root == EMPTY_ROOT {
            return Ok(true);
        }
        self.roots
            .contains_key(root)
            .map_err(|e| fjall_err("root check", e))
    }

    pub fn list_retained_roots(&self) -> Result<Vec<Hash>, String> {
        let mut out = Vec::new();
        for item in self.roots.iter() {
            let key = item.key().map_err(|e| fjall_err("list roots", e))?;
            if key.len() != 32 {
                return Err("KV root key length is invalid".to_owned());
            }
            out.push(key.as_ref().try_into().unwrap());
        }
        Ok(out)
    }

    pub fn get_meta(&self, key: &[u8]) -> Result<Option<Vec<u8>>, String> {
        self.meta
            .get(key)
            .map(|opt| opt.map(|v| v.as_ref().to_vec()))
            .map_err(|e| fjall_err("meta get", e))
    }

    pub fn set_meta(&self, key: &[u8], value: &[u8]) -> Result<(), String> {
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        batch.insert(&self.meta, key, value);
        batch.commit().map_err(|e| fjall_err("meta set", e))
    }

    pub fn get_utxos(&self, keys: &[Vec<u8>]) -> Result<Vec<Option<Vec<u8>>>, String> {
        let read_one = |k: &Vec<u8>| -> Result<Option<Vec<u8>>, String> {
            let Some(raw) = self.utxos.get(k).map_err(|e| fjall_err("utxo get", e))? else {
                return Ok(None);
            };
            let (_, val) = decode_stored_utxo(raw.as_ref())?;
            Ok(Some(val.to_vec()))
        };
        if keys.len() < 64 {
            keys.iter().map(read_one).collect()
        } else {
            keys.par_iter().map(read_one).collect()
        }
    }

    pub fn put_utxos(&self, entries: &[(Vec<u8>, Vec<u8>)]) -> Result<(), String> {
        if entries.is_empty() {
            return Ok(());
        }
        let epoch = self.next_epoch;
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        for (k, v) in entries {
            batch.insert(&self.utxos, k.as_slice(), encode_stored_utxo(epoch, v));
        }
        batch.commit().map_err(|e| fjall_err("utxo put", e))?;
        self.has_utxos.store(true, Ordering::Relaxed);
        Ok(())
    }

    pub fn delete_utxos(&self, keys: &[Vec<u8>]) -> Result<(), String> {
        if keys.is_empty() {
            return Ok(());
        }
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        for k in keys {
            batch.remove(&self.utxos, k.as_slice());
        }
        batch.commit().map_err(|e| fjall_err("utxo delete", e))
    }

    /// Initializes the durable root marker if not set yet, or checks consistency
    /// when already initialized.
    pub fn ensure_durable_root(&mut self, root: Hash) -> Result<(), String> {
        if let Some(existing) = self.durable_root {
            if existing == root {
                return Ok(());
            }
            if !self.has_root(&root)? {
                return Err(format!(
                    "RootNotRetained: target root {} is not retained",
                    crate::hex(&root)
                ));
            }
            self.rewind_to_root(root, None, None)?;
            return Ok(());
        }
        if root != EMPTY_ROOT && !self.has_root(&root)? {
            return Err(format!(
                "RootNotRetained: cannot initialize durable root to unretained {}",
                crate::hex(&root)
            ));
        }
        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        batch.insert(&self.meta, META_DURABLE_ROOT, root);
        batch.insert(&self.meta, META_NEXT_EPOCH, self.next_epoch.to_le_bytes());
        batch.insert(&self.meta, META_TIP_EPOCH, self.tip_epoch.to_le_bytes());
        batch
            .commit()
            .map_err(|e| fjall_err("init durable_root", e))?;
        self.durable_root = Some(root);
        Ok(())
    }

    /// Atomically persists a promoted generation's newly created reachable nodes,
    /// records its created/retired epoch indices, retains `candidate_root`, and
    /// advances `durable_root` in one synced journal batch. Zero per-child refcounts.
    pub fn promote_epoch(
        &mut self,
        base_root: Hash,
        candidate_root: Hash,
        new_nodes: &[Node],
        retired_hashes: &[Hash],
        requested_epoch: u64,
    ) -> Result<PromoteStats, String> {
        let started_at = Instant::now();
        if let Some(current) = self.durable_root {
            if current != base_root {
                return Err(format!(
                    "KV promote_epoch base root mismatch: expected={},actual={}",
                    crate::hex(&current),
                    crate::hex(&base_root)
                ));
            }
        }
        let epoch = if requested_epoch == 0 {
            self.next_epoch
        } else {
            if requested_epoch < self.next_epoch {
                return Err(format!(
                    "KV promote_epoch requested non-monotonic epoch {requested_epoch} < {}",
                    self.next_epoch
                ));
            }
            requested_epoch
        };
        let next_epoch = epoch
            .checked_add(1)
            .ok_or_else(|| "KV epoch counter overflow".to_owned())?;

        // Parallel binary encoding straight into zero-copy fjall::Slice values,
        // sorted by hash for cache-friendly sequential skiplist insertion.
        let mut encoded: Vec<(Hash, fjall::UserKey, fjall::UserValue)> = if new_nodes.len() >= 128 {
            new_nodes
                .par_iter()
                .map(|node| {
                    let h = node.hash();
                    let k = fjall::UserKey::from(h.as_slice());
                    let v = fjall::UserValue::from(encode_stored_node(node, epoch)?);
                    Ok((h, k, v))
                })
                .collect::<Result<Vec<_>, String>>()?
        } else {
            new_nodes
                .iter()
                .map(|node| {
                    let h = node.hash();
                    let k = fjall::UserKey::from(h.as_slice());
                    let v = fjall::UserValue::from(encode_stored_node(node, epoch)?);
                    Ok((h, k, v))
                })
                .collect::<Result<Vec<_>, String>>()?
        };
        if encoded.len() >= 128 {
            encoded.par_sort_unstable_by(|a, b| a.0.cmp(&b.0));
        }

        let created_chunks: Vec<([u8; 12], fjall::UserValue)> = if encoded.len() >= HASH_CHUNK_LEN {
            encoded
                .par_chunks(HASH_CHUNK_LEN)
                .enumerate()
                .map(|(chunk_idx, chunk)| {
                    let mut buf = Vec::with_capacity(chunk.len() * 32);
                    for (h, _, _) in chunk {
                        buf.extend_from_slice(h);
                    }
                    (
                        encode_epoch_chunk_key(epoch, chunk_idx as u32),
                        fjall::UserValue::from(buf),
                    )
                })
                .collect()
        } else {
            encoded
                .chunks(HASH_CHUNK_LEN)
                .enumerate()
                .map(|(chunk_idx, chunk)| {
                    let mut buf = Vec::with_capacity(chunk.len() * 32);
                    for (h, _, _) in chunk {
                        buf.extend_from_slice(h);
                    }
                    (
                        encode_epoch_chunk_key(epoch, chunk_idx as u32),
                        fjall::UserValue::from(buf),
                    )
                })
                .collect()
        };

        let retired_chunks: Vec<([u8; 12], fjall::UserValue)> =
            if retired_hashes.len() >= HASH_CHUNK_LEN {
                retired_hashes
                    .par_chunks(HASH_CHUNK_LEN)
                    .enumerate()
                    .map(|(chunk_idx, chunk)| {
                        (
                            encode_epoch_chunk_key(epoch, chunk_idx as u32),
                            fjall::UserValue::from(encode_hash_chunk(chunk)),
                        )
                    })
                    .collect()
            } else {
                retired_hashes
                    .chunks(HASH_CHUNK_LEN)
                    .enumerate()
                    .map(|(chunk_idx, chunk)| {
                        (
                            encode_epoch_chunk_key(epoch, chunk_idx as u32),
                            fjall::UserValue::from(encode_hash_chunk(chunk)),
                        )
                    })
                    .collect()
            };

        let written_nodes = u32::try_from(encoded.len())
            .map_err(|_| "KV promote_epoch written node count overflow".to_owned())?;
        let retired_nodes = u32::try_from(retired_hashes.len())
            .map_err(|_| "KV promote_epoch retired node count overflow".to_owned())?;

        let existing_side_keys = if candidate_root != EMPTY_ROOT {
            self.collect_side_chunk_keys(&candidate_root)?
        } else {
            Vec::new()
        };

        // When UTxO payloads are managed inside `self.utxos`, advance the
        // epoch header on any surviving UTxO whose leaf was rewritten at `epoch`
        // (e.g. sibling prefix split/collapse or resurrection), so deleting the
        // retired leaf hash never reclaims a still-live UTxO payload.
        let utxo_epoch_bumps: Vec<(fjall::UserKey, fjall::UserValue)> =
            if self.has_utxos.load(Ordering::Relaxed) {
                let check_leaf =
                    |node: &Node| -> Result<Option<(fjall::UserKey, fjall::UserValue)>, String> {
                        let Node::Leaf { key, .. } = node else {
                            return Ok(None);
                        };
                        let Some(raw) = self
                            .utxos
                            .get(key.as_slice())
                            .map_err(|e| fjall_err("promote utxo epoch read", e))?
                        else {
                            return Ok(None);
                        };
                        let (written_epoch, payload) = decode_stored_utxo(raw.as_ref())?;
                        if written_epoch < epoch {
                            Ok(Some((
                                fjall::UserKey::from(key.as_slice()),
                                fjall::UserValue::from(encode_stored_utxo(epoch, payload)),
                            )))
                        } else {
                            Ok(None)
                        }
                    };
                if new_nodes.len() >= 128 {
                    new_nodes
                        .par_iter()
                        .map(check_leaf)
                        .collect::<Result<Vec<_>, String>>()?
                        .into_iter()
                        .flatten()
                        .collect()
                } else {
                    new_nodes
                        .iter()
                        .map(check_leaf)
                        .collect::<Result<Vec<_>, String>>()?
                        .into_iter()
                        .flatten()
                        .collect()
                }
            } else {
                Vec::new()
            };

        let batch_cap = encoded.len()
            + created_chunks.len()
            + retired_chunks.len()
            + existing_side_keys.len()
            + utxo_epoch_bumps.len()
            + 8;
        let mut batch = fjall::OwnedWriteBatch::with_capacity(self.db.clone(), batch_cap)
            .durability(Some(PersistMode::SyncData));
        for (_, key, val) in encoded {
            batch.insert(&self.nodes, key, val);
        }
        for (key, val) in utxo_epoch_bumps {
            batch.insert(&self.utxos, key, val);
        }
        for (key, val) in created_chunks {
            batch.insert(&self.created_by_epoch, key, val);
        }
        for (key, val) in retired_chunks {
            batch.insert(&self.retired_by_epoch, key, val);
        }
        batch.insert(
            &self.epochs,
            encode_epoch_key(epoch),
            encode_epoch_value(EpochEntry {
                kind: EPOCH_KIND_PROMOTED,
                root: candidate_root,
                rewind_target_epoch: 0,
            }),
        );
        if candidate_root != EMPTY_ROOT {
            batch.insert(
                &self.roots,
                candidate_root.as_slice(),
                encode_root_value(RootEntry {
                    flags: ROOT_FLAG_CANONICAL,
                    latest_epoch: epoch,
                }),
            );
            for side_key in existing_side_keys {
                batch.remove(&self.side_created, side_key);
            }
        }
        batch.insert(&self.meta, META_DURABLE_ROOT, candidate_root);
        batch.insert(&self.meta, META_TIP_EPOCH, epoch.to_le_bytes());
        batch.insert(&self.meta, META_NEXT_EPOCH, next_epoch.to_le_bytes());
        batch.commit().map_err(|e| fjall_err("promote_epoch", e))?;

        self.durable_root = Some(candidate_root);
        self.tip_epoch = epoch;
        self.next_epoch = next_epoch;

        let duration_ns = u64::try_from(started_at.elapsed().as_nanos()).unwrap_or(u64::MAX);
        Ok(PromoteStats {
            epoch,
            written_nodes,
            retired_nodes,
            duration_ns,
        })
    }

    /// Persists a root from caller-supplied binary nodes (and optional UTxO
    /// outputs). If `move_marker` is true, advances `durable_root` to `root` as
    /// a canonical `EPOCH_KIND_ADOPTED` epoch; otherwise records `root` as a
    /// retained side root without moving `durable_root`.
    pub fn adopt_root(
        &mut self,
        root: Hash,
        supplied_nodes: &[Node],
        utxos: &[(Vec<u8>, Vec<u8>)],
        move_marker: bool,
    ) -> Result<u64, String> {
        let already_retained = self.has_root(&root)?;
        if already_retained && !move_marker && utxos.is_empty() {
            return Ok(self.tip_epoch);
        }
        if already_retained && move_marker && self.durable_root == Some(root) && utxos.is_empty() {
            return Ok(self.tip_epoch);
        }

        // Verify closure: every node reachable from `root` must either already exist in KV or be supplied.
        let mut supplied_by_hash: HashMap<Hash, &Node> =
            HashMap::with_capacity(supplied_nodes.len());
        for node in supplied_nodes {
            supplied_by_hash.insert(node.hash(), node);
        }
        let mut to_write: Vec<&Node> = Vec::new();
        if root != EMPTY_ROOT && !already_retained {
            let mut visited: HashSet<Hash> = HashSet::new();
            let mut pending = vec![root];
            while let Some(hash) = pending.pop() {
                if !visited.insert(hash) {
                    continue;
                }
                if self
                    .nodes
                    .contains_key(hash)
                    .map_err(|e| fjall_err("adopt contains_key", e))?
                {
                    continue;
                }
                let node = supplied_by_hash.get(&hash).copied().ok_or_else(|| {
                    format!(
                        "LedgerNodeMissing: node {} missing for root {}",
                        crate::hex(&hash),
                        crate::hex(&root)
                    )
                })?;
                to_write.push(node);
                if let Node::Branch { children, .. } = node {
                    for child in children.iter().flatten() {
                        pending.push(*child);
                    }
                }
            }
        }

        let epoch = self.next_epoch;
        let next_epoch = epoch
            .checked_add(1)
            .ok_or_else(|| "KV epoch counter overflow".to_owned())?;

        let mut encoded: Vec<(Hash, Vec<u8>)> = to_write
            .iter()
            .map(|node| Ok((node.hash(), encode_stored_node(node, epoch)?)))
            .collect::<Result<Vec<_>, String>>()?;
        encoded.sort_unstable_by(|a, b| a.0.cmp(&b.0));
        let created_hashes: Vec<Hash> = encoded.iter().map(|(h, _)| *h).collect();

        let mut batch = self.db.batch().durability(Some(PersistMode::SyncData));
        for (hash, bytes) in &encoded {
            batch.insert(&self.nodes, hash.as_slice(), bytes.as_slice());
        }
        if self.has_utxos.load(Ordering::Relaxed) && !to_write.is_empty() {
            let supplied_utxo_keys: HashSet<&[u8]> =
                utxos.iter().map(|(k, _)| k.as_slice()).collect();
            for node in &to_write {
                let Node::Leaf { key, .. } = node else {
                    continue;
                };
                if supplied_utxo_keys.contains(key.as_slice()) {
                    continue;
                }
                if let Some(raw) = self
                    .utxos
                    .get(key.as_slice())
                    .map_err(|e| fjall_err("adopt utxo epoch read", e))?
                {
                    let (written_epoch, payload) = decode_stored_utxo(raw.as_ref())?;
                    if written_epoch < epoch {
                        batch.insert(
                            &self.utxos,
                            key.as_slice(),
                            encode_stored_utxo(epoch, payload),
                        );
                    }
                }
            }
        }
        for (k, v) in utxos {
            batch.insert(&self.utxos, k.as_slice(), encode_stored_utxo(epoch, v));
        }

        let mut new_tip_epoch = self.tip_epoch;
        if move_marker {
            if !created_hashes.is_empty() {
                for (chunk_idx, chunk) in created_hashes.chunks(HASH_CHUNK_LEN).enumerate() {
                    let key = encode_epoch_chunk_key(epoch, chunk_idx as u32);
                    batch.insert(&self.created_by_epoch, key, encode_hash_chunk(chunk));
                }
            }
            if root != EMPTY_ROOT || !already_retained {
                batch.insert(
                    &self.epochs,
                    encode_epoch_key(epoch),
                    encode_epoch_value(EpochEntry {
                        kind: EPOCH_KIND_ADOPTED,
                        root,
                        rewind_target_epoch: 0,
                    }),
                );
                if root != EMPTY_ROOT {
                    batch.insert(
                        &self.roots,
                        root.as_slice(),
                        encode_root_value(RootEntry {
                            flags: ROOT_FLAG_CANONICAL,
                            latest_epoch: epoch,
                        }),
                    );
                }
                new_tip_epoch = epoch;
            }
            batch.insert(&self.meta, META_DURABLE_ROOT, root);
            batch.insert(&self.meta, META_TIP_EPOCH, new_tip_epoch.to_le_bytes());
            batch.insert(&self.meta, META_NEXT_EPOCH, next_epoch.to_le_bytes());
        } else if root != EMPTY_ROOT && !already_retained {
            for (chunk_idx, chunk) in created_hashes.chunks(HASH_CHUNK_LEN).enumerate() {
                let key = encode_side_chunk_key(&root, chunk_idx as u32);
                batch.insert(&self.side_created, key, encode_hash_chunk(chunk));
            }
            batch.insert(
                &self.roots,
                root.as_slice(),
                encode_root_value(RootEntry {
                    flags: ROOT_FLAG_SIDE,
                    latest_epoch: epoch,
                }),
            );
            batch.insert(&self.meta, META_NEXT_EPOCH, next_epoch.to_le_bytes());
        }

        batch.commit().map_err(|e| fjall_err("adopt_root", e))?;
        if !utxos.is_empty() {
            self.has_utxos.store(true, Ordering::Relaxed);
        }
        if move_marker {
            self.durable_root = Some(root);
            self.tip_epoch = new_tip_epoch;
            self.next_epoch = next_epoch;
        } else if root != EMPTY_ROOT && !already_retained {
            self.next_epoch = next_epoch;
        }
        Ok(if move_marker { new_tip_epoch } else { epoch })
    }

    pub fn stats(&self) -> Result<StoreStats, String> {
        let retained_root_count = self.roots.len().map_err(|e| fjall_err("roots len", e))? as u64;
        let node_count = self.nodes.len().map_err(|e| fjall_err("nodes len", e))? as u64;
        let utxo_count = self.utxos.len().map_err(|e| fjall_err("utxos len", e))? as u64;
        let disk_space_bytes = self
            .db
            .disk_space()
            .map_err(|e| fjall_err("disk_space", e))?;
        Ok(StoreStats {
            durable_root: self.durable_root,
            tip_epoch: self.tip_epoch,
            next_epoch: self.next_epoch,
            min_retained_epoch: self.min_retained_epoch,
            retained_root_count,
            disk_space_bytes,
            node_count,
            utxo_count,
        })
    }

    /// Reads all node hashes currently present in `nodes` (for tests and audits).
    pub fn list_all_node_hashes(&self) -> Result<HashSet<Hash>, String> {
        let mut out = HashSet::new();
        for item in self.nodes.iter() {
            let key = item.key().map_err(|e| fjall_err("list nodes", e))?;
            if key.len() == 32 {
                out.insert(key.as_ref().try_into().unwrap());
            }
        }
        Ok(out)
    }

    pub fn flush(&self) -> Result<(), String> {
        self.db
            .persist(PersistMode::SyncData)
            .map_err(|e| fjall_err("persist", e))
    }

    pub(crate) fn read_all_epochs(&self) -> Result<BTreeMap<u64, EpochEntry>, String> {
        let mut out = BTreeMap::new();
        for item in self.epochs.iter() {
            let (k, v) = item.into_inner().map_err(|e| fjall_err("iter epochs", e))?;
            out.insert(
                decode_epoch_key(k.as_ref())?,
                decode_epoch_value(v.as_ref())?,
            );
        }
        Ok(out)
    }

    pub(crate) fn read_epoch_hashes(
        &self,
        keyspace: &Keyspace,
        epoch: u64,
    ) -> Result<(Vec<[u8; 12]>, Vec<Hash>), String> {
        let prefix = encode_epoch_key(epoch);
        let mut keys = Vec::new();
        let mut hashes = Vec::new();
        for item in keyspace.prefix(prefix) {
            let (k, v) = item
                .into_inner()
                .map_err(|e| fjall_err("iter epoch chunks", e))?;
            if k.len() == 12 {
                keys.push(k.as_ref().try_into().unwrap());
            }
            hashes.extend(decode_hash_chunk(v.as_ref())?);
        }
        Ok((keys, hashes))
    }

    pub(crate) fn collect_side_chunk_keys(&self, root: &Hash) -> Result<Vec<[u8; 36]>, String> {
        let mut keys = Vec::new();
        for item in self.side_created.prefix(root.as_slice()) {
            let k = item
                .key()
                .map_err(|e| fjall_err("iter side chunk keys", e))?;
            if k.len() == 36 {
                keys.push(k.as_ref().try_into().unwrap());
            }
        }
        Ok(keys)
    }

    pub(crate) fn read_side_hashes(
        &self,
        root: &Hash,
    ) -> Result<(Vec<[u8; 36]>, Vec<Hash>), String> {
        let mut keys = Vec::new();
        let mut hashes = Vec::new();
        for item in self.side_created.prefix(root.as_slice()) {
            let (k, v) = item
                .into_inner()
                .map_err(|e| fjall_err("iter side chunks", e))?;
            if k.len() == 36 {
                keys.push(k.as_ref().try_into().unwrap());
            }
            hashes.extend(decode_hash_chunk(v.as_ref())?);
        }
        Ok((keys, hashes))
    }
}

/// Offline helper for `--inspect-root <path>`: opens a (copy of a) KV directory
/// and returns its durable root hash.
pub fn inspect_db_root(path: impl AsRef<Path>) -> Result<Option<Hash>, String> {
    let store = KvStore::open(path, 0)?;
    Ok(store.durable_root())
}

#[cfg(test)]
mod tests;
