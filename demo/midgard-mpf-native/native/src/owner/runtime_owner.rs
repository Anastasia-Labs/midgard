use std::{collections::HashSet, path::PathBuf};

use super::*;
use crate::{
    storage::{ChildDelta, KvStore, PromoteStats, PruneStats, RetainStats, StoreStats},
    witness::{prove_witness, WitnessMode, WitnessResult},
    working_tree::WorkingTree,
};

pub(super) struct RuntimeGeneration {
    pub(super) base_root: Hash,
    pub(super) arena: Option<Arena>,
    pub(super) working_tree: Option<WorkingTree>,
    pub(super) candidate_root: Option<Hash>,
    pub(super) generated_bytes: usize,
    pub(super) prepared_ids: Option<Vec<usize>>,
    pub(super) prefix: Vec<ChildDelta>,
}

impl RuntimeGeneration {
    /// Seal the preceding header on the fork, without publishing it. A
    /// fresh tree can apply a whole child in parallel without an undo log.
    fn start_child(&mut self, cache: &mut NodeCache) -> Result<(), String> {
        let root = self
            .candidate_root
            .ok_or("A continuation requires an applied parent")?;
        if self.prefix.len() + usize::from(self.working_tree.is_some()) >= MAX_RETAINED_PROMOTIONS {
            return Err("Architecture G append exceeds the header limit".into());
        }
        // After a refusal this root already lives in the prefix.
        if let Some(tree) = self.working_tree.take() {
            self.candidate_root = None;
            let (nodes, retired) = tree.into_delta()?;
            self.prefix.push(ChildDelta {
                root,
                nodes,
                retired,
            });
            self.candidate_root = Some(root);
        }
        // Trimming between requests can evict nodes that are still private
        // to the fork. Restore only the missing hashes for this application.
        for layer in &self.prefix {
            let missing = layer
                .nodes
                .iter()
                .flatten()
                .filter(|node| !cache.contains_hash(&node.hash()))
                .cloned()
                .collect();
            cache.insert_many(missing);
        }
        self.working_tree = Some(WorkingTree::new(root));
        Ok(())
    }
}

pub(super) enum ApplyOutcome {
    NeedNodes(Vec<Hash>),
    Applied {
        candidate: Hash,
        roots: Vec<Hash>,
        proof_duration_ns: u64,
        mutation_duration_ns: u64,
    },
}

pub(super) struct OwnerDiagnostics {
    pub(super) marker: Hash,
    pub(super) cached_nodes: u64,
    pub(super) cached_bytes: u64,
    pub(super) generations: u64,
    pub(super) generated_nodes: u64,
    pub(super) generated_bytes: u64,
}

// An append has at most twenty headers. One landed-queue pass can also
// retain that many successive foreign roots before rebase.
const MAX_RETAINED_PROMOTIONS: usize = 20;

struct RetainedPromotion {
    id: [u8; 16],
    base: Hash,
    root: Hash,
    epoch: u64,
    retired: Vec<Hash>,
}

pub(super) struct RuntimeOwner {
    pub(super) epoch: [u8; 16],
    pub(super) marker: Option<Hash>,
    pub(super) cache: NodeCache,
    pub(super) generations: HashMap<[u8; 16], RuntimeGeneration>,
    // One replaceable branch for local replay, outside the canonical worker
    // generations. It can only be adopted as a side root.
    pub(super) replay: Option<([u8; 16], RuntimeGeneration)>,
    retained: Vec<RetainedPromotion>,
    pub(super) next_generation: u64,
    pub(super) pending_db_path: Option<PathBuf>,
    pub(super) kv: Option<KvStore>,
}

fn elapsed_ns(started_at: Instant, what: &str) -> Result<u64, String> {
    u64::try_from(started_at.elapsed().as_nanos())
        .map_err(|_| format!("Architecture G {what} timing overflow"))
}

impl RuntimeOwner {
    #[cfg(test)]
    pub(super) fn new(epoch: [u8; 16]) -> Self {
        Self::new_with_db_path(epoch, None)
    }

    pub(super) fn new_with_db_path(epoch: [u8; 16], db_path: Option<PathBuf>) -> Self {
        Self {
            epoch,
            marker: None,
            cache: NodeCache::new(0),
            generations: HashMap::new(),
            replay: None,
            retained: Vec::new(),
            next_generation: 1,
            pending_db_path: db_path,
            kv: None,
        }
    }

    pub(super) fn open_kv_if_configured(&mut self, cache_budget_bytes: u64) -> Result<(), String> {
        let Some(path) = self.pending_db_path.take() else {
            return Ok(());
        };
        let store = KvStore::open(path, cache_budget_bytes)?;
        self.marker = store.durable_root();
        self.kv = Some(store);
        Ok(())
    }

    pub(super) fn flush_kv(&self) {
        if let Some(kv) = &self.kv {
            let _ = kv.flush();
        }
    }

    pub(super) fn kv_ref(&self) -> Result<&KvStore, String> {
        self.kv
            .as_ref()
            .ok_or_else(|| "Architecture G owner is not running in KV-backed mode".to_owned())
    }

    pub(super) fn kv_mut(&mut self) -> Result<&mut KvStore, String> {
        self.kv
            .as_mut()
            .ok_or_else(|| "Architecture G owner is not running in KV-backed mode".to_owned())
    }

    pub(super) fn ready_marker(&self) -> Result<Hash, String> {
        self.marker
            .ok_or_else(|| "Architecture G owner is not ready".to_owned())
    }

    pub(super) fn set_root(&mut self, root: Hash) -> Result<(), String> {
        if !self.generations.is_empty() {
            return Err(
                "Architecture G cannot set the root while a generation is active".to_owned(),
            );
        }
        if let Some(kv) = self.kv.as_mut() {
            kv.ensure_durable_root(root)?;
        }
        self.marker = Some(root);
        self.cache.trim();
        Ok(())
    }

    pub(super) fn generation_id(&mut self) -> Result<[u8; 16], String> {
        let counter = self.next_generation;
        self.next_generation = counter
            .checked_add(1)
            .ok_or_else(|| "Architecture G generation id overflow".to_owned())?;
        let hash = digest(&[
            b"MIDGARD-MPF-OWNER-GENERATION-V1",
            &self.epoch,
            &counter.to_le_bytes(),
        ]);
        Ok(hash[..16].try_into().unwrap())
    }

    pub(super) fn fork(&mut self, base_root: Hash) -> Result<[u8; 16], String> {
        let marker = self.ready_marker()?;
        if self.generations.len() >= 2 {
            return Err("Architecture G active-generation cap exceeded".to_owned());
        }
        if marker != base_root {
            return Err("Architecture G fork base root is stale".to_owned());
        }
        let id = self.generation_id()?;
        let generation = self.generation(base_root);
        self.generations.insert(id, generation);
        Ok(id)
    }

    fn generation(&self, base_root: Hash) -> RuntimeGeneration {
        let working_tree = if self.kv.is_some() {
            Some(WorkingTree::new(base_root))
        } else {
            None
        };
        RuntimeGeneration {
            base_root,
            arena: None,
            working_tree,
            candidate_root: None,
            generated_bytes: 0,
            prepared_ids: None,
            prefix: Vec::new(),
        }
    }

    pub(super) fn fork_retained(&mut self, root: Hash) -> Result<[u8; 16], String> {
        if !self.kv_ref()?.has_root(&root)? {
            return Err(format!(
                "RootNotRetained: replay root {} is not retained",
                hex(&root)
            ));
        }
        let id = self.generation_id()?;
        self.replay = Some((id, self.generation(root)));
        Ok(id)
    }

    pub(super) fn adopt_retained(&mut self, id: [u8; 16], root: Hash) -> Result<u64, String> {
        let Some((active, generation)) = self.replay.as_ref() else {
            return Err("No retained replay".to_owned());
        };
        if id != *active || generation.candidate_root != Some(root) {
            return Err("Retained replay handle or root is stale".to_owned());
        }
        let generation = self.replay.take().unwrap().1;
        let (parts, retired) = generation.working_tree.unwrap().into_delta()?;
        let epoch = self.kv_mut()?.retain_delta(
            generation.base_root,
            root,
            &parts.iter().flatten().collect::<Vec<_>>(),
        )?;
        // retain_delta returns the current tip for an already-published root.
        // Only fresh, consecutive reservations extending the marker are usable.
        let base = generation.base_root;
        if self.marker == Some(base) {
            self.retained.clear();
        }
        let extends = self
            .retained
            .last()
            .map_or(self.marker == Some(base), |tail| {
                tail.root == base && tail.epoch + 1 == epoch
            });
        let saved = self
            .retained
            .iter()
            .map(|r| r.retired.capacity())
            .sum::<usize>();
        if extends
            && epoch > self.kv_ref()?.tip_epoch()
            && self.retained.len() < MAX_RETAINED_PROMOTIONS
            && saved + retired.capacity() <= ABSOLUTE_MAX_ARENA_NODES
        {
            self.retained.push(RetainedPromotion {
                id,
                base,
                root,
                epoch,
                retired,
            });
        } else {
            self.retained.clear();
        }
        self.cache.insert_parts(parts);
        self.cache.trim();
        Ok(epoch)
    }

    /// Single-shot apply on a freshly forked generation. In KV-backed mode, cold
    /// nodes are loaded directly from the embedded `fjall` store (zero
    /// `NeedNodes`/`ProvideNodes` round-trips).
    pub(super) fn apply(
        &mut self,
        id: [u8; 16],
        event_bytes: &[u8],
    ) -> Result<ApplyOutcome, String> {
        if self.kv.is_some() {
            return self.apply_kv(id, event_bytes, RpcKind::ApplyEvents);
        }
        let marker = self.ready_marker()?;
        let stream = parse_event_stream(event_bytes)?;
        let generation = self
            .generations
            .get_mut(&id)
            .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?;
        if stream.base_root != generation.base_root || marker != stream.base_root {
            return Err("Architecture G replay log base root is stale".to_owned());
        }
        if generation.arena.is_some() {
            return Err("Architecture G generation has already been applied".to_owned());
        }
        let proof_started_at = Instant::now();
        let total_ops: usize = stream.events.iter().map(Vec::len).sum();
        let mut all_paths = Vec::with_capacity(total_ops);
        let mut touched = Vec::with_capacity(total_ops);
        for op in stream.events.iter().flatten() {
            let (path, is_delete) = match op {
                Op::Insert { key, .. } => (path_nibbles(key), false),
                Op::Delete { key } => (path_nibbles(key), true),
            };
            all_paths.push(path);
            touched.push((path, is_delete));
        }
        let mut arena = match self.cache.proof_arena(stream.base_root, &touched)? {
            Proof::Missing(hashes) => return Ok(ApplyOutcome::NeedNodes(hashes)),
            Proof::Ready(arena) => arena,
        };
        let proof_duration_ns = elapsed_ns(proof_started_at, "proof")?;
        let mutation_started_at = Instant::now();
        let mut path_offset = 0usize;
        let mut roots = Vec::with_capacity(stream.events.len());
        let mut apply_result: Result<(), String> = Ok(());
        for event in &stream.events {
            let end = path_offset + event.len();
            match arena.apply_event_with_paths(event, &all_paths[path_offset..end]) {
                Ok(root) => roots.push(root),
                Err(error) => {
                    apply_result = Err(error);
                    break;
                }
            }
            path_offset = end;
        }
        // The arena holds its own copies, so the cache may shrink now.
        self.cache.trim();
        apply_result?;
        let mutation_duration_ns = elapsed_ns(mutation_started_at, "mutation")?;
        let candidate = roots.last().copied().unwrap_or(stream.base_root);
        let generated_bytes = arena.nodes[arena.base_count..]
            .iter()
            .map(encoded_node_record_len)
            .sum();
        generation.arena = Some(arena);
        generation.candidate_root = Some(candidate);
        generation.generated_bytes = generated_bytes;
        Ok(ApplyOutcome::Applied {
            candidate,
            roots,
            proof_duration_ns,
            mutation_duration_ns,
        })
    }

    pub(super) fn apply_kv(
        &mut self,
        id: [u8; 16],
        event_bytes: &[u8],
        kind: RpcKind,
    ) -> Result<ApplyOutcome, String> {
        let kv = self
            .kv
            .as_ref()
            .ok_or("Architecture G owner is not running in KV-backed mode")?;
        let marker = self.ready_marker()?;
        let child = kind == RpcKind::ApplyChild;
        let incremental = kind == RpcKind::ApplyIncremental;
        let stream = parse_event_stream(event_bytes)?;
        let generation = match &mut self.replay {
            Some((active, generation)) if *active == id && !child => generation,
            _ => {
                let generation = self
                    .generations
                    .get_mut(&id)
                    .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?;
                if marker != generation.base_root {
                    return Err("Architecture G replay log base root is stale".to_owned());
                }
                generation
            }
        };
        let base = generation.candidate_root.unwrap_or(generation.base_root);
        if stream.base_root != base {
            return Err("Architecture G replay log base root is stale".to_owned());
        }
        if child {
            generation.start_child(&mut self.cache)?;
        } else if !generation.prefix.is_empty()
            || (!incremental && generation.candidate_root.is_some())
        {
            return Err("Architecture G generation has already been applied".to_owned());
        }
        let apply_res = {
            let tree = generation
                .working_tree
                .as_mut()
                .ok_or_else(|| "Architecture G generation working tree is missing".to_owned())?;
            tree.apply_events_kv(&stream.events, &mut self.cache, kv, incremental)
        };
        if apply_res.is_err() && !incremental {
            // A refused child leaves its parent sealed and promotable.
            generation.working_tree = (!child).then(|| WorkingTree::new(base));
        }
        self.cache.trim();
        let (roots, proof_duration_ns, mutation_duration_ns) = apply_res?;
        let tree_root = generation.working_tree.as_ref().unwrap().current_root();
        let candidate = roots.last().copied().unwrap_or(tree_root);
        generation.candidate_root = Some(candidate);
        let bytes = generation
            .working_tree
            .as_ref()
            .unwrap()
            .estimated_generated_bytes();
        generation.generated_bytes = if child {
            generation.generated_bytes + bytes
        } else {
            bytes
        };
        Ok(ApplyOutcome::Applied {
            candidate,
            roots,
            proof_duration_ns,
            mutation_duration_ns,
        })
    }

    /// Promotes an applied generation directly into the embedded KV store with
    /// Epoch GC (zero `PreparePromotion` / `PromotionChunk` round-trips).
    pub(super) fn promote_epoch(
        &mut self,
        id: [u8; 16],
        requested_epoch: u64,
        block_count: Option<usize>,
    ) -> Result<(Hash, PromoteStats), String> {
        let marker = self.ready_marker()?;
        if self.kv.is_none() {
            return Err("Architecture G PromoteEpoch requires KV-backed storage mode".to_owned());
        }
        if block_count.is_none()
            && self
                .retained
                .first()
                .is_some_and(|s| s.id == id && s.epoch == requested_epoch)
        {
            let last_epoch = self.retained.last().unwrap().epoch;
            let saved = self.retained.remove(0);
            let stats = self
                .kv_mut()?
                .promote_retained(
                    saved.base,
                    saved.root,
                    saved.epoch,
                    last_epoch,
                    &saved.retired,
                )
                .inspect_err(|_| self.retained.clear())?;
            self.finish_promotion(saved.root, &saved.retired, Vec::new());
            return Ok((saved.root, stats));
        }
        {
            let generation = self
                .generations
                .get(&id)
                .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?;
            if generation.candidate_root.is_none() {
                return Err("Architecture G generation has not been applied".to_owned());
            }
            if marker != generation.base_root {
                return Err("Architecture G promotion marker is stale".to_owned());
            }
            if let Some(n) = block_count {
                let built =
                    generation.prefix.len() + usize::from(generation.working_tree.is_some());
                if n == 0 || n > built || requested_epoch != 0 {
                    return Err("Invalid commit prefix for promotion".into());
                }
            }
        }
        let mut generation = self.generations.remove(&id).unwrap();
        // The L1 budget is known only after DA sealing. Drop the speculative
        // suffix before writing any nodes, retirements or the durable marker.
        if let Some(n) = block_count {
            if n <= generation.prefix.len() {
                generation.working_tree = None;
                generation.prefix.truncate(n);
                generation.candidate_root = Some(generation.prefix[n - 1].root);
            }
        }
        let base_root = generation.base_root;
        let candidate = generation.candidate_root.unwrap();
        let (new_nodes, retired_hashes) = match generation.working_tree.take() {
            Some(tree) => tree.into_delta()?,
            None => {
                let last = generation
                    .prefix
                    .pop()
                    .ok_or("Architecture G generation working tree is missing")?;
                (last.nodes, last.retired)
            }
        };
        let stats = self.kv_mut()?.promote_chain(
            base_root,
            &generation.prefix,
            candidate,
            &new_nodes.iter().flatten().collect::<Vec<_>>(),
            &retired_hashes,
            requested_epoch,
        )?;
        for child in generation.prefix {
            for hash in child.retired {
                self.cache.remove(&hash);
            }
        }
        self.retained.clear();
        self.finish_promotion(candidate, &retired_hashes, new_nodes);
        Ok((candidate, stats))
    }

    fn finish_promotion(&mut self, candidate: Hash, retired: &[Hash], new_nodes: Vec<Vec<Node>>) {
        // Retained roots can still load their retired nodes from the KV store.
        for hash in retired {
            self.cache.remove(hash);
        }
        self.cache.insert_parts(new_nodes);
        self.marker = Some(candidate);
        self.generations.clear();
        self.cache.trim();
    }

    pub(super) fn rewind_to_root(
        &mut self,
        target_root: Hash,
        expected_root: Option<Hash>,
        recovery: Option<(Hash, Vec<u8>)>,
    ) -> Result<u64, String> {
        if !self.generations.is_empty() {
            return Err("Architecture G cannot rewind while a generation is active".to_owned());
        }
        let tip_epoch = self
            .kv_mut()?
            .rewind_to_root(target_root, expected_root, recovery)?;
        self.retained.clear();
        self.marker = Some(target_root);
        self.cache.trim();
        Ok(tip_epoch)
    }

    pub(super) fn prune_before_epoch(
        &mut self,
        min_retained_epoch: u64,
    ) -> Result<PruneStats, String> {
        let stats = self.kv_mut()?.prune_before_epoch(min_retained_epoch)?;
        for hash in &stats.deleted_hashes {
            self.cache.remove(hash);
        }
        Ok(stats)
    }

    pub(super) fn retain_roots(&mut self, keep: &HashSet<Hash>) -> Result<RetainStats, String> {
        let mut effective = keep.clone();
        if let Some(marker) = self.marker {
            effective.insert(marker);
        }
        if let Some(durable) = self.kv_ref()?.durable_root() {
            effective.insert(durable);
        }
        for gen in self.generations.values() {
            effective.insert(gen.base_root);
        }
        let stats = self.kv_mut()?.retain_roots(&effective)?;
        for hash in &stats.deleted_hashes {
            self.cache.remove(hash);
        }
        Ok(stats)
    }

    pub(super) fn prove_witness(
        &mut self,
        root: Hash,
        key: &[u8],
        mode: WitnessMode,
    ) -> Result<WitnessResult, String> {
        let kv = self.kv.as_ref().ok_or_else(|| {
            "Architecture G ProveWitness requires KV-backed storage mode".to_owned()
        })?;
        if !kv.has_root(&root)? {
            return Err(format!(
                "RootNotRetained: witness root {} is not retained",
                hex(&root)
            ));
        }
        let cache = &mut self.cache;
        let result = prove_witness(root, key, mode, |hash| {
            if let Some(node) = cache.get_node(hash) {
                return Ok(Some(node));
            }
            let Some(node) = kv.get_node(hash)? else {
                return Ok(None);
            };
            cache.insert(node.clone());
            Ok(Some(node))
        })?;
        self.cache.trim();
        Ok(result)
    }

    pub(super) fn read_membership(
        &mut self,
        root: Hash,
        keys: &[&[u8]],
    ) -> Result<Vec<u8>, String> {
        let kv = self
            .kv
            .as_ref()
            .ok_or("ReadMembership requires KV storage")?;
        if !kv.has_root(&root)? {
            return Err(format!(
                "RootNotRetained: membership root {} is not retained",
                hex(&root)
            ));
        }
        let result = WorkingTree::read_membership(root, keys, &mut self.cache, kv);
        self.cache.trim();
        result
    }

    pub(super) fn read_nodes(&mut self, hashes: &[Hash]) -> Result<Vec<Option<Node>>, String> {
        let kv = self
            .kv
            .as_ref()
            .ok_or_else(|| "Architecture G ReadNodes requires KV-backed storage mode".to_owned())?;
        let mut results: Vec<Option<Node>> = Vec::with_capacity(hashes.len());
        let mut missing_indices: Vec<usize> = Vec::new();
        let mut missing_hashes: Vec<Hash> = Vec::new();
        for (index, hash) in hashes.iter().enumerate() {
            if let Some(node) = self.cache.get_node(hash) {
                results.push(Some(node));
            } else {
                results.push(None);
                missing_indices.push(index);
                missing_hashes.push(*hash);
            }
        }
        if !missing_hashes.is_empty() {
            let fetched = kv.get_nodes_parallel(&missing_hashes)?;
            for (pos, opt) in missing_indices.into_iter().zip(fetched) {
                if let Some(node) = opt {
                    self.cache.insert(node.clone());
                    results[pos] = Some(node);
                }
            }
            self.cache.trim();
        }
        Ok(results)
    }

    pub(super) fn adopt_root(
        &mut self,
        root: Hash,
        nodes: Vec<Node>,
        utxos: Vec<(Vec<u8>, Vec<u8>)>,
        move_marker: bool,
        staging: bool,
    ) -> Result<u64, String> {
        if move_marker && !self.generations.is_empty() {
            return Err(
                "Architecture G cannot move durable root while a generation is active".to_owned(),
            );
        }
        let epoch = self
            .kv_mut()?
            .adopt_page(root, &nodes, &utxos, move_marker, staging)?;
        for node in nodes {
            self.cache.insert(node);
        }
        if move_marker {
            self.retained.clear();
            self.marker = Some(root);
        }
        self.cache.trim();
        Ok(epoch)
    }

    pub(super) fn store_stats(&self) -> Result<StoreStats, String> {
        self.kv_ref()?.stats()
    }

    pub(super) fn generated_records(
        &mut self,
        id: [u8; 16],
    ) -> Result<(Hash, Hash, Vec<Vec<u8>>), String> {
        self.ready_marker()?;
        let generation = match &mut self.replay {
            Some((active, generation)) if *active == id => generation,
            _ => self
                .generations
                .get_mut(&id)
                .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?,
        };
        let candidate = generation
            .candidate_root
            .ok_or_else(|| "Architecture G generation has not been applied".to_owned())?;
        if !generation.prefix.is_empty() {
            return Err("A multi-header generation requires PromoteEpoch".into());
        }
        if let Some(tree) = generation.working_tree.as_ref() {
            let (mut new_nodes, _) = tree.extract_delta()?;
            new_nodes.sort_unstable_by_key(|n| n.hash());
            let records = new_nodes
                .iter()
                .map(encode_node_record)
                .collect::<Result<Vec<_>, _>>()?;
            generation.prepared_ids = Some(Vec::new());
            return Ok((generation.base_root, candidate, records));
        }
        let arena = generation
            .arena
            .as_ref()
            .ok_or_else(|| "Architecture G generation arena is missing".to_owned())?;
        let ids = match &generation.prepared_ids {
            Some(ids) => ids.as_slice(),
            None => {
                let computed = generated_reachable_ids(arena, candidate)?;
                generation.prepared_ids = Some(computed);
                generation.prepared_ids.as_deref().unwrap()
            }
        };
        let records = encode_node_records_by_id(arena, ids)?;
        Ok((generation.base_root, candidate, records))
    }

    pub(super) fn commit(&mut self, id: [u8; 16]) -> Result<Hash, String> {
        let marker = self.ready_marker()?;
        {
            let generation = self
                .generations
                .get(&id)
                .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?;
            if generation.prepared_ids.is_none() {
                return Err("Architecture G generation was not prepared for promotion".to_owned());
            }
            if marker != generation.base_root {
                return Err("Architecture G promotion marker is stale".to_owned());
            }
        }
        if self.kv.is_some() {
            let (candidate, _) = self.promote_epoch(id, 0, None)?;
            return Ok(candidate);
        }
        let generation = self.generations.remove(&id).unwrap();
        let candidate = generation
            .candidate_root
            .ok_or_else(|| "Architecture G generation candidate is missing".to_owned())?;
        let arena = generation
            .arena
            .ok_or_else(|| "Architecture G generation arena is missing".to_owned())?;
        let ids = generation.prepared_ids.unwrap();
        if !ids.is_empty() {
            let mut nodes: Vec<Option<Node>> = arena.nodes.into_iter().map(Some).collect();
            for node_id in ids {
                if let Some(node) = nodes[node_id].take() {
                    self.cache.insert(node);
                }
            }
        }
        self.marker = Some(candidate);
        self.generations.clear();
        self.cache.trim();
        Ok(candidate)
    }

    pub(super) fn diagnostics(&self) -> Result<OwnerDiagnostics, String> {
        let marker = self.ready_marker()?;
        let generated_nodes = self
            .generations
            .values()
            .map(|generation| {
                if let Some(arena) = generation.arena.as_ref() {
                    arena.nodes.len().saturating_sub(arena.base_count)
                } else {
                    generation
                        .working_tree
                        .as_ref()
                        .map_or(0, WorkingTree::slot_count)
                        + generation
                            .prefix
                            .iter()
                            .flat_map(|child| &child.nodes)
                            .map(Vec::len)
                            .sum::<usize>()
                }
            })
            .sum::<usize>();
        let generated_bytes = self
            .generations
            .values()
            .map(|generation| generation.generated_bytes)
            .sum::<usize>();
        Ok(OwnerDiagnostics {
            marker,
            cached_nodes: self.cache.len() as u64,
            cached_bytes: self.cache.bytes() as u64,
            generations: self.generations.len() as u64,
            generated_nodes: generated_nodes as u64,
            generated_bytes: generated_bytes as u64,
        })
    }
}
