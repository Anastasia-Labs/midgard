use std::collections::HashSet;

use super::*;
use crate::{phas::build_scratch_root_from_payload, witness::WitnessMode};

pub(super) fn send_rpc(
    writer: &mut impl Write,
    epoch: [u8; 16],
    request_id: u64,
    kind: RpcKind,
    payload: Vec<u8>,
) -> Result<(), String> {
    write_frame(
        writer,
        &RpcFrame {
            kind,
            request_id,
            owner_epoch: epoch,
            payload,
        },
    )
}

fn encode_applied_reply(
    id: [u8; 16],
    candidate: Hash,
    event_bytes: &[u8],
    roots: Vec<Hash>,
    proof_duration_ns: u64,
    mutation_duration_ns: u64,
) -> Vec<u8> {
    let event_digest = digest(&[b"MIDGARD-MPF-ARCH-G-EVENT-LOG-V1", event_bytes]);
    let mut payload = Vec::with_capacity(100 + roots.len() * 32);
    payload.extend_from_slice(&id);
    payload.extend_from_slice(&candidate);
    payload.extend_from_slice(&event_digest);
    payload.extend_from_slice(&(roots.len() as u32).to_le_bytes());
    for root in roots {
        payload.extend_from_slice(&root);
    }
    payload.extend_from_slice(&proof_duration_ns.to_le_bytes());
    payload.extend_from_slice(&mutation_duration_ns.to_le_bytes());
    payload
}

pub(super) fn handle_rpc_frame(
    owner: &mut RuntimeOwner,
    writer: &mut impl Write,
    frame: RpcFrame,
) -> Result<bool, String> {
    match frame.kind {
        RpcKind::Hello => {
            if frame.payload.len() != 40 {
                return Err(
                    "Architecture G Hello payload must contain the pinned binary SHA-256 and the cache budget"
                        .to_owned(),
                );
            }
            let budget = u64::from_le_bytes(frame.payload[32..40].try_into().unwrap());
            owner
                .cache
                .set_budget(usize::try_from(budget).unwrap_or(usize::MAX));
            owner.open_kv_if_configured(budget)?;
            let mut payload = Vec::with_capacity(86);
            payload.extend_from_slice(&RPC_SCHEMA.to_le_bytes());
            payload.extend_from_slice(&frame.payload[..32]);
            payload.extend_from_slice(&budget.to_le_bytes());
            payload.extend_from_slice(&(ABSOLUTE_MAX_EVENTS as u32).to_le_bytes());
            payload.extend_from_slice(&(ABSOLUTE_MAX_OPS as u32).to_le_bytes());
            payload.extend_from_slice(&2u32.to_le_bytes());
            payload.extend_from_slice(&digest(&[b"MIDGARD-MPF-OWNER-BLAKE2B-SELFTEST-V1"]));
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::HelloAck,
                payload,
            )?;
        }
        RpcKind::SetRoot => {
            let root = read_hash(&frame.payload, "root")?;
            owner.set_root(root)?;
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::Ready,
                root.to_vec(),
            )?;
        }
        RpcKind::ProvideNodes => {
            if frame.payload.is_empty() || frame.payload.len() > RPC_MAX_CHUNK_BYTES {
                return Err("Architecture G ProvideNodes size is invalid".to_owned());
            }
            let nodes = parse_node_records(&frame.payload)?;
            let count = u32::try_from(nodes.len())
                .map_err(|_| "Architecture G ProvideNodes count overflow".to_owned())?;
            for node in nodes {
                owner.cache.insert(node);
            }
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::NodesProvided,
                count.to_le_bytes().to_vec(),
            )?;
        }
        RpcKind::AdoptRetained => {
            if frame.payload.len() != 48 {
                return Err("Invalid retained adoption".to_owned());
            }
            let id = read_id(&frame.payload[..16], "replay id")?;
            let root = read_hash(&frame.payload[16..], "replay root")?;
            let epoch = owner.adopt_retained(id, root)?;
            let mut payload = root.to_vec();
            payload.extend_from_slice(&epoch.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::RootAdopted,
                payload,
            )?;
        }
        RpcKind::Fork | RpcKind::ForkRetained => {
            let base_root = read_hash(&frame.payload, "fork base root")?;
            let id = if frame.kind == RpcKind::ForkRetained {
                owner.fork_retained(base_root)?
            } else {
                owner.fork(base_root)?
            };
            let mut payload = Vec::with_capacity(48);
            payload.extend_from_slice(&id);
            payload.extend_from_slice(&base_root);
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::Forked,
                payload,
            )?;
        }
        RpcKind::ApplyEvents | RpcKind::ApplyIncremental | RpcKind::ApplyChild => {
            if frame.payload.len() <= 16 {
                return Err("Architecture G ApplyEvents payload is truncated".to_owned());
            }
            let id = read_id(&frame.payload[..16], "generation id")?;
            let event_bytes = &frame.payload[16..];
            let outcome = if frame.kind == RpcKind::ApplyEvents {
                owner.apply(id, event_bytes)?
            } else {
                owner.apply_kv(id, event_bytes, frame.kind)?
            };
            match outcome {
                ApplyOutcome::NeedNodes(hashes) => {
                    let mut payload = Vec::with_capacity(20 + hashes.len() * 32);
                    payload.extend_from_slice(&id);
                    payload.extend_from_slice(&(hashes.len() as u32).to_le_bytes());
                    for hash in hashes {
                        payload.extend_from_slice(&hash);
                    }
                    send_rpc(
                        writer,
                        owner.epoch,
                        frame.request_id,
                        RpcKind::NeedNodes,
                        payload,
                    )?;
                }
                ApplyOutcome::Applied {
                    candidate,
                    roots,
                    proof_duration_ns,
                    mutation_duration_ns,
                } => {
                    let payload = encode_applied_reply(
                        id,
                        candidate,
                        event_bytes,
                        roots,
                        proof_duration_ns,
                        mutation_duration_ns,
                    );
                    send_rpc(
                        writer,
                        owner.epoch,
                        frame.request_id,
                        RpcKind::Applied,
                        payload,
                    )?;
                }
            }
        }
        RpcKind::Discard => {
            let id = read_id(&frame.payload, "generation id")?;
            if owner
                .replay
                .as_ref()
                .is_some_and(|(active, _)| *active == id)
            {
                owner.replay = None;
            } else {
                owner
                    .generations
                    .remove(&id)
                    .ok_or_else(|| "Architecture G generation handle is stale".to_owned())?;
            }
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::Discarded,
                id.to_vec(),
            )?;
        }
        RpcKind::PreparePromotion => {
            let id = read_id(&frame.payload, "generation id")?;
            let (base, candidate, records) = owner.generated_records(id)?;
            let mut aggregate = Blake2bVar::new(32).expect("valid BLAKE2b length");
            aggregate.update(b"MIDGARD-MPF-OWNER-PROMOTION-V1");
            aggregate.update(&base);
            aggregate.update(&candidate);
            let mut chunk = Vec::new();
            for record in &records {
                aggregate.update(record);
                if chunk.len() + record.len() > RPC_MAX_CHUNK_BYTES && !chunk.is_empty() {
                    send_rpc(
                        writer,
                        owner.epoch,
                        frame.request_id,
                        RpcKind::PromotionChunk,
                        std::mem::take(&mut chunk),
                    )?;
                }
                if record.len() > RPC_MAX_CHUNK_BYTES {
                    return Err("Architecture G promotion record exceeds chunk cap".to_owned());
                }
                chunk.extend_from_slice(record);
            }
            if !chunk.is_empty() {
                send_rpc(
                    writer,
                    owner.epoch,
                    frame.request_id,
                    RpcKind::PromotionChunk,
                    chunk,
                )?;
            }
            let mut aggregate_digest = [0u8; 32];
            aggregate
                .finalize_variable(&mut aggregate_digest)
                .expect("valid BLAKE2b output");
            let mut payload = Vec::with_capacity(116);
            payload.extend_from_slice(&id);
            payload.extend_from_slice(&base);
            payload.extend_from_slice(&candidate);
            payload.extend_from_slice(&(records.len() as u32).to_le_bytes());
            payload.extend_from_slice(&aggregate_digest);
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::PromotionEnd,
                payload,
            )?;
        }
        RpcKind::PromotionCommitted => {
            let id = read_id(&frame.payload, "generation id")?;
            let candidate = owner.commit(id)?;
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::PromotionCommitted,
                candidate.to_vec(),
            )?;
        }
        RpcKind::PromoteEpoch => {
            if !matches!(frame.payload.len(), 24 | 25) {
                return Err(
                    "Architecture G PromoteEpoch needs an id, epoch and optional prefix count"
                        .to_owned(),
                );
            }
            let id = read_id(&frame.payload[..16], "generation id")?;
            let requested_epoch = u64::from_le_bytes(frame.payload[16..24].try_into().unwrap());
            let (candidate, stats) = owner.promote_epoch(
                id,
                requested_epoch,
                frame.payload.get(24).copied().map(usize::from),
            )?;
            let mut payload = Vec::with_capacity(56);
            payload.extend_from_slice(&candidate);
            payload.extend_from_slice(&stats.epoch.to_le_bytes());
            payload.extend_from_slice(&stats.written_nodes.to_le_bytes());
            payload.extend_from_slice(&stats.retired_nodes.to_le_bytes());
            payload.extend_from_slice(&stats.duration_ns.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::EpochPromoted,
                payload,
            )?;
        }
        RpcKind::RewindToRoot => {
            let mut reader = Reader::new(&frame.payload);
            let target_root = reader.hash()?;
            let flags = reader.u8()?;
            let expected_root = if flags & 1 != 0 {
                Some(reader.hash()?)
            } else {
                None
            };
            let recovery = if flags & 2 != 0 {
                let recovery_id = reader.hash()?;
                let receipt_len = reader.u32()? as usize;
                let receipt = reader.take(receipt_len)?.to_vec();
                Some((recovery_id, receipt))
            } else {
                None
            };
            if reader.remaining() != 0 {
                return Err("Architecture G RewindToRoot has trailing bytes".to_owned());
            }
            let tip_epoch = owner.rewind_to_root(target_root, expected_root, recovery)?;
            let mut payload = Vec::with_capacity(40);
            payload.extend_from_slice(&target_root);
            payload.extend_from_slice(&tip_epoch.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::RootRewound,
                payload,
            )?;
        }
        RpcKind::PruneBeforeEpoch => {
            if frame.payload.len() != 8 {
                return Err("Architecture G PruneBeforeEpoch payload must be 8 bytes".to_owned());
            }
            let min_retained_epoch =
                u64::from_le_bytes(frame.payload.as_slice().try_into().unwrap());
            let stats = owner.prune_before_epoch(min_retained_epoch)?;
            let mut payload = Vec::with_capacity(24);
            payload.extend_from_slice(&stats.deleted_nodes.to_le_bytes());
            payload.extend_from_slice(&stats.skipped_resurrected.to_le_bytes());
            payload.extend_from_slice(&stats.dropped_epochs.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::EpochPruned,
                payload,
            )?;
        }
        RpcKind::RetainRoots => {
            let mut reader = Reader::new(&frame.payload);
            let count = reader.u32()? as usize;
            let mut keep = HashSet::with_capacity(count);
            for _ in 0..count {
                keep.insert(reader.hash()?);
            }
            if reader.remaining() != 0 {
                return Err("Architecture G RetainRoots has trailing bytes".to_owned());
            }
            let stats = owner.retain_roots(&keep)?;
            let mut payload = Vec::with_capacity(12 + stats.not_retained.len() * 32);
            payload.extend_from_slice(&(stats.not_retained.len() as u32).to_le_bytes());
            for hash in stats.not_retained {
                payload.extend_from_slice(&hash);
            }
            payload.extend_from_slice(&stats.deleted_nodes.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::RootsRetained,
                payload,
            )?;
        }
        RpcKind::ProveWitness => {
            let mut reader = Reader::new(&frame.payload);
            let root = reader.hash()?;
            let mode = WitnessMode::try_from(reader.u8()?)?;
            let key_len = reader.u32()? as usize;
            let key = reader.take(key_len)?;
            if reader.remaining() != 0 {
                return Err("Architecture G ProveWitness has trailing bytes".to_owned());
            }
            let witness = owner.prove_witness(root, key, mode)?;
            let value_bytes = witness.value.as_deref().unwrap_or(&[]);
            let mut payload = Vec::with_capacity(9 + value_bytes.len() + witness.proof_cbor.len());
            payload.push(u8::from(witness.found));
            payload.extend_from_slice(&(value_bytes.len() as u32).to_le_bytes());
            payload.extend_from_slice(value_bytes);
            payload.extend_from_slice(&(witness.proof_cbor.len() as u32).to_le_bytes());
            payload.extend_from_slice(&witness.proof_cbor);
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::WitnessProof,
                payload,
            )?;
        }
        RpcKind::ReadMembership => {
            let mut reader = Reader::new(&frame.payload);
            let root = reader.hash()?;
            let count = reader.u32()? as usize;
            if count > ABSOLUTE_MAX_OPS || count > reader.remaining() / 4 {
                return Err("Architecture G ReadMembership invalid key count".to_owned());
            }
            let mut keys = Vec::with_capacity(count);
            for _ in 0..count {
                let length = reader.u32()? as usize;
                keys.push(reader.take(length)?);
            }
            if reader.remaining() != 0 {
                return Err("Architecture G ReadMembership has trailing bytes".to_owned());
            }
            let held = owner.read_membership(root, &keys)?;
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::Membership,
                held,
            )?;
        }
        RpcKind::ReadNodes => {
            let mut reader = Reader::new(&frame.payload);
            let count = reader.u32()? as usize;
            let mut hashes = Vec::with_capacity(count);
            for _ in 0..count {
                hashes.push(reader.hash()?);
            }
            if reader.remaining() != 0 {
                return Err("Architecture G ReadNodes has trailing bytes".to_owned());
            }
            let nodes = owner.read_nodes(&hashes)?;
            let mut payload = Vec::with_capacity(4 + count * 16);
            payload.extend_from_slice(&(nodes.len() as u32).to_le_bytes());
            for opt in nodes {
                match opt {
                    None => payload.push(0),
                    Some(node) => {
                        let encoded = encode_node_record(&node)?;
                        payload.push(1);
                        payload.extend_from_slice(&(encoded.len() as u32).to_le_bytes());
                        payload.extend_from_slice(&encoded);
                    }
                }
            }
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::NodesRead,
                payload,
            )?;
        }
        RpcKind::AdoptRoot => {
            let mut reader = Reader::new(&frame.payload);
            let root = reader.hash()?;
            let flags = reader.u8()?;
            let move_marker = (flags & 1) != 0;
            let has_utxos = (flags & 2) != 0;
            let node_count = reader.u32()? as usize;
            let mut nodes = Vec::with_capacity(node_count);
            for _ in 0..node_count {
                nodes.push(
                    parse_node(&mut reader)
                        .map_err(|e| format!("Architecture G AdoptRoot node invalid: {e}"))?,
                );
            }
            let mut utxos = Vec::new();
            if has_utxos {
                let utxo_count = reader.u32()? as usize;
                utxos.reserve(utxo_count);
                for _ in 0..utxo_count {
                    let klen = reader.u32()? as usize;
                    let key = reader.take(klen)?.to_vec();
                    let vlen = reader.u32()? as usize;
                    let val = reader.take(vlen)?.to_vec();
                    utxos.push((key, val));
                }
            }
            if reader.remaining() != 0 {
                return Err("Architecture G AdoptRoot has trailing bytes".to_owned());
            }
            let assigned_epoch =
                owner.adopt_root(root, nodes, utxos, move_marker, flags & 4 != 0)?;
            let mut payload = Vec::with_capacity(40);
            payload.extend_from_slice(&root);
            payload.extend_from_slice(&assigned_epoch.to_le_bytes());
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::RootAdopted,
                payload,
            )?;
        }
        RpcKind::UtxoOp => {
            let mut reader = Reader::new(&frame.payload);
            let op = reader.u8()?;
            let count = reader.u32()? as usize;
            let reply_payload = match op {
                1 => {
                    // GetMany
                    let mut keys = Vec::with_capacity(count);
                    for _ in 0..count {
                        let klen = reader.u32()? as usize;
                        keys.push(reader.take(klen)?.to_vec());
                    }
                    if reader.remaining() != 0 {
                        return Err("Architecture G UtxoOp GetMany has trailing bytes".to_owned());
                    }
                    let values = owner.kv_ref()?.get_utxos(&keys)?;
                    let mut out = Vec::with_capacity(4 + count * 8);
                    out.extend_from_slice(&(values.len() as u32).to_le_bytes());
                    for opt in values {
                        match opt {
                            None => out.push(0),
                            Some(val) => {
                                out.push(1);
                                out.extend_from_slice(&(val.len() as u32).to_le_bytes());
                                out.extend_from_slice(&val);
                            }
                        }
                    }
                    out
                }
                2 => {
                    // PutMany
                    let mut entries = Vec::with_capacity(count);
                    for _ in 0..count {
                        let klen = reader.u32()? as usize;
                        let key = reader.take(klen)?.to_vec();
                        let vlen = reader.u32()? as usize;
                        let val = reader.take(vlen)?.to_vec();
                        entries.push((key, val));
                    }
                    if reader.remaining() != 0 {
                        return Err("Architecture G UtxoOp PutMany has trailing bytes".to_owned());
                    }
                    owner.kv_ref()?.put_utxos(&entries)?;
                    (entries.len() as u32).to_le_bytes().to_vec()
                }
                3 => {
                    // DeleteMany
                    let mut keys = Vec::with_capacity(count);
                    for _ in 0..count {
                        let klen = reader.u32()? as usize;
                        keys.push(reader.take(klen)?.to_vec());
                    }
                    if reader.remaining() != 0 {
                        return Err(
                            "Architecture G UtxoOp DeleteMany has trailing bytes".to_owned()
                        );
                    }
                    owner.kv_ref()?.delete_utxos(&keys)?;
                    (keys.len() as u32).to_le_bytes().to_vec()
                }
                _ => return Err(format!("Unknown Architecture G UtxoOp sub-op {op}")),
            };
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::UtxoResult,
                reply_payload,
            )?;
        }
        RpcKind::MetaOp => {
            let mut reader = Reader::new(&frame.payload);
            let op = reader.u8()?;
            let reply_payload = match op {
                1 => {
                    // GetMeta
                    let klen = reader.u32()? as usize;
                    let key = reader.take(klen)?;
                    if reader.remaining() != 0 {
                        return Err("Architecture G MetaOp GetMeta has trailing bytes".to_owned());
                    }
                    match owner.kv_ref()?.get_meta(key)? {
                        None => vec![0u8],
                        Some(val) => {
                            let mut out = Vec::with_capacity(5 + val.len());
                            out.push(1);
                            out.extend_from_slice(&(val.len() as u32).to_le_bytes());
                            out.extend_from_slice(&val);
                            out
                        }
                    }
                }
                2 => {
                    // SetMeta
                    let klen = reader.u32()? as usize;
                    let key = reader.take(klen)?;
                    let vlen = reader.u32()? as usize;
                    let val = reader.take(vlen)?;
                    if reader.remaining() != 0 {
                        return Err("Architecture G MetaOp SetMeta has trailing bytes".to_owned());
                    }
                    owner.kv_ref()?.set_meta(key, val)?;
                    vec![1u8]
                }
                3 => {
                    // HasRoot
                    let root = reader.hash()?;
                    if reader.remaining() != 0 {
                        return Err("Architecture G MetaOp HasRoot has trailing bytes".to_owned());
                    }
                    vec![u8::from(owner.kv_ref()?.has_root(&root)?)]
                }
                4 => {
                    // ListRetainedRoots
                    if reader.remaining() != 0 {
                        return Err(
                            "Architecture G MetaOp ListRetainedRoots has trailing bytes".to_owned()
                        );
                    }
                    let roots = owner.kv_ref()?.list_retained_roots()?;
                    let mut out = Vec::with_capacity(4 + roots.len() * 32);
                    out.extend_from_slice(&(roots.len() as u32).to_le_bytes());
                    for root in roots {
                        out.extend_from_slice(&root);
                    }
                    out
                }
                5 => {
                    // StoreStats
                    if reader.remaining() != 0 {
                        return Err(
                            "Architecture G MetaOp StoreStats has trailing bytes".to_owned()
                        );
                    }
                    let stats = owner.store_stats()?;
                    let mut out = Vec::with_capacity(1 + 32 + 7 * 8);
                    match stats.durable_root {
                        Some(root) => {
                            out.push(1);
                            out.extend_from_slice(&root);
                        }
                        None => {
                            out.push(0);
                            out.extend_from_slice(&[0u8; 32]);
                        }
                    }
                    for value in [
                        stats.tip_epoch,
                        stats.next_epoch,
                        stats.min_retained_epoch,
                        stats.retained_root_count,
                        stats.disk_space_bytes,
                        stats.node_count,
                        stats.utxo_count,
                    ] {
                        out.extend_from_slice(&value.to_le_bytes());
                    }
                    out
                }
                6 if reader.remaining() == 0 => owner
                    .kv_ref()?
                    .durable_root()
                    .map(Vec::from)
                    .unwrap_or_default(),
                _ => return Err(format!("Unknown Architecture G MetaOp sub-op {op}")),
            };
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::MetaResult,
                reply_payload,
            )?;
        }
        RpcKind::Diagnostics => {
            if !frame.payload.is_empty() {
                return Err("Architecture G Diagnostics payload must be empty".to_owned());
            }
            let diagnostics = owner.diagnostics()?;
            let mut payload = Vec::with_capacity(88);
            payload.extend_from_slice(&diagnostics.marker);
            let (vm_rss, vm_hwm) = rss_and_hwm_kib();
            for value in [
                diagnostics.cached_nodes,
                diagnostics.cached_bytes,
                diagnostics.generations,
                diagnostics.generated_nodes,
                diagnostics.generated_bytes,
                vm_rss,
                vm_hwm,
            ] {
                payload.extend_from_slice(&value.to_le_bytes());
            }
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::DiagnosticsResult,
                payload,
            )?;
        }
        RpcKind::BuildScratchRoot => {
            let root = build_scratch_root_from_payload(&frame.payload)?;
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::ScratchRoot,
                root.to_vec(),
            )?;
        }
        RpcKind::Ping => send_rpc(
            writer,
            owner.epoch,
            frame.request_id,
            RpcKind::Pong,
            frame.payload,
        )?,
        RpcKind::Shutdown => {
            if !frame.payload.is_empty() {
                return Err("Architecture G Shutdown payload must be empty".to_owned());
            }
            owner.flush_kv();
            send_rpc(
                writer,
                owner.epoch,
                frame.request_id,
                RpcKind::ShutdownAck,
                Vec::new(),
            )?;
            return Ok(false);
        }
        _ => {
            return Err(format!(
                "Unexpected Architecture G request kind {:?}",
                frame.kind
            ))
        }
    }
    Ok(true)
}
