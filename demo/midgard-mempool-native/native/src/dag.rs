//! Single-writer causal mempool DAG, live uncommitted UTxO overlay,
//! exact CPFP ancestor/descendant fee-rate indices, and L1 reconciliation.

use std::cmp::Ordering;
use std::collections::{BTreeMap, BTreeSet, BinaryHeap, VecDeque};

use ahash::{AHashMap, AHashSet};
use smallvec::SmallVec;

use crate::types::{
    AdmitBatchOutcome, AdmitStatus, AdmitTxOutcome, BatchSelectionOptions, DagConfig, EngineError,
    EvictionResult, ForeignReconcileResult, OrderMode, OutRef, OutputBytes, SelectedTx, TxId,
    TxInput, WalAppendTx, SUBMIT_SOURCE_NATIVE, SUBMIT_SOURCE_PEER,
};

/// Exact overflow-free 256-bit rational comparison: compares `n1 / d1` vs `n2 / d2`
/// where `d1 >= 1` and `d2 >= 1`.
#[inline]
pub fn cmp_rational(n1: u128, d1: u128, n2: u128, d2: u128) -> Ordering {
    let lhs = mul_wide_u128(n1, d2);
    let rhs = mul_wide_u128(n2, d1);
    lhs.cmp(&rhs)
}

#[inline]
fn mul_wide_u128(a: u128, b: u128) -> (u128, u128) {
    let a_lo = a & 0xFFFF_FFFF_FFFF_FFFF;
    let a_hi = a >> 64;
    let b_lo = b & 0xFFFF_FFFF_FFFF_FFFF;
    let b_hi = b >> 64;

    let ll = a_lo * b_lo;
    let lh = a_lo * b_hi;
    let hl = a_hi * b_lo;
    let hh = a_hi * b_hi;

    let mid1 = (ll >> 64) + (lh & 0xFFFF_FFFF_FFFF_FFFF) + (hl & 0xFFFF_FFFF_FFFF_FFFF);
    let lo = (ll & 0xFFFF_FFFF_FFFF_FFFF) | (mid1 << 64);
    let hi = hh + (lh >> 64) + (hl >> 64) + (mid1 >> 64);
    (hi, lo)
}

/// Ordered so `iter().rev()` / max-heap pops highest effective ancestor fee-rate
/// first, breaking ties by earliest `accept_seq`.
#[derive(Debug, Clone, Copy, Eq)]
pub struct AncestorRateKey {
    pub fee: u128,
    pub weight: u128,
    pub accept_seq: u64,
}

impl PartialEq for AncestorRateKey {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == Ordering::Equal
    }
}

impl PartialOrd for AncestorRateKey {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for AncestorRateKey {
    fn cmp(&self, other: &Self) -> Ordering {
        cmp_rational(self.fee, self.weight, other.fee, other.weight)
            .then_with(|| other.accept_seq.cmp(&self.accept_seq))
    }
}

/// Ordered so `iter().next()` yields lowest effective descendant fee-rate first,
/// breaking ties by newest (largest) `accept_seq`.
#[derive(Debug, Clone, Copy, Eq)]
pub struct DescendantRateKey {
    pub fee: u128,
    pub weight: u128,
    pub accept_seq: u64,
}

impl PartialEq for DescendantRateKey {
    fn eq(&self, other: &Self) -> bool {
        self.cmp(other) == Ordering::Equal
    }
}

impl PartialOrd for DescendantRateKey {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for DescendantRateKey {
    fn cmp(&self, other: &Self) -> Ordering {
        cmp_rational(self.fee, self.weight, other.fee, other.weight)
            .then_with(|| other.accept_seq.cmp(&self.accept_seq))
    }
}

#[derive(Debug, Clone)]
pub struct UncommittedUtxo {
    pub producer_seq: u64,
    pub output: OutputBytes,
}

#[derive(Debug, Clone)]
pub struct TxNode {
    pub accept_seq: u64,
    pub tx_id: TxId,
    pub submit_source: u8,
    pub fee: u64,
    pub ex_units_mem: u64,
    pub ex_units_steps: u64,
    pub tx_cbor: Box<[u8]>,
    pub tx_bytes: u64,
    pub weight: u64,
    pub spent_outrefs: Vec<OutRef>,
    pub produced_outputs: Vec<(OutRef, OutputBytes)>,
    pub parents: SmallVec<[u64; 4]>,
    pub children: SmallVec<[u64; 4]>,
    pub anc_fee: u128,
    pub anc_weight: u128,
    pub anc_count: u32,
    pub desc_fee: u128,
    pub desc_weight: u128,
    pub desc_count: u32,
}

impl TxNode {
    #[inline]
    fn anc_key(&self) -> AncestorRateKey {
        AncestorRateKey {
            fee: self.anc_fee,
            weight: self.anc_weight,
            accept_seq: self.accept_seq,
        }
    }

    #[inline]
    fn desc_key(&self) -> DescendantRateKey {
        DescendantRateKey {
            fee: self.desc_fee,
            weight: self.desc_weight,
            accept_seq: self.accept_seq,
        }
    }

    fn to_selected(&self, include_cbor: bool) -> SelectedTx {
        SelectedTx {
            accept_seq: self.accept_seq,
            tx_id: self.tx_id,
            submit_source: self.submit_source,
            fee: self.fee,
            ex_units_mem: self.ex_units_mem,
            ex_units_steps: self.ex_units_steps,
            weight: self.weight,
            tx_bytes: self.tx_bytes,
            tx_cbor: if include_cbor {
                Some(self.tx_cbor.clone())
            } else {
                None
            },
            parent_seqs: self.parents.iter().copied().collect(),
        }
    }
}

pub struct CausalMempoolDag {
    config: DagConfig,
    txs: BTreeMap<u64, TxNode>,
    tx_id_to_seq: AHashMap<TxId, u64>,
    uncommitted_utxos: AHashMap<OutRef, UncommittedUtxo>,
    spent_base_outrefs: AHashMap<OutRef, u64>,
    spent_uncommitted_outrefs: AHashMap<OutRef, (u64, u64)>,
    base_utxos: AHashMap<OutRef, OutputBytes>,
    ancestor_rate_index: BTreeSet<AncestorRateKey>,
    descendant_rate_index: BTreeSet<DescendantRateKey>,
    cpfp_dirty: bool,
    total_tx_bytes: u64,
    next_accept_seq: u64,
}

impl CausalMempoolDag {
    pub fn new(config: DagConfig) -> Self {
        Self {
            config,
            txs: BTreeMap::new(),
            tx_id_to_seq: AHashMap::new(),
            uncommitted_utxos: AHashMap::new(),
            spent_base_outrefs: AHashMap::new(),
            spent_uncommitted_outrefs: AHashMap::new(),
            base_utxos: AHashMap::new(),
            ancestor_rate_index: BTreeSet::new(),
            descendant_rate_index: BTreeSet::new(),
            cpfp_dirty: false,
            total_tx_bytes: 0,
            next_accept_seq: 1,
        }
    }

    pub fn config(&self) -> DagConfig {
        self.config
    }

    pub fn len(&self) -> usize {
        self.txs.len()
    }

    pub fn is_empty(&self) -> bool {
        self.txs.is_empty()
    }

    pub fn total_tx_bytes(&self) -> u64 {
        self.total_tx_bytes
    }

    pub fn uncommitted_utxo_count(&self) -> usize {
        self.uncommitted_utxos.len()
    }

    pub fn spent_base_outref_count(&self) -> usize {
        self.spent_base_outrefs.len()
    }

    pub fn spent_uncommitted_outref_count(&self) -> usize {
        self.spent_uncommitted_outrefs.len()
    }

    pub fn base_utxo_count(&self) -> usize {
        self.base_utxos.len()
    }

    pub fn next_accept_seq(&self) -> u64 {
        self.next_accept_seq
    }

    pub fn set_min_next_accept_seq(&mut self, min_next: u64) {
        if min_next > self.next_accept_seq {
            self.next_accept_seq = min_next;
        }
    }

    pub fn has_tx(&self, tx_id: &TxId) -> bool {
        self.tx_id_to_seq.contains_key(tx_id)
    }

    pub fn get_tx_by_seq(&self, seq: u64) -> Option<&TxNode> {
        self.txs.get(&seq)
    }

    pub fn get_tx_seq(&self, tx_id: &TxId) -> Option<u64> {
        self.tx_id_to_seq.get(tx_id).copied()
    }

    /// Resolves a currently spendable UTxO output from the live overlay (first)
    /// or committed base UTxO set (if not spent by a pending transaction).
    pub fn get_live_utxo(&self, outref: &[u8]) -> Option<&[u8]> {
        if let Some(u) = self.uncommitted_utxos.get(outref) {
            return Some(&u.output);
        }
        if self.spent_base_outrefs.contains_key(outref)
            || self.spent_uncommitted_outrefs.contains_key(outref)
        {
            return None;
        }
        self.base_utxos.get(outref).map(|b| b.as_ref())
    }

    pub fn seed_base_utxos(&mut self, utxos: Vec<(OutRef, OutputBytes)>) -> usize {
        let count = utxos.len();
        for (outref, output) in utxos {
            self.base_utxos.insert(outref, output);
        }
        count
    }

    pub fn apply_base_delta(&mut self, spent: &[OutRef], produced: Vec<(OutRef, OutputBytes)>) {
        for outref in spent {
            self.base_utxos.remove(outref);
        }
        for (outref, output) in produced {
            self.base_utxos.insert(outref, output);
        }
    }

    /// Atomically admits a batch of transactions into the causal DAG, invoking
    /// `on_accept(accept_seq, &tx)` for each accepted transaction in strictly
    /// ascending `accept_seq` order BEFORE moving `tx` into `TxNode` (zero
    /// `TxInput` clones on admission).
    ///
    /// - In default mode (`all_or_nothing == false`), each tx is validated atomically
    ///   (either all of its inputs succeed or zero state is modified for that tx),
    ///   while subsequent valid txs in the same batch can chain off earlier accepted txs.
    /// - In `all_or_nothing == true` mode, the entire batch is staged first; if any
    ///   tx fails validation, zero txs are admitted and valid txs are marked `BatchAborted`.
    pub fn admit_batch<F>(
        &mut self,
        txs: Vec<TxInput>,
        all_or_nothing: bool,
        mut on_accept: F,
    ) -> AdmitBatchOutcome
    where
        F: FnMut(u64, &TxInput),
    {
        if txs.is_empty() {
            return AdmitBatchOutcome {
                results: Vec::new(),
                accepted_count: 0,
                rejected_count: 0,
                first_accept_seq: 0,
                last_accept_seq: 0,
            };
        }

        if all_or_nothing {
            return self.admit_batch_all_or_nothing(txs, on_accept);
        }

        let mut results = Vec::with_capacity(txs.len());
        let mut accepted_count = 0u32;
        let mut rejected_count = 0u32;
        let mut first_accept_seq = 0u64;
        let mut last_accept_seq = 0u64;

        for tx in txs {
            match self.validate_tx_against_live(&tx) {
                Ok(parents) => {
                    let seq = self.next_accept_seq;
                    self.next_accept_seq += 1;
                    on_accept(seq, &tx);
                    self.insert_validated_node(seq, tx, parents);
                    if accepted_count == 0 {
                        first_accept_seq = seq;
                    }
                    last_accept_seq = seq;
                    accepted_count += 1;
                    results.push(AdmitTxOutcome {
                        status: AdmitStatus::Accepted,
                        accept_seq: seq,
                    });
                }
                Err(status) => {
                    rejected_count += 1;
                    results.push(AdmitTxOutcome {
                        status,
                        accept_seq: 0,
                    });
                }
            }
        }

        AdmitBatchOutcome {
            results,
            accepted_count,
            rejected_count,
            first_accept_seq,
            last_accept_seq,
        }
    }

    fn admit_batch_all_or_nothing<F>(
        &mut self,
        txs: Vec<TxInput>,
        mut on_accept: F,
    ) -> AdmitBatchOutcome
    where
        F: FnMut(u64, &TxInput),
    {
        // Stage all checks against a lightweight scratch overlay without mutating `self`,
        // capturing exact parent seqs so accepted batches commit without re-validating.
        let mut staged_tx_ids: AHashSet<TxId> = AHashSet::with_capacity(txs.len());
        let mut staged_produced: AHashMap<OutRef, u64> = AHashMap::new();
        let mut staged_spent: AHashSet<OutRef> = AHashSet::new();
        let mut staged_statuses: Vec<AdmitStatus> = Vec::with_capacity(txs.len());
        let mut staged_parents: Vec<SmallVec<[u64; 4]>> = Vec::with_capacity(txs.len());
        let mut any_failed = false;

        let mut probe_seq = self.next_accept_seq;
        for tx in &txs {
            match self.validate_tx_staged(tx, &staged_tx_ids, &staged_produced, &staged_spent) {
                Ok(parents) => {
                    staged_tx_ids.insert(tx.tx_id);
                    for outref in &tx.spent_outrefs {
                        staged_produced.remove(outref);
                        staged_spent.insert(outref.clone());
                    }
                    for (outref, _) in &tx.produced_outputs {
                        staged_produced.insert(outref.clone(), probe_seq);
                    }
                    probe_seq += 1;
                    staged_statuses.push(AdmitStatus::Accepted);
                    if !any_failed {
                        staged_parents.push(parents);
                    }
                }
                Err(err_status) => {
                    any_failed = true;
                    staged_statuses.push(err_status);
                }
            }
        }

        if any_failed {
            let mut results = Vec::with_capacity(staged_statuses.len());
            for st in staged_statuses {
                let final_st = if st == AdmitStatus::Accepted {
                    AdmitStatus::BatchAborted
                } else {
                    st
                };
                results.push(AdmitTxOutcome {
                    status: final_st,
                    accept_seq: 0,
                });
            }
            let rejected_count = results.len() as u32;
            return AdmitBatchOutcome {
                results,
                accepted_count: 0,
                rejected_count,
                first_accept_seq: 0,
                last_accept_seq: 0,
            };
        }

        // Every tx validated cleanly — commit sequentially using captured parents.
        let mut results = Vec::with_capacity(txs.len());
        let mut first_accept_seq = 0u64;
        let mut last_accept_seq = 0u64;

        for (idx, (tx, parents)) in txs.into_iter().zip(staged_parents).enumerate() {
            let seq = self.next_accept_seq;
            self.next_accept_seq += 1;
            on_accept(seq, &tx);
            self.insert_validated_node(seq, tx, parents);
            if idx == 0 {
                first_accept_seq = seq;
            }
            last_accept_seq = seq;
            results.push(AdmitTxOutcome {
                status: AdmitStatus::Accepted,
                accept_seq: seq,
            });
        }

        let accepted_count = results.len() as u32;
        AdmitBatchOutcome {
            results,
            accepted_count,
            rejected_count: 0,
            first_accept_seq,
            last_accept_seq,
        }
    }

    /// Replays a persisted WAL `AppendTx` record during recovery.
    ///
    /// If `base_lookup` is `Some(predicate)`, any input not in `uncommitted_utxos`
    /// must satisfy `predicate(outref)` (otherwise the record is skipped as already
    /// committed or conflicted on L1). If `base_lookup` is `None`, non-overlay inputs
    /// fall back to `self.config.require_base_utxos` (checking `self.base_utxos` if
    /// required, or trusting the WAL record otherwise).
    pub fn replay_wal_tx<F>(
        &mut self,
        rec: WalAppendTx,
        base_lookup: Option<&F>,
    ) -> Result<bool, EngineError>
    where
        F: Fn(&[u8]) -> bool,
    {
        self.set_min_next_accept_seq(rec.accept_seq.saturating_add(1));

        let tx = TxInput {
            submit_source: rec.submit_source,
            fee: rec.fee,
            ex_units_mem: rec.ex_units_mem,
            ex_units_steps: rec.ex_units_steps,
            tx_id: rec.tx_id,
            tx_cbor: rec.tx_cbor,
            spent_outrefs: rec.spent_outrefs,
            produced_outputs: rec.produced_outputs,
        };

        let parents = match base_lookup {
            Some(lookup) => match self.validate_tx_with_base_lookup(&tx, lookup) {
                Ok(p) => p,
                Err(_) => return Ok(false),
            },
            None => match self.validate_tx_against_live(&tx) {
                Ok(p) => p,
                Err(_) => return Ok(false),
            },
        };

        self.insert_validated_node(rec.accept_seq, tx, parents);
        Ok(true)
    }

    fn validate_tx_basic(&self, tx: &TxInput) -> Result<(), AdmitStatus> {
        if tx.submit_source != SUBMIT_SOURCE_NATIVE && tx.submit_source != SUBMIT_SOURCE_PEER {
            return Err(AdmitStatus::InvalidTx);
        }
        if tx.tx_cbor.is_empty() {
            return Err(AdmitStatus::InvalidTx);
        }
        if self.tx_id_to_seq.contains_key(&tx.tx_id) {
            return Err(AdmitStatus::DuplicateTx);
        }
        let mut seen_spent: AHashSet<&[u8]> = AHashSet::with_capacity(tx.spent_outrefs.len());
        for outref in &tx.spent_outrefs {
            if outref.is_empty() || !seen_spent.insert(outref.as_ref()) {
                return Err(AdmitStatus::InvalidTx);
            }
        }
        let mut seen_prod: AHashSet<&[u8]> = AHashSet::with_capacity(tx.produced_outputs.len());
        for (outref, _) in &tx.produced_outputs {
            if outref.is_empty()
                || !seen_prod.insert(outref.as_ref())
                || seen_spent.contains(outref.as_ref())
            {
                return Err(AdmitStatus::InvalidTx);
            }
            if self.uncommitted_utxos.contains_key(outref)
                || self.spent_uncommitted_outrefs.contains_key(outref)
                || self.spent_base_outrefs.contains_key(outref)
                || self.base_utxos.contains_key(outref)
            {
                return Err(AdmitStatus::InvalidTx);
            }
        }
        Ok(())
    }

    fn validate_tx_against_live(&self, tx: &TxInput) -> Result<SmallVec<[u64; 4]>, AdmitStatus> {
        self.validate_tx_with_base_lookup(tx, |outref| {
            if self.config.require_base_utxos {
                self.base_utxos.contains_key(outref)
            } else {
                true
            }
        })
    }

    fn validate_tx_with_base_lookup<F>(
        &self,
        tx: &TxInput,
        base_exists: F,
    ) -> Result<SmallVec<[u64; 4]>, AdmitStatus>
    where
        F: Fn(&[u8]) -> bool,
    {
        self.validate_tx_basic(tx)?;
        let mut parents: SmallVec<[u64; 4]> = SmallVec::new();
        for outref in &tx.spent_outrefs {
            if self.spent_base_outrefs.contains_key(outref)
                || self.spent_uncommitted_outrefs.contains_key(outref)
            {
                return Err(AdmitStatus::DoubleSpend);
            }
            if let Some(u) = self.uncommitted_utxos.get(outref) {
                if !parents.contains(&u.producer_seq) {
                    parents.push(u.producer_seq);
                }
            } else if !base_exists(outref.as_ref()) {
                return Err(AdmitStatus::MissingInput);
            }
        }
        parents.sort_unstable();
        Ok(parents)
    }

    fn validate_tx_staged(
        &self,
        tx: &TxInput,
        staged_tx_ids: &AHashSet<TxId>,
        staged_produced: &AHashMap<OutRef, u64>,
        staged_spent: &AHashSet<OutRef>,
    ) -> Result<SmallVec<[u64; 4]>, AdmitStatus> {
        if staged_tx_ids.contains(&tx.tx_id) {
            return Err(AdmitStatus::DuplicateTx);
        }
        self.validate_tx_basic(tx)?;
        for (outref, _) in &tx.produced_outputs {
            if staged_produced.contains_key(outref) || staged_spent.contains(outref) {
                return Err(AdmitStatus::InvalidTx);
            }
        }
        let mut parents: SmallVec<[u64; 4]> = SmallVec::new();
        for outref in &tx.spent_outrefs {
            if staged_spent.contains(outref)
                || self.spent_base_outrefs.contains_key(outref)
                || self.spent_uncommitted_outrefs.contains_key(outref)
            {
                return Err(AdmitStatus::DoubleSpend);
            }
            if let Some(&producer_seq) = staged_produced.get(outref) {
                if !parents.contains(&producer_seq) {
                    parents.push(producer_seq);
                }
            } else if let Some(u) = self.uncommitted_utxos.get(outref) {
                if !parents.contains(&u.producer_seq) {
                    parents.push(u.producer_seq);
                }
            } else if self.config.require_base_utxos && !self.base_utxos.contains_key(outref) {
                return Err(AdmitStatus::MissingInput);
            }
        }
        parents.sort_unstable();
        Ok(parents)
    }

    fn insert_validated_node(&mut self, accept_seq: u64, tx: TxInput, parents: SmallVec<[u64; 4]>) {
        for outref in &tx.spent_outrefs {
            if let Some(uncommitted) = self.uncommitted_utxos.remove(outref) {
                self.spent_uncommitted_outrefs
                    .insert(outref.clone(), (uncommitted.producer_seq, accept_seq));
            } else {
                self.spent_base_outrefs.insert(outref.clone(), accept_seq);
            }
        }

        for (outref, output) in &tx.produced_outputs {
            self.uncommitted_utxos.insert(
                outref.clone(),
                UncommittedUtxo {
                    producer_seq: accept_seq,
                    output: output.clone(),
                },
            );
        }

        for &p_seq in &parents {
            if let Some(parent_node) = self.txs.get_mut(&p_seq) {
                parent_node.children.push(accept_seq);
            }
        }

        let tx_bytes = tx.tx_cbor.len() as u64;
        let weight = self
            .config
            .compute_weight(tx_bytes, tx.ex_units_mem, tx.ex_units_steps);

        let node = TxNode {
            accept_seq,
            tx_id: tx.tx_id,
            submit_source: tx.submit_source,
            fee: tx.fee,
            ex_units_mem: tx.ex_units_mem,
            ex_units_steps: tx.ex_units_steps,
            tx_cbor: tx.tx_cbor,
            tx_bytes,
            weight,
            spent_outrefs: tx.spent_outrefs,
            produced_outputs: tx.produced_outputs,
            parents,
            children: SmallVec::new(),
            anc_fee: u128::from(tx.fee),
            anc_weight: u128::from(weight),
            anc_count: 1,
            desc_fee: u128::from(tx.fee),
            desc_weight: u128::from(weight),
            desc_count: 1,
        };

        self.tx_id_to_seq.insert(node.tx_id, accept_seq);
        self.total_tx_bytes += tx_bytes;
        self.txs.insert(accept_seq, node);
        // Defer CPFP fee-rate index recomputation so admission stays strictly O(1)
        // per transaction even on arbitrarily deep causal chains.
        self.cpfp_dirty = true;
    }

    /// Rebuilds exact CPFP ancestor/descendant stats and rate indices in O(N) for
    /// linear chains/trees (with exact deduplicated BFS fallback for merge/diamond
    /// subgraphs) whenever the DAG has mutated since the last CPFP query.
    pub fn ensure_cpfp_indices(&mut self) {
        if !self.cpfp_dirty {
            return;
        }
        self.ancestor_rate_index.clear();
        self.descendant_rate_index.clear();

        if self.txs.is_empty() {
            self.cpfp_dirty = false;
            return;
        }

        let seqs_asc: Vec<u64> = self.txs.keys().copied().collect();

        // Pass 1 (top-down, ascending accept_seq): exact ancestor sets.
        for &seq in &seqs_asc {
            let parents = self.txs[&seq].parents.clone();
            let (fee, weight) = {
                let n = &self.txs[&seq];
                (u128::from(n.fee), u128::from(n.weight))
            };
            let (anc_fee, anc_weight, anc_count) = match parents.len() {
                0 => (fee, weight, 1u32),
                1 => {
                    let p = &self.txs[&parents[0]];
                    (fee + p.anc_fee, weight + p.anc_weight, 1 + p.anc_count)
                }
                _ => {
                    let ancs = self.collect_ancestors_of_parents(&parents);
                    let mut sum_fee = fee;
                    let mut sum_weight = weight;
                    for &a_seq in &ancs {
                        let a = &self.txs[&a_seq];
                        sum_fee += u128::from(a.fee);
                        sum_weight += u128::from(a.weight);
                    }
                    (sum_fee, sum_weight, (ancs.len() + 1) as u32)
                }
            };
            let node = self.txs.get_mut(&seq).unwrap();
            node.anc_fee = anc_fee;
            node.anc_weight = anc_weight;
            node.anc_count = anc_count;
            self.ancestor_rate_index.insert(node.anc_key());
        }

        // Pass 2 (bottom-up, descending accept_seq): exact descendant sets.
        let mut has_multi_parent_in_subtree: AHashSet<u64> = AHashSet::new();
        for &seq in seqs_asc.iter().rev() {
            let (fee, weight, self_multi, children) = {
                let n = &self.txs[&seq];
                (
                    u128::from(n.fee),
                    u128::from(n.weight),
                    n.parents.len() > 1,
                    n.children.clone(),
                )
            };
            let any_child_multi = children.iter().any(|&c| {
                self.txs[&c].parents.len() > 1 || has_multi_parent_in_subtree.contains(&c)
            });
            if self_multi || any_child_multi {
                has_multi_parent_in_subtree.insert(seq);
            }

            let (desc_fee, desc_weight, desc_count) = if children.is_empty() {
                (fee, weight, 1u32)
            } else if !any_child_multi {
                let mut sum_fee = fee;
                let mut sum_weight = weight;
                let mut sum_count = 1u32;
                for &c in &children {
                    let cn = &self.txs[&c];
                    sum_fee += cn.desc_fee;
                    sum_weight += cn.desc_weight;
                    sum_count += cn.desc_count;
                }
                (sum_fee, sum_weight, sum_count)
            } else {
                let mut visited: AHashSet<u64> = AHashSet::new();
                let mut bfs: VecDeque<u64> = VecDeque::new();
                visited.insert(seq);
                bfs.push_back(seq);
                let mut sum_fee = 0u128;
                let mut sum_weight = 0u128;
                while let Some(cur) = bfs.pop_front() {
                    let n = &self.txs[&cur];
                    sum_fee += u128::from(n.fee);
                    sum_weight += u128::from(n.weight);
                    for &c in &n.children {
                        if visited.insert(c) {
                            bfs.push_back(c);
                        }
                    }
                }
                (sum_fee, sum_weight, visited.len() as u32)
            };

            let node = self.txs.get_mut(&seq).unwrap();
            node.desc_fee = desc_fee;
            node.desc_weight = desc_weight;
            node.desc_count = desc_count;
            self.descendant_rate_index.insert(node.desc_key());
        }

        self.cpfp_dirty = false;
    }

    fn collect_ancestors_of_parents(&self, direct_parents: &[u64]) -> Vec<u64> {
        let mut visited: AHashSet<u64> = AHashSet::new();
        let mut queue: VecDeque<u64> = VecDeque::new();
        for &p in direct_parents {
            if visited.insert(p) {
                queue.push_back(p);
            }
        }
        while let Some(seq) = queue.pop_front() {
            if let Some(node) = self.txs.get(&seq) {
                for &gp in &node.parents {
                    if visited.insert(gp) {
                        queue.push_back(gp);
                    }
                }
            }
        }
        visited.into_iter().collect()
    }

    /// O(prefix) retirement of own committed block through `wal_end_seq`.
    /// Newer chained descendants remain valid and anchored to the committed base.
    pub fn advance_committed_watermark(&mut self, wal_end_seq: u64) -> u64 {
        let to_retire: Vec<u64> = self
            .txs
            .range(..=wal_end_seq)
            .map(|(&seq, _)| seq)
            .collect();
        if to_retire.is_empty() {
            return 0;
        }
        let retired_count = to_retire.len() as u64;
        self.retire_committed_seqs_ascending(&to_retire);
        retired_count
    }

    /// Retires a causally-closed prefix/subset of transactions in strictly ascending
    /// `accept_seq` order (promoting their effects to committed base while preserving
    /// all surviving children).
    fn retire_committed_seqs_ascending(&mut self, seqs: &[u64]) {
        let retire_set: AHashSet<u64> = seqs.iter().copied().collect();

        for &seq in seqs {
            let Some(node) = self.txs.remove(&seq) else {
                continue;
            };
            self.tx_id_to_seq.remove(&node.tx_id);
            self.total_tx_bytes = self.total_tx_bytes.saturating_sub(node.tx_bytes);

            for outref in &node.spent_outrefs {
                self.spent_base_outrefs.remove(outref);
                self.base_utxos.remove(outref);
            }

            for (outref, output) in node.produced_outputs {
                if self.config.require_base_utxos || !self.base_utxos.is_empty() {
                    self.base_utxos.insert(outref.clone(), output);
                }
                // Either still live in uncommitted_utxos (now committed -> remove from overlay)
                // or spent by a surviving child (transition from spent_uncommitted -> spent_base).
                self.uncommitted_utxos.remove(&outref);
                if let Some((_producer, spender_seq)) =
                    self.spent_uncommitted_outrefs.remove(&outref)
                {
                    if !retire_set.contains(&spender_seq) {
                        self.spent_base_outrefs.insert(outref, spender_seq);
                    }
                }
            }

            for &child_seq in &node.children {
                if !retire_set.contains(&child_seq) {
                    if let Some(child) = self.txs.get_mut(&child_seq) {
                        child.parents.retain(|p| *p != seq);
                    }
                }
            }
        }

        self.cpfp_dirty = true;
    }

    fn recompute_descendants_from_parents(&mut self, parents: &AHashSet<u64>) {
        let mut affected: AHashSet<u64> = AHashSet::new();
        let mut queue: VecDeque<u64> = VecDeque::new();
        for &seq in parents {
            if self.txs.contains_key(&seq) && affected.insert(seq) {
                queue.push_back(seq);
            }
        }
        while let Some(seq) = queue.pop_front() {
            if let Some(node) = self.txs.get(&seq) {
                for &p in &node.parents {
                    if affected.insert(p) {
                        queue.push_back(p);
                    }
                }
            }
        }

        for seq in affected {
            let mut visited: AHashSet<u64> = AHashSet::new();
            let mut bfs: VecDeque<u64> = VecDeque::new();
            visited.insert(seq);
            bfs.push_back(seq);
            let mut sum_fee = 0u128;
            let mut sum_weight = 0u128;
            while let Some(cur) = bfs.pop_front() {
                if let Some(n) = self.txs.get(&cur) {
                    sum_fee += u128::from(n.fee);
                    sum_weight += u128::from(n.weight);
                    for &c in &n.children {
                        if visited.insert(c) {
                            bfs.push_back(c);
                        }
                    }
                }
            }
            let desc_count = visited.len() as u32;
            let node = self.txs.get_mut(&seq).unwrap();
            let old_key = node.desc_key();
            self.descendant_rate_index.remove(&old_key);
            node.desc_fee = sum_fee;
            node.desc_weight = sum_weight;
            node.desc_count = desc_count;
            self.descendant_rate_index.insert(node.desc_key());
        }
    }

    /// Evicts `roots` and their full transitive descendant closure in descending
    /// `accept_seq` order, cleanly restoring outputs of surviving parents back into
    /// `uncommitted_utxos`.
    fn evict_roots_and_descendants(&mut self, roots: &[u64]) -> (Vec<(u64, TxId)>, u64) {
        let mut evict_set: AHashSet<u64> = AHashSet::new();
        let mut queue: VecDeque<u64> = VecDeque::new();
        for &root in roots {
            if self.txs.contains_key(&root) && evict_set.insert(root) {
                queue.push_back(root);
            }
        }
        while let Some(seq) = queue.pop_front() {
            if let Some(node) = self.txs.get(&seq) {
                for &child in &node.children {
                    if evict_set.insert(child) {
                        queue.push_back(child);
                    }
                }
            }
        }

        if evict_set.is_empty() {
            return (Vec::new(), 0);
        }

        let mut surviving_parents: AHashSet<u64> = AHashSet::new();
        for &seq in &evict_set {
            if let Some(node) = self.txs.get(&seq) {
                for &p in &node.parents {
                    if !evict_set.contains(&p) {
                        surviving_parents.insert(p);
                    }
                }
            }
        }

        let mut evict_desc: Vec<u64> = evict_set.iter().copied().collect();
        evict_desc.sort_unstable_by(|a, b| b.cmp(a));

        let mut evicted_out = Vec::with_capacity(evict_desc.len());
        let mut freed_bytes = 0u64;

        for seq in evict_desc {
            let Some(node) = self.txs.remove(&seq) else {
                continue;
            };
            self.tx_id_to_seq.remove(&node.tx_id);
            self.total_tx_bytes = self.total_tx_bytes.saturating_sub(node.tx_bytes);
            freed_bytes += node.tx_bytes;
            if !self.cpfp_dirty {
                self.ancestor_rate_index.remove(&node.anc_key());
                self.descendant_rate_index.remove(&node.desc_key());
            }

            // Since children are evicted before parents, all produced outputs are
            // currently in `uncommitted_utxos`.
            for (outref, _) in &node.produced_outputs {
                self.uncommitted_utxos.remove(outref);
            }

            // Restore spent inputs: either un-spend base outref, or restore
            // parent's output back into `uncommitted_utxos`.
            for outref in &node.spent_outrefs {
                if self.spent_base_outrefs.remove(outref).is_some() {
                    continue;
                }
                if let Some((producer_seq, _spender)) =
                    self.spent_uncommitted_outrefs.remove(outref)
                {
                    if let Some(producer) = self.txs.get_mut(&producer_seq) {
                        producer.children.retain(|c| *c != seq);
                        if let Some((_, output_bytes)) = producer
                            .produced_outputs
                            .iter()
                            .find(|(o, _)| o.as_ref() == outref.as_ref())
                        {
                            self.uncommitted_utxos.insert(
                                outref.clone(),
                                UncommittedUtxo {
                                    producer_seq,
                                    output: output_bytes.clone(),
                                },
                            );
                        }
                    }
                }
            }

            evicted_out.push((seq, node.tx_id));
        }

        if !surviving_parents.is_empty() && !self.cpfp_dirty {
            self.recompute_descendants_from_parents(&surviving_parents);
        }

        (evicted_out, freed_bytes)
    }

    /// Reconciles a foreign operator's landed L1 block:
    /// 1. Retires any pending mempool txs included in `included_tx_ids` (preserving
    ///    all surviving chained descendants anchored to those newly committed outputs).
    /// 2. Deterministically cascades eviction to any remaining pending tx (and all
    ///    its descendants) spending an outref in `conflict_spent_outrefs`.
    /// 3. Updates tracked `base_utxos` with `conflict_spent_outrefs` and `produced_base_utxos`.
    ///
    /// Returns `(ForeignReconcileResult, all_removed_seqs)`.
    pub fn reconcile_foreign_block(
        &mut self,
        included_tx_ids: &[TxId],
        conflict_spent_outrefs: &[OutRef],
        produced_base_utxos: Vec<(OutRef, OutputBytes)>,
    ) -> Result<(ForeignReconcileResult, Vec<u64>), EngineError> {
        let mut included_seqs: Vec<u64> = Vec::new();
        let mut included_set: AHashSet<u64> = AHashSet::new();
        for tx_id in included_tx_ids {
            if let Some(&seq) = self.tx_id_to_seq.get(tx_id) {
                if included_set.insert(seq) {
                    included_seqs.push(seq);
                }
            }
        }
        included_seqs.sort_unstable();

        // Fail closed if an included child is missing its still-pending parent.
        for &seq in &included_seqs {
            let node = &self.txs[&seq];
            for &parent_seq in &node.parents {
                if !included_set.contains(&parent_seq) {
                    return Err(EngineError::InvalidArgument(format!(
                        "foreign block included tx seq {seq} without pending parent seq {parent_seq}"
                    )));
                }
            }
        }

        let included_removed: Vec<TxId> = included_seqs
            .iter()
            .map(|seq| self.txs[seq].tx_id)
            .collect();

        if !included_seqs.is_empty() {
            self.retire_committed_seqs_ascending(&included_seqs);
        }

        // Now check remaining pending txs against all outrefs spent by the foreign block.
        let mut conflict_roots: Vec<u64> = Vec::new();
        for outref in conflict_spent_outrefs {
            if let Some(&spender_seq) = self.spent_base_outrefs.get(outref) {
                conflict_roots.push(spender_seq);
            }
            self.base_utxos.remove(outref);
        }

        let (evicted_pairs, _freed) = self.evict_roots_and_descendants(&conflict_roots);
        let conflicted_evicted: Vec<TxId> = evicted_pairs.iter().map(|(_, id)| *id).collect();
        let mut removed_seqs: Vec<u64> =
            Vec::with_capacity(included_seqs.len() + evicted_pairs.len());
        removed_seqs.extend_from_slice(&included_seqs);
        removed_seqs.extend(evicted_pairs.iter().map(|(seq, _)| *seq));

        for (outref, output) in produced_base_utxos {
            self.base_utxos.insert(outref, output);
        }

        let result = ForeignReconcileResult {
            included_removed,
            conflicted_evicted,
            surviving_count: self.txs.len() as u64,
        };
        Ok((result, removed_seqs))
    }

    /// Deterministically evicts the lowest descendant-fee-rate subtrees (cascading
    /// to descendants) until the requested count or byte target is met.
    ///
    /// Stop rule:
    /// - If `max_tx_count == 0 && target_free_bytes == 0`: evicts nothing.
    /// - If only `max_tx_count > 0`: stops once `evicted.len() >= max_tx_count`.
    /// - If only `target_free_bytes > 0`: stops once `freed_bytes >= target_free_bytes`.
    /// - If both `> 0`: stops once either target is satisfied.
    pub fn evict_lowest_fee_subtree(
        &mut self,
        max_tx_count: usize,
        target_free_bytes: u64,
    ) -> EvictionResult {
        if max_tx_count == 0 && target_free_bytes == 0 {
            return EvictionResult {
                evicted: Vec::new(),
                freed_bytes: 0,
                remaining_count: self.txs.len() as u64,
            };
        }

        self.ensure_cpfp_indices();

        let mut all_evicted: Vec<(u64, TxId)> = Vec::new();
        let mut total_freed: u64 = 0;

        while let Some(&lowest_key) = self.descendant_rate_index.iter().next() {
            let (pairs, freed) = self.evict_roots_and_descendants(&[lowest_key.accept_seq]);
            all_evicted.extend(pairs);
            total_freed += freed;

            let hit_count = max_tx_count > 0 && all_evicted.len() >= max_tx_count;
            let hit_bytes = target_free_bytes > 0 && total_freed >= target_free_bytes;
            if hit_count || hit_bytes {
                break;
            }
        }

        EvictionResult {
            evicted: all_evicted,
            freed_bytes: total_freed,
            remaining_count: self.txs.len() as u64,
        }
    }

    /// Selects a strictly causally ordered batch of pending transactions without
    /// modifying the DAG. Every emitted transaction is guaranteed to appear after
    /// all of its pending parents.
    pub fn peek_causal_batch(
        &mut self,
        opts: BatchSelectionOptions,
        durable_head_seq: u64,
    ) -> Vec<SelectedTx> {
        if opts.max_txs == 0 || self.txs.is_empty() {
            return Vec::new();
        }
        match opts.order {
            OrderMode::AcceptSeq => self.peek_accept_seq(opts, durable_head_seq),
            OrderMode::AncestorFeeRate => {
                self.ensure_cpfp_indices();
                self.peek_ancestor_fee_rate(opts, durable_head_seq)
            }
        }
    }

    /// Selects a causally ordered batch and retires those transactions from the active
    /// DAG (promoting their outputs to committed base so remaining children stay valid).
    pub fn drain_ordered(
        &mut self,
        opts: BatchSelectionOptions,
        durable_head_seq: u64,
    ) -> Vec<SelectedTx> {
        let selected = self.peek_causal_batch(opts, durable_head_seq);
        if selected.is_empty() {
            return selected;
        }
        let mut seqs: Vec<u64> = selected.iter().map(|t| t.accept_seq).collect();
        seqs.sort_unstable();
        self.retire_committed_seqs_ascending(&seqs);
        selected
    }

    fn peek_accept_seq(
        &self,
        opts: BatchSelectionOptions,
        durable_head_seq: u64,
    ) -> Vec<SelectedTx> {
        let mut out = Vec::with_capacity(opts.max_txs.min(self.txs.len()));
        let mut skipped: AHashSet<u64> = AHashSet::new();
        let mut used_bytes = 0u64;
        let mut used_mem = 0u64;
        let mut used_steps = 0u64;

        for (&seq, node) in &self.txs {
            if !opts.include_undurable && seq > durable_head_seq {
                break;
            }
            if out.len() >= opts.max_txs {
                break;
            }
            if node.parents.iter().any(|p| skipped.contains(p)) {
                skipped.insert(seq);
                continue;
            }
            if used_bytes.saturating_add(node.tx_bytes) > opts.max_bytes
                || used_mem.saturating_add(node.ex_units_mem) > opts.max_ex_units_mem
                || used_steps.saturating_add(node.ex_units_steps) > opts.max_ex_units_steps
            {
                skipped.insert(seq);
                continue;
            }
            used_bytes += node.tx_bytes;
            used_mem += node.ex_units_mem;
            used_steps += node.ex_units_steps;
            out.push(node.to_selected(opts.include_cbor));
        }
        out
    }

    fn peek_ancestor_fee_rate(
        &self,
        opts: BatchSelectionOptions,
        durable_head_seq: u64,
    ) -> Vec<SelectedTx> {
        let mut out = Vec::with_capacity(opts.max_txs.min(self.txs.len()));
        let mut selected: AHashSet<u64> = AHashSet::new();
        let mut skipped: AHashSet<u64> = AHashSet::new();
        let mut used_bytes = 0u64;
        let mut used_mem = 0u64;
        let mut used_steps = 0u64;

        let mut iter = self.ancestor_rate_index.iter().rev().peekable();
        let mut recheck: BinaryHeap<AncestorRateKey> = BinaryHeap::new();

        loop {
            if out.len() >= opts.max_txs {
                break;
            }
            let next_key = match (iter.peek().copied().copied(), recheck.peek().copied()) {
                (Some(a), Some(b)) => {
                    if a >= b {
                        iter.next();
                        a
                    } else {
                        recheck.pop().unwrap()
                    }
                }
                (Some(a), None) => {
                    iter.next();
                    a
                }
                (None, Some(_)) => recheck.pop().unwrap(),
                (None, None) => break,
            };

            let seq = next_key.accept_seq;
            if selected.contains(&seq) || skipped.contains(&seq) {
                continue;
            }
            if !opts.include_undurable && seq > durable_head_seq {
                skipped.insert(seq);
                continue;
            }

            // Gather unselected ancestors of `seq`.
            let pkg = self.collect_unselected_ancestors(seq, &selected);
            if pkg
                .iter()
                .any(|&a| skipped.contains(&a) || (!opts.include_undurable && a > durable_head_seq))
            {
                skipped.insert(seq);
                continue;
            }

            let mut pkg_fee = 0u128;
            let mut pkg_weight = 0u128;
            let mut pkg_bytes = 0u64;
            let mut pkg_mem = 0u64;
            let mut pkg_steps = 0u64;
            for &a in &pkg {
                let n = &self.txs[&a];
                pkg_fee += u128::from(n.fee);
                pkg_weight += u128::from(n.weight);
                pkg_bytes = pkg_bytes.saturating_add(n.tx_bytes);
                pkg_mem = pkg_mem.saturating_add(n.ex_units_mem);
                pkg_steps = pkg_steps.saturating_add(n.ex_units_steps);
            }

            // If an ancestor was already emitted earlier and reduced this package's
            // effective rate, push the refreshed rate into `recheck` so higher-rate
            // packages go first.
            if cmp_rational(pkg_fee, pkg_weight, next_key.fee, next_key.weight) == Ordering::Less {
                recheck.push(AncestorRateKey {
                    fee: pkg_fee,
                    weight: pkg_weight,
                    accept_seq: seq,
                });
                continue;
            }

            if out.len() + pkg.len() > opts.max_txs
                || used_bytes.saturating_add(pkg_bytes) > opts.max_bytes
                || used_mem.saturating_add(pkg_mem) > opts.max_ex_units_mem
                || used_steps.saturating_add(pkg_steps) > opts.max_ex_units_steps
            {
                skipped.insert(seq);
                continue;
            }

            let mut pkg_sorted = pkg;
            pkg_sorted.sort_unstable();
            for a in pkg_sorted {
                if selected.insert(a) {
                    let n = &self.txs[&a];
                    used_bytes += n.tx_bytes;
                    used_mem += n.ex_units_mem;
                    used_steps += n.ex_units_steps;
                    out.push(n.to_selected(opts.include_cbor));
                }
            }
        }

        out
    }

    fn collect_unselected_ancestors(&self, root: u64, selected: &AHashSet<u64>) -> Vec<u64> {
        let mut visited: AHashSet<u64> = AHashSet::new();
        let mut queue: VecDeque<u64> = VecDeque::new();
        if !selected.contains(&root) {
            visited.insert(root);
            queue.push_back(root);
        }
        while let Some(seq) = queue.pop_front() {
            if let Some(node) = self.txs.get(&seq) {
                for &p in &node.parents {
                    if !selected.contains(&p) && visited.insert(p) {
                        queue.push_back(p);
                    }
                }
            }
        }
        visited.into_iter().collect()
    }

    /// Exhaustive structural invariant verifier for tests and debug builds.
    pub fn verify_invariants(&mut self) -> Result<(), String> {
        self.ensure_cpfp_indices();
        if self.txs.len() != self.tx_id_to_seq.len() {
            return Err("txs.len() != tx_id_to_seq.len()".into());
        }
        if self.txs.len() != self.ancestor_rate_index.len() {
            return Err("txs.len() != ancestor_rate_index.len()".into());
        }
        if self.txs.len() != self.descendant_rate_index.len() {
            return Err("txs.len() != descendant_rate_index.len()".into());
        }

        let mut sum_bytes = 0u64;
        for (&seq, node) in &self.txs {
            if node.accept_seq != seq {
                return Err(format!("node seq mismatch: {seq} vs {}", node.accept_seq));
            }
            if self.tx_id_to_seq.get(&node.tx_id) != Some(&seq) {
                return Err(format!("tx_id_to_seq mismatch for seq {seq}"));
            }
            sum_bytes += node.tx_bytes;

            for &p in &node.parents {
                if p >= seq {
                    return Err(format!("causal order violated: parent {p} >= child {seq}"));
                }
                let p_node = self
                    .txs
                    .get(&p)
                    .ok_or_else(|| format!("dangling parent {p} on child {seq}"))?;
                if !p_node.children.contains(&seq) {
                    return Err(format!("asymmetric edge parent {p} missing child {seq}"));
                }
            }
            for &c in &node.children {
                if c <= seq {
                    return Err(format!("causal order violated: child {c} <= parent {seq}"));
                }
                let c_node = self
                    .txs
                    .get(&c)
                    .ok_or_else(|| format!("dangling child {c} on parent {seq}"))?;
                if !c_node.parents.contains(&seq) {
                    return Err(format!("asymmetric edge child {c} missing parent {seq}"));
                }
            }

            // Recompute brute-force ancestors and descendants and compare.
            let ancs = self.collect_unselected_ancestors(seq, &AHashSet::new());
            let exp_anc_fee: u128 = ancs.iter().map(|a| u128::from(self.txs[a].fee)).sum();
            let exp_anc_w: u128 = ancs.iter().map(|a| u128::from(self.txs[a].weight)).sum();
            if node.anc_fee != exp_anc_fee
                || node.anc_weight != exp_anc_w
                || node.anc_count as usize != ancs.len()
            {
                return Err(format!("anc stats mismatch for seq {seq}"));
            }

            let mut desc_vis: AHashSet<u64> = AHashSet::new();
            let mut q = VecDeque::new();
            desc_vis.insert(seq);
            q.push_back(seq);
            while let Some(cur) = q.pop_front() {
                for &c in &self.txs[&cur].children {
                    if desc_vis.insert(c) {
                        q.push_back(c);
                    }
                }
            }
            let exp_desc_fee: u128 = desc_vis.iter().map(|d| u128::from(self.txs[d].fee)).sum();
            let exp_desc_w: u128 = desc_vis
                .iter()
                .map(|d| u128::from(self.txs[d].weight))
                .sum();
            if node.desc_fee != exp_desc_fee
                || node.desc_weight != exp_desc_w
                || node.desc_count as usize != desc_vis.len()
            {
                return Err(format!("desc stats mismatch for seq {seq}"));
            }

            if !self.ancestor_rate_index.contains(&node.anc_key()) {
                return Err(format!("missing ancestor_rate_index entry for seq {seq}"));
            }
            if !self.descendant_rate_index.contains(&node.desc_key()) {
                return Err(format!("missing descendant_rate_index entry for seq {seq}"));
            }
        }

        if sum_bytes != self.total_tx_bytes {
            return Err(format!(
                "total_tx_bytes drift: expected {sum_bytes}, tracked {}",
                self.total_tx_bytes
            ));
        }

        // Check overlay disjointness.
        for (outref, u) in &self.uncommitted_utxos {
            if !self.txs.contains_key(&u.producer_seq) {
                return Err("uncommitted_utxos references missing producer".into());
            }
            if self.spent_base_outrefs.contains_key(outref)
                || self.spent_uncommitted_outrefs.contains_key(outref)
            {
                return Err("outref simultaneously live and spent".into());
            }
        }
        for (outref, &(prod, spend)) in &self.spent_uncommitted_outrefs {
            if !self.txs.contains_key(&prod) || !self.txs.contains_key(&spend) {
                return Err("spent_uncommitted_outrefs references missing tx".into());
            }
            if self.spent_base_outrefs.contains_key(outref) {
                return Err("outref in both spent_base and spent_uncommitted".into());
            }
        }
        for spender in self.spent_base_outrefs.values() {
            if !self.txs.contains_key(spender) {
                return Err("spent_base_outrefs references missing spender".into());
            }
        }

        Ok(())
    }
}
