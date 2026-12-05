# Modular Data Availability Backend (`@al-ft/midgard-da`) and Publish-Before-Commit

Status: Accepted (2026-12-02).

Related:
- [One pooled bond backs the whole DA committee](da-committee-bond-pool.md) *(amended: `RemoveUnavailableBlockAfterTimeout` + `DA slash` may execute on any challenged node in the state queue, not only the queue head)*
- [Separate Midgard into mg-sequencer, mg-node, and mg-challenger](node-sequencer-challenger-architecture.md)
- [Production L2 principles](../../agents/production-l2.md)
- [Withdraw-zero yielding](../../agents/withdraw-zero-yielding.md)

## Context

Midgard's data availability (DA) layer was previously coupled end-to-end to the home-brew libp2p DA committee:

1. **On-chain (`onchain/aiken`)**: `StateQueueNode.da_attestation` hardcoded the 4-state `StateQueueStatusV1` lifecycle (`Unattested | Attested | Challenged | Published`), forcing every committed block to start `Unattested` and wait for a separate 3-transaction `DAAT` ceremony (`Init -> AddSignatures -> ApplyToStateQueue`), with an `Unattested` append fence and timeout-removal validator. `state-queue.ak` and `correction-lock.ak` unconditionally required both `da_attestation_policy_id` and `availability_policy_id`.
2. **Off-chain publish (`mg-sequencer`, `da-committee-node`)**: `mg-sequencer` committed `Unattested` headers first and ran a Postgres-backed per-peer outbox (`da_payload_publications`, `da_payload_announcements`, `da-publication-reconciler`) coupled to committee `peer_id` / `signer_index`, while `da-committee-node` ran an L1 `OnChainLifecycleCoordinator`.
3. **Off-chain retrieval & challenges (`midgard-fault-proofs`, `midgard-replica`, `mg-node`, `mg-challenger`)**: `RetainedDaPayloadSource` and `retainedPayloadReplaySource` hardcoded libp2p peer framing, `Unattested` `unbound`/`RetainedPayloadReleases` retries, and committee `CommitmentV1` geometry. `mg-challenger` unconditionally required an availability wallet and challenge scripts.

To allow deployments to choose their own DA backend (e.g., Midgard's bonded DA committee or Celestia) and add future backends cleanly without touching `state-queue.ak` or core rollup callers, DA must sit behind clean on-chain and off-chain seams.

## Decision

### 1. Publish-before-L1-commit and removal of `Unattested`

Following the OP Stack Alt-DA model, **`mg-sequencer` always publishes a block's `DaPayloadEnvelopeV1` to the configured DA backend before submitting `CommitBlockHeader` to Cardano L1**. Every `StateQueueNode` is committed with an immutable `da_commitment: ByteArray` upfront:

```aiken
pub type AvailabilityChallengeStatus {
  Challenged { challenge_asset_name: AssetName }
  Published { terminal_commitment: ByteArray }
}

pub type StateQueueNode {
  header: HeaderV1,
  block_time: Int,
  da_commitment: ByteArray,
  availability_challenge: Option<AvailabilityChallengeStatus>,
  proven_fraud: Option<AssetName>,
}
```

- **No on-chain `scheme_id`**: each Midgard deployment fixes one DA scheme via its parameterized validators and signed `Deployment manifest`.
- **Immutable `da_commitment`**: 32-byte `commitment_hash_v1(CommitmentV1)` for `committee-v1`, or 40-byte `celestia_height (8B BE) || share_commitment (32B)` for `celestia-v1`.
- **Optional `availability_challenge`**: mirrors `proven_fraud: Option<AssetName>` for Cardano's eUTxO model (preventing duplicate concurrent challenges, infinite re-challenge griefing after `CloseChallenge`, and merge races during active challenges). Permanently `None` on non-challenge schemes (`celestia-v1`), where `availability_policy_id` is parameterized as `None` in `state-queue.ak` and `correction-lock.ak`.
- **Deleted on-chain machinery**: `Unattested`, `state_queue_yields.remove_unattested`, `RemoveUnattestedBlockAfterTimeout`, `AttachDaAttestation`, `CorrectionIdentity.AttestationTimeout`, the `da_attestation_timeout_v1` append fence, and the 3-transaction `DAAT` UTxO ceremony (`Init` / `AddSignatures` / `RescueStrandedAttestation` / `ApplyToStateQueue`).

### 2. Parameterized withdraw-zero `da_verifier` in `state_queue_yields.commit`

`state_queue_yields.commit` is parameterized by `da_verifier_script_hash: ScriptHash` and requires a zero-valued withdrawal from `Script(da_verifier_script_hash)` whose redeemer matches the shared envelope:

```aiken
pub type DaVerifierRedeemer {
  header_hash: HeaderHash,
  da_commitment: ByteArray,
  proof: Data,
}
```

`state_queue_yields.commit` pins `redeemer.header_hash == new_header_hash` and `redeemer.da_commitment == new_node.da_commitment`, keeping the parameter DAG strictly acyclic (`da_verifier` needs no `state_queue_policy_id`):

- **`committee_da_verifier`**: decodes `proof` as `(CommitmentV1, da_params_ref_input_index, pool_ref_input_index, signatures)`, verifies canonical `CommitmentV1` bound to `hub_oracle_policy_id` and `header_hash`, pins `commitment_hash_v1(commitment) == da_commitment`, verifies strictly-ascending packed 65-byte Ed25519 witnesses (`>= da_threshold`) against `DaParamsDatum.committee`, and requires `DA bond pool` to be `Bonded` with `backing >= da_bond_lovelace` — all in one L1 transaction.
- **`celestia_da_verifier` (Phase 1)**: parameterized by `celestia_authority: VerificationKeyHash`, verifies structural validity (`bytearray.length(header_hash) == 28`, `bytearray.length(da_commitment) == 40`, and big-endian `celestia_height > 0`) and requires `celestia_authority` in `tx.extra_signatories` (`required_signers`), with no `DA bond pool` and no `Availability challenge`. A future Phase 2 Blobstream/ZK light-client verifier swaps in solely by changing `da_verifier_script_hash` at deployment time with zero changes to `state-queue.ak`.

### 3. Amendment to `da-committee-bond-pool.md`: non-head `RemoveUnavailableBlockAfterTimeout`

`RemoveUnavailableBlockAfterTimeout` + `DA slash` may execute on **any** challenged node in the state queue (pruning its descendants first, then removing the target node against its predecessor — root or prior block node — matching `RemoveFraudulentBlockHeader`), rather than stalling up to 7 days until the withheld block reaches the queue head.

### 4. `@al-ft/midgard-da` off-chain seam (Hybrid Caller-First + Ports & Adapters)

`@al-ft/midgard-da` (`demo/midgard-da`) owns **block DA payloads only** (`ledgerSnapshot`, validation-trace defense, `soft-feed`, and operator mempool gossip remain on Midgard's node-to-node libp2p plane):

- **Keyless `DaReader`**: `scheme`, `deploymentIdentity`, `maxEnvelopeBytes`, `availabilityChallenge?: AvailabilityChallengeCapability` (read-only metadata + `recoverAttestedCommitment` — no wallets or L1 tx submission inside `@al-ft/midgard-da`), `fetch(ref: DaBlockRef, opts?) => Promise<VerifiedDaBlock>`, `preflight(opts?) => Promise<DaPreflightReport>`, and per-pass memoizer `createDaReadSnapshot(reader)`.
- **`DaPublisher extends DaReader`**: adds `maxPayloadInnerBytes(mode?)` and `publish(input: { headerHash, payloadEnvelopeCbor }, opts?) => Promise<DaCommitProof>`. `DaCommitProof` is Lucid-free (`{ scheme, daCommitment, verifierScriptHash, extraRefInputs: readonly OutRef[], encodeVerifierRedeemer(layout) }`) where `layout` maps any `OutRef` to its sorted reference-input index.
- **Pure in-process protocol engine + 3 tiny internal I/O ports**: `CommitteeLibp2pPort`, `CelestiaRpcPort`, and `CommitteeL1ReadPort`. All verification (`DaPayloadEnvelopeV1` unwrap, `DaPayload` decode, `HeaderV1` hash binding, Committee `CommitmentV1` + Ed25519 verification, Celestia 512B share/NMT/RFC-6962 share commitment verification, and `EvidenceProvenance` admission) executes inside one fail-closed funnel.
- **Concrete adapters**:
  1. `CommitteeDaBackend`: libp2p pre-commit submit (returning inline 65-byte Ed25519 witnesses from `da-committee-node`), peer failover + L1 `Published` carrier fallback, and `AvailabilityChallengeCapability`.
  2. `CelestiaDaBackend`: native `celestia-node` JSON-RPC client (`blob.Submit`, `blob.Get`, `header.NetworkHead`, optional multi-endpoint sticky `readRpcs` failover, `0600` token-file auth via `resolveCelestiaEnvConfig` / `createCelestiaDaBackendFromEnv`, validated 29B v0 namespace) with pure-TS share commitment verification, plus an OpenRPC v0.34.4 `MockCelestiaServer` test harness (with optional disk persistence, fault injection, and standalone `midgard-celestia-mock` CLI).
  3. `InMemoryDaBackend`: deterministic in-process adapter exercising the real verification pipeline for fast tests.

### 5. Stateless `mg-sequencer` and conditional `mg-challenger`

- `da-committee-node` verifies, persists, and returns its 65-byte Ed25519 signature witness directly in `handlePayloadSubmit`; its L1 `OnChainLifecycleCoordinator` is deleted.
- `mg-sequencer` publishes to `DaPublisher` before building `CommitBlockHeader` (using the existing validity-budget stabilization loop); `da_payload_publications`, `da_payload_announcements`, `da-publication-reconciler`, and `attestation-timeout-correction` are deleted (while `reconcile da-attested` remains as a read-only on-chain commitment diagnostic).
- `DeploymentManifest` discriminates by `da.scheme` (`"committee-v1" | "celestia-v1"`) with top-level `availabilityChallenge` (`null` for `celestia-v1`, where `validationDispute.disputeBondLovelace` carries the validation-dispute bond instead), and `DeploymentReleaseBindings` discriminates by `da.mode`, allowing `celestia-v1` deployments to omit committee/bond/challenge contracts and deploy without `MIDGARD_DA_AVAILABILITY_*` (configuring `MIDGARD_DA_SCHEME`, `MIDGARD_CELESTIA_NAMESPACE`, `MIDGARD_CELESTIA_MAX_BLOB_BYTES`, and `MIDGARD_DISPUTE_BOND_LOVELACE` instead), and allowing `mg-challenger` to mount its `Availability challenge` reconciler only when `da.availabilityChallenge !== undefined`.

## Consequences

- **Net deletion across the stack**: removes `Unattested`, the 3-tx `DAAT` ceremony, `da-publication-reconciler`, two Postgres outbox tables, `da-committee-node`'s L1 attestation coordinator, and `midgard-fault-proofs`'s `unbound` / `RetainedPayloadReleases` state machine.
- **Faster Committee DA finality**: blocks land already attested in a single Cardano L1 transaction instead of four transactions across multiple L1 blocks.
- **Pluggable DA without core churn**: adding Celestia Phase-2 Blobstream/ZK or another DA layer requires a new `da_verifier` Aiken script and an adapter inside `@al-ft/midgard-da`, with zero changes to `state-queue.ak`, `midgard-replica`, `mg-node`, or `mg-sequencer`.
- **Breaking pre-launch schema change**: replaces `StateQueueNode`, `CorrectionLock`, and `mg-sequencer` DB schema in place under [prelaunch format replacement](prelaunch-format-replacement.md).
