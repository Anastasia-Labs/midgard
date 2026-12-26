# Modular Data Availability Backend (`@al-ft/midgard-da`) and Publish-Before-Commit

Accepted on 2026-12-02. Updated for committee blobs on 2026-12-11. The local Preprod candidate below groups proofs for an ordered append.

Related:
- [One pooled bond backs the whole DA committee](da-committee-bond-pool.md) *(amended: `RemoveUnavailableBlockAfterTimeout` + `DA slash` may execute on any challenged node in the state queue, not only the queue head)*
- [Separate Midgard into mg-sequencer, mg-node, and mg-challenger](node-sequencer-challenger-architecture.md)
- [Production L2 principles](../../agents/production-l2.md)
- [Withdraw-zero yielding](../../agents/withdraw-zero-yielding.md)

## Context

Midgard's data availability (DA) layer was previously coupled end-to-end to the home-brew libp2p DA committee:

<!-- doc-links:historical -->
1. **On-chain (`onchain/aiken`)**: `StateQueueNode.da_attestation` hardcoded the 4-state `StateQueueStatusV1` lifecycle (`Unattested | Attested | Challenged | Published`), forcing every committed block to start `Unattested` and wait for a separate 3-transaction `DAAT` ceremony (`Init -> AddSignatures -> ApplyToStateQueue`), with an `Unattested` append fence and timeout-removal validator. `state-queue.ak` and `correction-lock.ak` unconditionally required both `da_attestation_policy_id` and `availability_policy_id`.
2. **Off-chain publish (`mg-sequencer`, `da-committee-node`)**: `mg-sequencer` committed `Unattested` headers first and ran a Postgres-backed per-peer outbox (`da_payload_publications`, `da_payload_announcements`, `da-publication-reconciler`) coupled to committee `peer_id` / `signer_index`, while `da-committee-node` ran an L1 `OnChainLifecycleCoordinator`.
3. **Off-chain retrieval & challenges (`midgard-fault-proofs`, `midgard-replica`, `mg-node`, `mg-challenger`)**: `RetainedDaPayloadSource` and `retainedPayloadReplaySource` hardcoded libp2p peer framing, `Unattested` `unbound`/`RetainedPayloadReleases` retries, and committee `CommitmentV1` geometry. `mg-challenger` unconditionally required an availability wallet and challenge scripts.

To allow deployments to choose their own DA backend (e.g., Midgard's bonded DA committee or Celestia) and add future backends cleanly without touching `state-queue.ak` or core rollup callers, DA must sit behind clean on-chain and off-chain seams.

## Decision

### 1. Publish-before-L1-commit and removal of `Unattested`

The sequencer obtains the configured backend's proof before submitting
`CommitBlockHeader` on Cardano. Each state queue node carries an immutable
`da_commitment` from its first appearance on chain.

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

`state_queue_yields.commit` is parameterized by `da_verifier_script_hash: ScriptHash` and requires a zero-valued withdrawal from `Script(da_verifier_script_hash)` whose redeemer is a list of one through twenty proof envelopes. A single header still requires a one-element list. This changes the withdrawal data for both DA schemes. Rebuild and publish the deployment and its reference scripts together before sending these transactions.

Each item has this shape.

```aiken
pub type DaVerifierRedeemer {
  header_hash: HeaderHash,
  da_commitment: ByteArray,
  proof: Data,
}
```

`state_queue_yields.commit` starts at `new_block_output_index`. It matches each proof's header hash and commitment to that queue node in order, follows the links and accounts for every minted node token. The last link is empty. The verifier needs no queue policy ID.

Only the first node takes due user events. When its interval reaches the commit time T, the same operator may append ordinary L2 successors at that slot. These cover (T, T], each with a nonempty transaction set and its own parent hash, state transition, DA commitment, fees and challenge rights. They share a Cardano transaction and may have equal timestamps. Identify a node by its header hash and outref. A later correction can preserve part of the append. A merge can settle a mature prefix ending within an append or spanning several appends.

- **`committee_da_verifier`** decodes the first proof as `(CommitmentV1, da_params_ref_input_index, pool_ref_input_index, signatures)`. It authenticates the governed committee and bonded pool once. The pool must cover at least `da_bond_lovelace`. Each following proof contains `(payload_byte_length, tranche_descriptors, signatures)`. The verifier and challenge readers rebuild that child's full commitment with the first entry's version, deployment identity and response geometry, and the child's own envelope header hash. Each commitment must be canonical, match its node's commitment hash and carry its own threshold of strictly ascending packed 65-byte Ed25519 witnesses. A signature on one child grants no authority over another.
- **`celestia_da_verifier` (Phase 1)**: parameterized by `celestia_authority: VerificationKeyHash`, verifies structural validity (`bytearray.length(header_hash) == 28`, `bytearray.length(da_commitment) == 40`, and big-endian `celestia_height > 0`) and requires `celestia_authority` in `tx.extra_signatories` (`required_signers`), with no `DA bond pool` and no `Availability challenge`. A future Phase 2 Blobstream/ZK light-client verifier swaps in solely by changing `da_verifier_script_hash` at deployment time with zero changes to `state-queue.ak`.

### 3. Amendment to `da-committee-bond-pool.md`: non-head `RemoveUnavailableBlockAfterTimeout`

`RemoveUnavailableBlockAfterTimeout` + `DA slash` may execute on **any** challenged node in the state queue (pruning its descendants first, then removing the target node against its predecessor — root or prior block node — matching `RemoveFraudulentBlockHeader`), rather than stalling up to 7 days until the withheld block reaches the queue head.

#### An open challenge on a removed node

A correction may remove a descendant with its own pending challenge. A fraud correction can also remove a challenged node directly. In both cases the queue burn and the challenge terminal update form one Cardano transaction. The terminal retains the same NFT, assets, challenger, response deadline and settlement cursor. Its `detached` field changes from false to true. The availability spending validator authenticates the queue policy through the terminal's deployment Hub and requires the corresponding header burn. The queue validator requires the detached terminal output whenever it removes a node with a live challenge, except for the unavailable target settled by its own timeout.

The record and tranches stay live. Tranches settle in order under their original deadlines. After the last settlement, Close consumes only the record and terminal, burns both NFTs and pays the original challenger the remaining reserve plus record rent less the bounded close fee. The detached close never spends the DA pool. A separate queue entry with the same header hash has its own challenge asset name. Clients select the original detached challenge by both identifiers.

This candidate changes the terminal datum, the availability spending redeemer and the fraud-removal yield's parameters. Use a fresh deployment with matching scripts, manifest and clients. Existing deployments retain the contract version they published.

### 4. Publishing and reading block data

The [DA package](../../../demo/midgard-da) carries block data. Ledger
snapshots, validation-trace defense, soft feeds and mempool gossip use
the node network independently.

- For `committee-v1`, the sequencer streams selected transactions and
  adjacent transition-step and event-to-step pairs to its DA thread.
  [The client](../../../demo/midgard-da/src/blob-client.start.ts) cuts
  compressed blobs, offers them to first hops and seals the final
  selection. A retry of a sealed header uses its stored manifest.
- Each [member](../../../demo/da-committee-node/src/member/committee-member.ts)
  checks the blobs, reconstructs six roots and builds the commitment over
  the exact bytes in manifest order. It persists its hold before publishing
  the attestation. The producer verifies distinct witnesses and packs
  them in signer order for the verifier withdrawal.
- Readers request a manifest by header hash and fetch blobs by id.
  [Reconstruction](../../../demo/midgard-fault-proofs/src/transition-trace/fetch.da-blob-block-fetch.ts)
  passes the ordered bytes to the caller for verification. A challenge response
  must preserve the committed bytes, including compression and boundaries.
- For `celestia-v1`, `CelestiaDaBackend` uses `DaPublisher` and `DaReader`
  with the Celestia RPC and share-commitment verification. The in-memory
  adapter supports deterministic tests.

### 5. Deployment and challenge selection

- `DeploymentManifest` discriminates by `da.scheme` (`"committee-v1" | "celestia-v1"`) with top-level `availabilityChallenge` (`null` for `celestia-v1`, where `validationDispute.disputeBondLovelace` carries the validation-dispute bond instead), and `DeploymentReleaseBindings` discriminates by `da.mode`, allowing `celestia-v1` deployments to omit committee/bond/challenge contracts and deploy without `MIDGARD_DA_AVAILABILITY_*` (configuring `MIDGARD_DA_SCHEME`, `MIDGARD_CELESTIA_NAMESPACE`, `MIDGARD_CELESTIA_MAX_BLOB_BYTES`, and `MIDGARD_DISPUTE_BOND_LOVELACE` instead), and allowing `mg-challenger` to mount its `Availability challenge` reconciler only when `da.availabilityChallenge !== undefined`.

## Consequences

- **Net deletion across the stack**: removes `Unattested`, the 3-tx `DAAT` ceremony, `da-publication-reconciler`, two Postgres outbox tables, `da-committee-node`'s L1 attestation coordinator, and `midgard-fault-proofs`'s `unbound` / `RetainedPayloadReleases` state machine.
- **Faster Committee DA finality**: blocks land already attested in a single Cardano L1 transaction instead of four transactions across multiple L1 blocks.
- The state queue checks the deployment's verifier. A new DA scheme must also provide publication, retrieval and verification to its off-chain callers.
- **Breaking pre-launch schema change**: replaces `StateQueueNode`, `CorrectionLock`, and `mg-sequencer` DB schema in place under [prelaunch format replacement](prelaunch-format-replacement.md).
