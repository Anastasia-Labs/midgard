import type {
  BlockReplayMaterial,
  ReplayedBlock,
  ReplayedLedgerBlockRoots,
} from "@al-ft/midgard-fault-proofs/replayed-ledger";
import {
  FraudProofL1CheckpointChangedError,
  FraudProofL1UnavailableError,
} from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { computeFraudProofRawL1PointId } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import { protocolParamsDatumIn } from "@al-ft/midgard-l1-follower";
import {
  type FactStore,
  protocolInitIn,
  type SqlTx,
} from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { assertWatcherStateQueueObservation } from "../state-queue/authenticated-state-queue-observation.parse-persisted-header.js";
import {
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherStateQueueHeaderObservation,
} from "../state-queue/authenticated-state-queue-observation.parse-persisted-header.js";
import type { WatcherUserEvent, WatcherUserEventKind } from "../user-event.js";
import { parseHubOracleOneShot } from "./hub-oracle-one-shot.js";
import type { WatcherObservationAuthority } from "./observation.js";
import { replayEventIds } from "./replay-events.js";
import { watcherReplayMaterial } from "./replay-material.js";
import type { WatcherReplayRetention } from "./replay-retention.js";
import {
  createWatcherLedgerWindowReader,
  watcherAdmittedHeader,
} from "./replay-source.window.js";
import { WATCHER_QUEUE_OUTPUTS_TABLE } from "./tables.js";
import {
  type WatcherUserEventIdentity,
  type WatcherUserEvents,
  type WatcherUserEventScripts,
  WatcherUserEventUnavailable,
} from "./user-events.js";

type OneShot = ReturnType<typeof parseHubOracleOneShot>;

/**
 * Whether the deployment's protocol init came strictly after `slot`: the
 * stored spend of its hub-oracle one-shot is later, and that spend created
 * the deployment's root. The root and the CorrectionLock are minted only
 * with the hub-oracle token, which only the tx spending the one-shot mints;
 * an outref is spent once, so no queue exists at or before `slot`.
 */
const initFollows = async (
  tx: SqlTx,
  oneShot: OneShot,
  slot: number,
): Promise<boolean> => {
  const init = await protocolInitIn(tx, oneShot);
  return (
    init !== null &&
    init.slot > slot &&
    (
      await tx.query(
        `SELECT 1 FROM ${WATCHER_QUEUE_OUTPUTS_TABLE} WHERE kind = 'root' AND tx_hash = ? AND from_slot = ? LIMIT 1`,
        [init.txHash, init.slot],
      )
    ).length === 1
  );
};

/**
 * Whether the replay checkpoint `depth` blocks below the follower's tip lies
 * at or below the follower's origin while the deployment's protocol init
 * followed that origin. The follower then holds no observation at that
 * point, but the queue there is empty, not missing: every ledger replays
 * from genesis. Anything else is not told apart.
 */
export const watcherReplayCheckpointPrecedesInit = (
  store: FactStore,
  input: Readonly<{ hubOracleOneShotOutRef: string; depth: number }>,
): Promise<boolean> => {
  const oneShot = parseHubOracleOneShot(input.hubOracleOneShotOutRef);
  return store.transaction("read", async (tx) => {
    const cursor = (
      await tx.query(
        "SELECT height, origin_slot, origin_hash FROM l1_follower_cursor",
      )
    )[0];
    if (cursor === undefined) return false;
    const origin = (
      await tx.query(
        "SELECT height FROM l1_blocks WHERE slot = ? AND hash = ?",
        [
          Number(cursor.origin_slot),
          Buffer.from(cursor.origin_hash as Uint8Array),
        ],
      )
    )[0];
    return (
      origin !== undefined &&
      Number(cursor.height) - input.depth + 1 <= Number(origin.height) &&
      (await initFollows(tx, oneShot, Number(cursor.origin_slot)))
    );
  });
};

/** Authenticated L1 material for replaying a block, and the transaction that committed it. */
export type ReplicaBlockMaterial = BlockReplayMaterial &
  Readonly<{ commitTxHash?: string }>;

export type WatcherFollowerReplaySource = Readonly<{
  readonly protocolFees: () => Promise<SDK.ProtocolFeesAndSlotConfig>;
  epoch(): number;
  /** The header as its authenticated admission carries it, or `undefined`
   * once the follower holds no node row of it. */
  headerAt(headerHash: string): Promise<SDK.Header | undefined>;
  /** The blocks inside the ledger window at the follower's tip, and the root
   * after the queue's newest block (`undefined` for an empty queue). */
  ledgerWindow(): Promise<{
    readonly blocks: readonly ReplayedLedgerBlockRoots[];
    readonly newestRoot: string | undefined;
  }>;
  /**
   * The ConfirmedState at the observation's point, or `null` when that point
   * precedes the deployment's protocol init: the queue is empty there, and
   * every ledger replays from genesis.
   */
  confirmed(
    observation: WatcherAuthenticatedStateQueueObservation,
  ): Promise<
    Readonly<{ state: SDK.ConfirmedState | null; current(): boolean }>
  >;
  /** Authenticated L1 material for replaying `block`, whose header is the one on L1. */
  materialFor(block: ReplayedBlock): Promise<ReplicaBlockMaterial>;
  /** The immutable `da_commitment` and `availability_challenge` the block's latest state-queue node carries. */
  daBinding(headerHash: string): Promise<
    Readonly<{
      daCommitment: string;
      availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
    }>
  >;
  checkpointDurable(endTime: bigint): void;
  close(): void;
}>;

/** The follower owns all authority; retained DA contributes no ledger entries. */
export const createWatcherFollowerReplaySource = (
  input: Readonly<{
    store: FactStore;
    userEvents: WatcherUserEvents;
    identity: WatcherUserEventIdentity;
    scripts: WatcherUserEventScripts;
    retention: WatcherReplayRetention;
    minimumCheckpointDepth: number;
    observationAuthority: WatcherObservationAuthority &
      Readonly<{ hubOracleOneShotOutRef: string }>;
  }>,
): WatcherFollowerReplaySource => {
  if (
    !Number.isSafeInteger(input.minimumCheckpointDepth) ||
    input.minimumCheckpointDepth < 2
  )
    throw new Error("replay checkpoint needs an explicit stable L1 depth");
  const oneShot = parseHubOracleOneShot(
    input.observationAuthority.hubOracleOneShotOutRef,
  );
  let generation = 0;
  let closed = false;
  const unsubscribe = input.store.onGeneration(({ rewound }) => {
    generation += 1;
    if (rewound.reset === true) input.retention.reset();
  });
  const headerFor = async ({
    headerHash: hash,
  }: ReplayedBlock): Promise<WatcherStateQueueHeaderObservation> => {
    const row = (
      await input.store.transaction("read", (tx) =>
        tx.query(
          `SELECT * FROM ${WATCHER_QUEUE_OUTPUTS_TABLE} WHERE kind = 'node' AND header_hash = ? ORDER BY (to_slot IS NULL) DESC, from_slot DESC LIMIT 1`,
          [Buffer.from(hash, "hex")],
        ),
      )
    )[0];
    if (row === undefined)
      throw new FraudProofL1UnavailableError(
        `header ${hash}'s authenticated admission is unavailable`,
      );
    const hex = (field: string) =>
      Buffer.from(row[field] as Uint8Array).toString("hex");
    const headerCborHex = hex("header_cbor");
    const nodeCbor = hex("state_queue_node_cbor");
    const blockHash = hex("anchor_block_hash");
    const slot = String(row.anchor_slot);
    const blockNo = String(row.anchor_height);
    const canonical = await input.store.pointStatus({
      slot: Number(slot),
      hash: Buffer.from(blockHash, "hex"),
    });
    if (canonical.kind !== "canonical")
      throw new FraudProofL1CheckpointChangedError(
        "replay admission left the canonical chain",
      );
    const node = Data.from(nodeCbor, SDK.StateQueueNode);
    return {
      headerHash: hash,
      headerCborHex,
      stateQueueNodeCborHex: nodeCbor,
      linkedListDatumCborHex: hex("datum_cbor"),
      daCommitment: node.da_commitment,
      availabilityChallenge: node.availability_challenge,
      queueOutRef: `${hex("tx_hash")}#${String(row.output_index)}`,
      nextHeaderHash:
        row.next_header_hash === null ? null : hex("next_header_hash"),
      observedTransactionHash: hex("anchor_tx_hash"),
      observedBlockHash: blockHash,
      observedSlot: slot,
      observedBlockNo: blockNo,
      observedChainPointId: computeFraudProofRawL1PointId({
        blockHash,
        blockNo,
        slot,
      }),
      finalityDepth: "1",
    };
  };
  const ledgerWindow = createWatcherLedgerWindowReader({
    store: input.store,
    slotConfig: input.retention.slotConfig,
    ledgerRetentionMs: Number(input.retention.ledgerRetentionMs),
  });
  return {
    epoch: () => generation,
    protocolFees: () =>
      input.store
        .transaction("read", (tx) =>
          protocolParamsDatumIn(
            tx,
            input.store.dialect,
            input.observationAuthority.protocolScriptHashes.protocolParamsMint,
          ),
        )
        .then(SDK.decodeProtocolParams),
    headerAt: (headerHash) => watcherAdmittedHeader(input.store, headerHash),
    ledgerWindow,
    confirmed: async (observation) => {
      assertWatcherStateQueueObservation(observation);
      if (
        closed ||
        observation.protocolScriptAuthorityDigest !==
          input.observationAuthority.authorityDigest ||
        observation.stateQueuePolicyId !==
          input.observationAuthority.protocolScriptHashes.stateQueueMint
      )
        throw new Error(
          "replay checkpoint observation has another deployment or a closed source",
        );
      if (
        BigInt(observation.nativePoint.finalityDepth) <
        BigInt(input.minimumCheckpointDepth)
      )
        throw new FraudProofL1UnavailableError(
          "checkpoint observation is below the configured stable depth",
        );
      const before = generation;
      const state = await input.store.transaction("read", async (tx) => {
        const point = observation.nativePoint;
        const block = (
          await tx.query("SELECT hash, height FROM l1_blocks WHERE slot = ?", [
            Number(point.slot),
          ])
        )[0];
        if (
          block === undefined ||
          Buffer.from(block.hash as Uint8Array).toString("hex") !==
            point.blockHash ||
          String(block.height) !== point.blockNo
        )
          throw new FraudProofL1CheckpointChangedError(
            "checkpoint observation left the canonical chain",
          );
        const cursor = (
          await tx.query("SELECT height FROM l1_follower_cursor")
        )[0];
        if (
          cursor === undefined ||
          Number(cursor.height) - Number(block.height) + 1 <
            input.minimumCheckpointDepth
        )
          throw new FraudProofL1UnavailableError(
            "checkpoint observation no longer meets the stable depth",
          );
        const roots = await tx.query(
          `SELECT tx_hash, output_index, datum_cbor FROM ${WATCHER_QUEUE_OUTPUTS_TABLE} WHERE kind = 'root' AND from_slot <= ? AND (to_slot IS NULL OR to_slot > ?)`,
          [Number(point.slot), Number(point.slot)],
        );
        // Before the protocol init the queue is empty, not missing. Only
        // that case is told apart: the init followed the point, and the
        // observation admitted an empty queue and no CorrectionLock there.
        // Anything else stays pending below.
        if (
          roots.length === 0 &&
          observation.finalizedQueue.length === 0 &&
          observation.finalizedCorrectionLock === null &&
          (await initFollows(tx, oneShot, Number(point.slot)))
        )
          return null;
        const root = roots[0];
        if (roots.length !== 1 || root === undefined)
          throw new FraudProofL1UnavailableError(
            "replay checkpoint has no unique confirmed-state root",
          );
        const outRef = `${Buffer.from(root.tx_hash as Uint8Array).toString("hex")}#${String(root.output_index)}`;
        if (
          observation.finalizedQueue[0]?.outRef !== outRef ||
          observation.finalizedQueue[0]?.headerHash !== null
        )
          throw new FraudProofL1CheckpointChangedError(
            "checkpoint root differs from its admitted queue observation",
          );
        const datum = Data.from(
          Buffer.from(root.datum_cbor as Uint8Array).toString("hex"),
          SDK.LinkedListDatum,
        );
        if (!("Root" in datum.data))
          throw new Error("confirmed-state output is not a root");
        const confirmed = Data.castFrom(
          datum.data.Root.data,
          SDK.ConfirmedState,
        );
        if (SDK.confirmedStateNextHeaderProtocolVersion(confirmed) === null)
          throw new Error("confirmed-state protocol identity is invalid");
        return confirmed;
      });
      return { state, current: () => !closed && before === generation };
    },
    materialFor: async (block) => {
      const before = generation;
      let fence:
        | Awaited<ReturnType<WatcherUserEvents["headerFence"]>>
        | undefined;
      try {
        if (closed)
          throw new FraudProofL1UnavailableError(
            "the follower replay source is closed",
          );
        const header = await headerFor(block);
        const node = Data.from(
          header.stateQueueNodeCborHex,
          SDK.StateQueueNode,
        );
        if (
          SDK.encodeHeaderCbor(node.header).toString("hex") !==
          header.headerCborHex
        )
          throw new Error("replay clock node carries another header");
        const blockTimeMs = Number(node.block_time);
        if (!Number.isSafeInteger(blockTimeMs) || blockTimeMs < 0)
          throw new Error(
            "authenticated replay commit clock is outside the safe time range",
          );
        fence = await input.userEvents.headerFence(header);
        const events = new Map<string, WatcherUserEvent>();
        const due = await replayEventIds({ ...input, header, block });
        for (const [kind, ids] of due)
          for (const id of ids)
            events.set(
              `${kind}:${id}`,
              await input.userEvents.event({
                kind,
                eventId: id,
                throughHeader: header,
              }),
            );
        const protocolFees = await input.store
          .transaction("read", (tx) =>
            protocolParamsDatumIn(
              tx,
              input.store.dialect,
              input.observationAuthority.protocolScriptHashes
                .protocolParamsMint,
              {
                slot: Number(header.observedSlot),
                hash: Buffer.from(header.observedBlockHash, "hex"),
              },
            ),
          )
          .then(SDK.decodeProtocolParams);
        await fence.refresh();
        const activeFence = fence;
        const material = watcherReplayMaterial({
          network: input.identity.network,
          header: block.header,
          blockTimeMs,
          event: async (kind: WatcherUserEventKind, id: string) => {
            if (!activeFence.current())
              throw new FraudProofL1CheckpointChangedError(
                "replay events were retired by a rewind",
              );
            const read = events.get(`${kind}:${id}`);
            if (read === undefined)
              throw new Error(
                "replay requested an event outside its authenticated admission set",
              );
            return read;
          },
        });
        return {
          ...material,
          protocolFees,
          commitTxHash: header.observedTransactionHash,
        };
      } catch (cause) {
        if (before !== generation || (fence !== undefined && !fence.current()))
          throw new FraudProofL1CheckpointChangedError(
            "replay admission changed while capturing its L1 material",
          );
        if (cause instanceof WatcherUserEventUnavailable)
          throw new FraudProofL1UnavailableError(cause.message, { cause });
        throw cause;
      }
    },
    daBinding: async (headerHash) => {
      if (closed)
        throw new FraudProofL1UnavailableError(
          "the follower replay source is closed",
        );
      // A node is re-created if an availability challenge opens or settles:
      // the latest row carries its immutable da_commitment and current challenge status.
      const row = (
        await input.store.transaction("read", (tx) =>
          tx.query(
            `SELECT state_queue_node_cbor FROM ${WATCHER_QUEUE_OUTPUTS_TABLE} WHERE kind = 'node' AND header_hash = ? ORDER BY (to_slot IS NULL) DESC, from_slot DESC LIMIT 1`,
            [Buffer.from(headerHash, "hex")],
          ),
        )
      )[0];
      if (row === undefined)
        throw new FraudProofL1UnavailableError(
          `header ${headerHash}'s authenticated admission is unavailable`,
        );
      const node = Data.from(
        Buffer.from(row.state_queue_node_cbor as Uint8Array).toString("hex"),
        SDK.StateQueueNode,
      );
      return {
        daCommitment: node.da_commitment,
        availabilityChallenge: node.availability_challenge,
      };
    },
    checkpointDurable: input.retention.checkpointDurable,
    close: () => {
      closed = true;
      unsubscribe();
      input.userEvents.close();
    },
  };
};
