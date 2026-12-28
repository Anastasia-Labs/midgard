import { isDeepStrictEqual } from "node:util";

import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { DaChallengeStatus, DaReader } from "@al-ft/midgard-da";
import { retainedPayloadReplaySource } from "@al-ft/midgard-fault-proofs/retained-payload-replay-source";
import type { RetainedDaPayloadSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  type Cursor,
  depth as blockDepth,
  type FactStore,
  heightAtDepth,
  isFinal as isFinalDepth,
  isSafe as isSafeDepth,
  type SqlTx,
  tipIn,
} from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { WatcherLedgerSnapshotPeer } from "./da/ledger-snapshot-fetch.js";
import { deepFreeze } from "./l1-follower/observation.memo.js";
import type { WatcherFollowerReplaySource } from "./l1-follower/replay-source.js";
import { WATCHER_QUEUE_OUTPUTS_TABLE } from "./l1-follower/tables.js";
import { readWatcherQueueView } from "./l1-follower/view.js";
import type {
  ReplicaCanonicalChainState,
  ReplicaChainSource,
  ReplicaQueuedBlock,
} from "./landed-tip-replay.js";

const decodeRoot = (hex: string) => {
  const datum = Data.from(hex, SDK.LinkedListDatum);
  return "Root" in datum.data
    ? Data.castFrom(datum.data.Root.data, SDK.ConfirmedState)
    : undefined;
};

// Merges can replace the root faster than it reaches final depth. Read only
// the root live at the rollback boundary on the same snapshot as the tip.
// A queued header's mint height says nothing about when its merge landed.
const finalAnchorAt = async (tx: SqlTx, height: number) => {
  const roots = await tx.query(
    `SELECT r.datum_cbor FROM l1_blocks b
     JOIN ${WATCHER_QUEUE_OUTPUTS_TABLE} r
       ON r.from_slot <= b.slot AND (r.to_slot IS NULL OR r.to_slot > b.slot)
     WHERE b.height = ? AND r.kind = 'root'`,
    [height],
  );
  if (roots.length !== 1) return undefined;
  const state = decodeRoot(
    Buffer.from(roots[0]!.datum_cbor as Uint8Array).toString("hex"),
  );
  return state === undefined
    ? undefined
    : {
        headerHash: state.headerHash,
        utxosRoot: state.utxoRoot,
      };
};

/**
 * Concrete `ReplicaChainSource` backed by the shared keyless L1 follower
 * (`FactStore` + `WatcherFollowerReplaySource`) and retained-DA libp2p sources.
 * Used directly by `mg-node`'s eager landed-tip driver.
 */
export const createFollowerReplicaChainSource = (
  input: Readonly<{
    store: FactStore;
    replaySource: WatcherFollowerReplaySource;
    l1SlotConfig: L1SlotConfig;
    /** L1 confirmation depth (`cd`) at which a queued block promotes from `landed` to `safe`. */
    releaseDepth: number;
    /** L1 security parameter (`k`, i.e. `automaticRecoveryMaxDepth`): confirmed state promotes to `final` at depth > k. */
    securityParameter: number;
    /** Modular `@al-ft/midgard-da` reader (`CelestiaDaBackend`, `CommitteeDaBackend`, or `InMemoryDaBackend`). */
    daReader?: DaReader;
    daSources?: () => readonly RetainedDaPayloadSource[];
    availabilityAuthority?: () => SDKDa.DaPayloadAvailabilityAuthority;
    snapshotPeers?: () => readonly WatcherLedgerSnapshotPeer[];
  }>,
): ReplicaChainSource => {
  const toChallengeStatus = (
    status: SDK.DaAvailabilityChallengeStatus | null,
  ): DaChallengeStatus | null => {
    if (status === null) return null;
    if ("Challenged" in status) {
      return {
        kind: "Challenged",
        challengeAssetName: status.Challenged.challenge_asset_name,
      };
    }
    return {
      kind: "Published",
      terminalCommitment: status.Published.terminal_commitment,
    };
  };

  const fetchPayload = async (headerHash: string): Promise<Buffer> => {
    if (input.daReader !== undefined) {
      const { daCommitment, availabilityChallenge } =
        await input.replaySource.daBinding(headerHash);
      const verified = await input.daReader.fetch({
        headerHash,
        daCommitment: Buffer.from(daCommitment, "hex"),
        challengeStatus: toChallengeStatus(availabilityChallenge),
      });
      return verified.payloadEnvelopeCbor;
    }
    const retained = retainedPayloadReplaySource({
      sources: input.daSources?.() ?? [],
      availability: {
        binding: input.replaySource.daBinding,
        ...(input.availabilityAuthority === undefined
          ? {}
          : { authority: input.availabilityAuthority }),
      },
    });
    await retained.payloadAt(headerHash);
    return retained.envelopeAt(headerHash)!;
  };

  // DA retries can poll the same cursor many times. Only reuse the decoded
  // queue at that exact point, rewind generation and prune boundary.
  let last: { cursor: Cursor; state: ReplicaCanonicalChainState } | undefined;
  const readCanonicalState = async (): Promise<
    ReplicaCanonicalChainState | undefined
  > =>
    await input.store.transaction("read", async (tx) => {
      const cursor = await tipIn(tx, input.store.dialect);
      if (last !== undefined && isDeepStrictEqual(last.cursor, cursor))
        return last.state;
      last = undefined;
      if (cursor === null) return undefined;
      const {
        height: tipHeight,
        point: { slot: tipSlot },
      } = cursor;

      const view = await readWatcherQueueView(tx, tipSlot);
      if (!view.healthy) return undefined;
      if (view.queue.length === 0 || view.root === null) return undefined;

      const confirmed = decodeRoot(view.root.datumCborHex);
      if (confirmed === undefined) return undefined;
      const rootHeight = view.root.anchorHeight;
      const isFinal =
        confirmed.headerHash === SDK.GENESIS_HEADER_HASH ||
        isFinalDepth(blockDepth(tipHeight, rootHeight), {
          securityParameter: input.securityParameter,
        });

      const finalAnchor = isFinal
        ? undefined
        : await finalAnchorAt(
            tx,
            heightAtDepth(tipHeight, input.securityParameter + 1),
          );

      const queue: ReplicaQueuedBlock[] = view.headers.map((entry) => {
        const node = Data.from(entry.stateQueueNodeCborHex, SDK.StateQueueNode);
        const anchorHeight = Number(entry.observedBlockNo);
        const anchorSlot = Number(entry.observedSlot);
        return {
          headerHash: entry.headerHash,
          prevHeaderHash: node.header.prevHeaderHash,
          header: node.header,
          blockTimeMs: Number(node.block_time),
          anchorSlot,
          anchorHeight,
          headLevel: isSafeDepth(blockDepth(tipHeight, anchorHeight), {
            confirmationDepth: input.releaseDepth,
          })
            ? "safe"
            : "landed",
        };
      });

      const state = deepFreeze({
        tipHeight,
        tipSlot,
        confirmed: {
          headerHash: confirmed.headerHash,
          utxosRoot: confirmed.utxoRoot,
          endTimeMs: confirmed.endTime,
          isFinal,
        },
        ...(finalAnchor === undefined ? {} : { finalAnchor }),
        queue,
      });
      last = { cursor, state };
      return state;
    });

  return Object.freeze({
    epoch: input.replaySource.epoch,
    readCanonicalState,
    protocolFees: input.replaySource.protocolFees,
    headerAt: input.replaySource.headerAt,
    payloadAt: fetchPayload,
    materialFor: input.replaySource.materialFor,
    l1SlotConfig: input.l1SlotConfig,
    ...(input.snapshotPeers === undefined
      ? {}
      : { snapshotPeers: input.snapshotPeers }),
  });
};
