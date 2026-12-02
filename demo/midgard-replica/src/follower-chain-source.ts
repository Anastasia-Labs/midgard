import { type L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { DaReader } from "@al-ft/midgard-da";
import {
  type RetainedPayloadReleases,
  retainedPayloadReplaySource,
} from "@al-ft/midgard-fault-proofs/retained-payload-replay-source";
import type { RetainedDaPayloadSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import {
  depth as blockDepth,
  type FactStore,
  isFinal as isFinalDepth,
  isSafe as isSafeDepth,
} from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { WatcherLedgerSnapshotPeer } from "./da/ledger-snapshot-fetch.js";
import type { WatcherFollowerReplaySource } from "./l1-follower/replay-source.js";
import { readWatcherQueueView } from "./l1-follower/view.js";
import type {
  ReplicaCanonicalChainState,
  ReplicaChainSource,
  ReplicaQueuedBlock,
} from "./landed-tip-replay.js";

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
  const releases: RetainedPayloadReleases = new Map();
  let activeBinding:
    | Readonly<{
        headerHash: string;
        binding: ReturnType<typeof retainedPayloadReplaySource>["binding"];
        envelopeAt: ReturnType<
          typeof retainedPayloadReplaySource
        >["envelopeAt"];
      }>
    | undefined;

  const makeRetained = () =>
    retainedPayloadReplaySource({
      ...(input.daReader === undefined ? {} : { daReader: input.daReader }),
      sources: input.daSources?.() ?? [],
      availability: {
        binding: input.replaySource.daBinding,
        ...(input.availabilityAuthority === undefined
          ? {}
          : { authority: input.availabilityAuthority }),
        releases,
      },
    });

  const readCanonicalState = async (): Promise<
    ReplicaCanonicalChainState | undefined
  > =>
    await input.store.transaction("read", async (tx) => {
      const cursor = (
        await tx.query("SELECT slot, height FROM l1_follower_cursor")
      )[0];
      if (cursor === undefined) return undefined;
      const tipSlot = Number(cursor.slot as number | string);
      const tipHeight = Number(cursor.height as number | string);

      const view = await readWatcherQueueView(tx, tipSlot);
      if (!view.healthy) return undefined;
      if (view.queue.length === 0 || view.root === null) return undefined;

      const linkedDatum = Data.from(
        view.root.datumCborHex,
        SDK.LinkedListDatum,
      );
      if (!("Root" in linkedDatum.data)) return undefined;
      const confirmed = Data.castFrom(
        linkedDatum.data.Root.data,
        SDK.ConfirmedState,
      );
      const rootHeight = view.root.anchorHeight;
      const isFinal =
        confirmed.headerHash === SDK.GENESIS_HEADER_HASH ||
        isFinalDepth(blockDepth(tipHeight, rootHeight), {
          securityParameter: input.securityParameter,
        });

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

      return {
        tipHeight,
        tipSlot,
        confirmed: {
          headerHash: confirmed.headerHash,
          utxosRoot: confirmed.utxoRoot,
          endTimeMs: confirmed.endTime,
          isFinal,
        },
        queue,
      };
    });

  return Object.freeze({
    epoch: input.replaySource.epoch,
    readCanonicalState,
    headerAt: input.replaySource.headerAt,
    payloadAt: (headerHash) => {
      const retained = makeRetained();
      activeBinding = {
        headerHash,
        binding: retained.binding,
        envelopeAt: retained.envelopeAt,
      };
      return retained.payloadAt(headerHash);
    },
    takePayloadEnvelope: (headerHash) => {
      if (activeBinding?.headerHash !== headerHash) return undefined;
      const envelope = activeBinding.envelopeAt(headerHash);
      activeBinding = undefined;
      return envelope;
    },
    materialFor: input.replaySource.materialFor,
    l1SlotConfig: input.l1SlotConfig,
    binding: {
      unbound: (headerHash) =>
        activeBinding?.headerHash === headerHash &&
        activeBinding.binding.unbound(headerHash),
      release: (headerHash) => {
        if (activeBinding?.headerHash === headerHash) {
          activeBinding.binding.release(headerHash);
          activeBinding = undefined;
        }
      },
    },
    ...(input.snapshotPeers === undefined
      ? {}
      : { snapshotPeers: input.snapshotPeers }),
  });
};
