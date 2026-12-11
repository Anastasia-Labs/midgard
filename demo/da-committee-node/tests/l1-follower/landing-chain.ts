import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { buildDaCommitmentV1 } from "@al-ft/midgard-core/da-commitment";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  applyChainSyncEvent,
  decodeBlock,
  type FactStore,
  openPostgresFactStore,
  type OutRef,
  stepSettled,
  type TrackedSet,
} from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  type SimOutput,
  simStoreOptions,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { expect, onTestFinished } from "vitest";

import { committeeProjection } from "../../src/l1/follower/projection.js";
import { HeldBlocks } from "../../src/store/held-blocks.js";
import {
  openTestCommitteeStore,
  testStoreDatabase,
} from "../helpers/committee-store.js";
import { BACKFILL, blobRoot, testPool } from "../helpers/held-blocks.js";
import {
  nodeDatum,
  queueOutput,
  SIM_K,
  SIM_QUEUE,
  simHeader,
} from "./queue-sim-traffic.js";

/** The geometry of the production deployment's commitments. */
const GEOMETRY = {
  chunkByteLength: 14_020,
  trancheByteLength: 4_194_304,
  maxTrancheCount: 16,
};

/** A queue header and the `CommitmentV1` that lands with it. */
export type LandingHeader = Readonly<{
  header: SDK.Header;
  /** Lowercase hex, as the queue table stores it. */
  headerHash: string;
  /** The commitment's CBOR, as the member holds it. */
  commitment: Buffer;
  /** `commitment_hash_v1` of `commitment`, lowercase hex. */
  daCommitment: string;
  /** The block's one blob. */
  blob: Buffer;
}>;

/** The header numbered `nonce`, with the commitment of `payload`. */
export const landingHeader = (
  nonce: number,
  payload = `payload of ${nonce.toString()}`,
): LandingHeader => {
  const header = simHeader(nonce, "00".repeat(28), 1_600_000_000_000 + nonce);
  const headerHash = SDKStateQueue.stateQueueHeaderHash(header);
  const blob = Buffer.from(payload);
  const built = buildDaCommitmentV1({
    deploymentIdentity: "11".repeat(28),
    headerHash,
    blobs: [blob],
    geometry: GEOMETRY,
  });
  return {
    header,
    headerHash,
    commitment: built.cbor,
    daCommitment: built.hash.toString("hex"),
    blob,
  };
};

/** The node output of `header`, linking to `link`. */
export const nodeOutput = (
  header: LandingHeader,
  link: string | null = null,
): SimOutput =>
  queueOutput(
    `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${header.headerHash}`,
    nodeDatum(header.header, header.daCommitment, link),
  );

/** The follower status of a follower at the tip that is not rebuilding. */
export const AT_TIP = { atTip: true, replaying: false } as const;

/** Every address the follower tracks, and one more: a reset at start. */
const grown = (tracked: TrackedSet): TrackedSet => ({
  ...tracked,
  addresses: new Set([...tracked.addresses, `61${"77".repeat(28)}`]),
});

/**
 * A committee member's database: the committee store, its block store, and
 * the follower with the committee's queue derivation, initialized at the
 * simulator's origin. `reads` is the follower's read side, counting each
 * transaction and rewind read it serves.
 */
export const openLandingChain = async () => {
  const database = await testStoreDatabase();
  const committee = await openTestCommitteeStore(database);
  const base = simStoreOptions(
    [committeeProjection(SIM_QUEUE)],
    SIM_K,
    "postgres",
  );
  const open = (trackedSet: TrackedSet): FactStore =>
    openPostgresFactStore({
      ...base,
      trackedSet,
      connection: { connectionString: database.url, maxConnections: 2 },
      writerLease: async () => committee.instanceLock.followerWriterLease(),
    });
  let store = open(base.trackedSet);
  onTestFinished(() => store.close());
  expect(await store.start()).toMatchObject({ kind: "ready" });
  expect(await store.initialize(SIM_ORIGIN)).toMatchObject({
    kind: "initialized",
  });
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const blobs = new DaBlobStore(await blobRoot());
  const held = new HeldBlocks(testPool(database.url), blobs);
  const counts = { transactions: 0, rewinds: 0 };
  const reads: Pick<FactStore, "transaction" | "rewindsSince"> = {
    transaction: (mode, run, options) => {
      counts.transactions += 1;
      return store.transaction(mode, run, options);
    },
    rewindsSince: (after) => {
      counts.rewinds += 1;
      return store.rewindsSince(after);
    },
  };
  const apply = async (
    event: Parameters<typeof applyChainSyncEvent>[1],
  ): Promise<void> => {
    expect(stepSettled(await applyChainSyncEvent(store, event))).toBe(true);
  };

  /** Lands one block of `txs`; returns its slot and its txs' hashes. */
  const forwardTxs = async (txs: readonly SimTx[]) => {
    const step = chain.forward(txs);
    await apply(step.event);
    return {
      slot: chain.tip.point.slot,
      txHashes: step.encoded.txHashes,
    };
  };

  return {
    store: () => store,
    reads,
    counts,
    chain,
    forwardTxs,
    /** Lands one block whose one tx creates `outputs`; returns the slot. */
    forward: async (outputs: readonly SimOutput[], spends: OutRef[] = []) =>
      (
        await forwardTxs(
          outputs.length === 0 && spends.length === 0
            ? []
            : [
                {
                  inputs: [chain.outsideInput(), ...spends],
                  outputs,
                  nonce: chain.nonce(),
                },
              ],
        )
      ).slot,
    rollBack: (depth: number) => apply(chain.backward(depth)),
    /** Holds the block of `header` with `commitment`, as backfill does. */
    hold: async (header: LandingHeader, commitment = header.commitment) => {
      const blobId = daBlobId(header.blob);
      await blobs.writePending(blobId, header.blob);
      const result = await held.hold(
        {
          headerHash: Buffer.from(header.headerHash, "hex"),
          header: SDK.encodeHeaderCbor(header.header),
          commitment,
          blockSlot: header.header.blockSlot,
          blobs: [{ blobId, byteLength: header.blob.length }],
        },
        BACKFILL,
      );
      expect(result.kind).toBe("held");
    },
    /**
     * Restarts the follower with one more tracked address, which resets its
     * store, and replays the chain from the origin. The store is left
     * marked as replaying.
     */
    rebuild: async () => {
      await store.close();
      store = open(grown(base.trackedSet));
      expect(await store.start()).toMatchObject({
        kind: "ready",
        replaying: true,
      });
      expect(await store.initialize(SIM_ORIGIN)).toMatchObject({
        kind: "initialized",
      });
      for (const raw of chain.rawBlocks())
        expect((await store.applyBlock(decodeBlock(raw))).kind).toBe("applied");
    },
  };
};
