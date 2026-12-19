import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";
import { beforeAll, describe, expect, it, onTestFinished } from "vitest";

import { COMMITTEE_MEMBER_FAULT } from "../src/runtime/committee-runtime.js";
import { nodeOf, randomLandingBlock } from "./helpers/backfill-members.js";
import {
  CountingHeldBlocks,
  Gate,
  type TestBuilder,
} from "./helpers/committee-members.js";
import {
  openTestCommitteeStore,
  testStoreDatabase,
  testStoreFor,
} from "./helpers/committee-store.js";
import { testPool } from "./helpers/held-blocks.js";
import { until } from "./helpers/member-network-waits.js";
import { newPeer, registryOf } from "./helpers/member-networks.js";
import {
  BACKED_POOL,
  missingDirectory,
  recordingResponder,
  type RuntimeChain,
  type RuntimeChainOptions,
  startRuntimeChain,
} from "./helpers/runtime-chain.js";

const TIMEOUT_MS = 120_000;

beforeAll(async () => {
  await ledgerEd25519SignatureReady();
});

const faultLines = (node: RuntimeChain) =>
  node.lines
    .map((line) => JSON.parse(line) as Record<string, string>)
    .filter((event) => event.event === COMMITTEE_MEMBER_FAULT);

/** Starts a runtime on a fresh database; returns it with the database. */
const startOn = async (options: RuntimeChainOptions = {}) => {
  const peer = await newPeer();
  const database = await testStoreDatabase();
  const node = await startRuntimeChain(peer, registryOf([peer]), {
    ...options,
    database,
  });
  return { node, database };
};

/** A block store whose header lookups fail, as a lost database does. */
class UnreachableHeldBlocks extends CountingHeldBlocks {
  override lookup(): ReturnType<CountingHeldBlocks["lookup"]> {
    return Promise.reject(new Error("held blocks unreachable"));
  }
}

describe("the committee runtime on a fault", () => {
  it(
    "stops and exits non-zero once when its member fails",
    async () => {
      const { node, database } = await startOn();

      process.kill(node.builder().pid, "SIGKILL");

      await until(() => node.exits.length > 0);
      expect(node.exits).toEqual([1]);
      const [fault, ...more] = faultLines(node);
      expect(more).toEqual([]);
      expect(fault).toMatchObject({ source: "member" });
      expect(fault!.error).toMatch(/Native MPF owner exited/);
      expect(node.runtime.member.network!.node.status).toBe("stopped");
      expect((await node.runtime.readiness()).reasons).toContainEqual(
        expect.stringMatching(
          /^committee_member_failed: Native MPF owner exited/,
        ),
      );
      // The store's instance lock is free for the next process.
      await openTestCommitteeStore(database);
      await node.runtime.stop();
      expect(node.exits).toEqual([1]);
    },
    TIMEOUT_MS,
  );

  it(
    "stops and exits non-zero once when a backfill step throws",
    async () => {
      const { node, database } = await startOn({
        heldBlocks: (url, blobs) =>
          new UnreachableHeldBlocks(
            testPool(url),
            blobs,
            testStoreFor(url).instanceLock,
          ),
      });
      await node.land([nodeOf(randomLandingBlock(node.chain.tip.point.slot))]);
      await node.status();

      await node.runtime.runTick();

      await until(() => node.exits.length > 0);
      expect(node.exits).toEqual([1]);
      expect(faultLines(node)).toEqual([
        expect.objectContaining({
          source: "backfill",
          error: "held blocks unreachable",
        }),
      ]);
      await openTestCommitteeStore(database);
      await node.runtime.stop();
      expect(node.exits).toEqual([1]);
    },
    TIMEOUT_MS,
  );

  it(
    "stops and exits non-zero once when a tick stays in flight past the L1 view deadline",
    async () => {
      const pool = new Gate();
      onTestFinished(() => pool.open());
      let now = 0;
      const { node, database } = await startOn({
        readBondPool: async () => {
          await pool.pass();
          return BACKED_POOL;
        },
        now: () => now,
        pollIntervalMs: 20,
      });
      // The tick in flight never ends: its bond pool read never answers.
      await node.runtime.runTick();
      pool.shut();
      void node.runtime.runTick();
      // A tick in flight for exactly the deadline is left alone.
      now += 600_000;
      await new Promise((resolve) => setTimeout(resolve, 200));
      expect(node.exits).toEqual([]);
      expect(faultLines(node)).toEqual([]);
      now += 1;

      await until(() => node.exits.length > 0);
      expect(node.exits).toEqual([1]);
      expect(faultLines(node)).toEqual([
        expect.objectContaining({
          source: "tick",
          error: expect.stringMatching(/600001 ms/),
        }),
      ]);
      // The shutdown did not wait for the hung tick: the lock is free.
      await openTestCommitteeStore(database);
      await node.runtime.stop();
      expect(node.exits).toEqual([1]);
    },
    TIMEOUT_MS,
  );
});

describe("the committee runtime's shutdown", () => {
  it(
    "stops everything it started and leaves nothing open",
    async () => {
      const responder = recordingResponder();
      let poolReads = 0;
      const { node, database } = await startOn({
        responder: () => responder,
        readBondPool: async () => {
          poolReads += 1;
          return BACKED_POOL;
        },
      });
      await until(() => responder.drains() > 0);
      await node.runtime.runTick();

      await node.runtime.stop();

      expect(node.runtime.member.network!.node.status).toBe("stopped");
      expect(node.builder().rpc.isClosed).toBe(true);
      expect(responder.closed()).toBe(true);
      expect(node.lines.filter((line) => line.includes("stop_failed"))).toEqual(
        [],
      );
      expect(node.exits).toEqual([]);
      await openTestCommitteeStore(database);
      const reads = poolReads;
      await node.runtime.runTick();
      expect(poolReads).toBe(reads);
    },
    TIMEOUT_MS,
  );
});

describe("the committee runtime's start", () => {
  /** Starts a runtime that fails to start; returns why, and the database. */
  const failedStart = async (options: RuntimeChainOptions) => {
    const peer = await newPeer();
    const database = await testStoreDatabase();
    const failure = await startRuntimeChain(peer, registryOf([peer]), {
      ...options,
      database,
    }).then(
      () => undefined,
      (error: unknown) => error,
    );
    return { failure, database };
  };

  it(
    "refuses a blob directory that does not exist, opening no builder and freeing the store",
    async () => {
      const blobStorePath = await missingDirectory();
      let builders = 0;
      const { failure, database } = await failedStart({
        blobStorePath,
        openBuilder: async (start) => {
          builders += 1;
          return (await start()).rpc;
        },
      });

      expect(failure).toEqual(
        new Error(
          `DA_BLOB_STORE_PATH ${blobStorePath} is not an existing directory`,
        ),
      );
      expect(builders).toBe(0);
      await openTestCommitteeStore(database);
    },
    TIMEOUT_MS,
  );

  it(
    "fails when the trie builder does not start, freeing the store",
    async () => {
      const refused = new Error("the native owner refused its binary");
      const { failure, database } = await failedStart({
        openBuilder: () => Promise.reject(refused),
      });

      expect(failure).toBe(refused);
      await openTestCommitteeStore(database);
    },
    TIMEOUT_MS,
  );

  it(
    "fails when the follower does not start, closing the builder and freeing the store",
    async () => {
      const refused = new Error("the follower's origin differs");
      let builder: TestBuilder | undefined;
      const { failure, database } = await failedStart({
        followerRefusal: refused,
        openBuilder: async (start): Promise<NativeChildRpc> =>
          (builder = await start()).rpc,
      });

      expect(failure).toBe(refused);
      expect(builder?.rpc.isClosed).toBe(true);
      await openTestCommitteeStore(database);
    },
    TIMEOUT_MS,
  );
});
