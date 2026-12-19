// A committee runtime on a simulated chain. The runtime opens its store,
// its block store and its follower's tables in one test database, as the
// node does; the test lands blocks on the follower's chain, runs its prune
// steps and hands the runtime the follower's statuses.
import { mkdtemp } from "node:fs/promises";
import { join } from "node:path";

import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  applyChainSyncEvent,
  type FactStore,
  type FollowStatus,
  openPostgresFactStore,
  type OutRef,
  type PruneResult,
  stepSettled,
} from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  type SimOutput,
  simStoreOptions,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/da";
import { credentialToAddress, Data } from "@lucid-evolution/lucid";
import { expect, inject, onTestFinished } from "vitest";

import type { DaBondPoolCheck } from "../../src/coordinator/pool-monitor.js";
import type { DaPeerRegistry } from "../../src/da/libp2p/DaPeerRegistry.js";
import { blockRetention } from "../../src/l1/block-retention.js";
import { followerDaAttestationReader } from "../../src/l1/da-attestation-reader.js";
import type {
  CommitteeFollowerWiring,
  CommitteeL1Readiness,
} from "../../src/l1/follower/l1-follower.js";
import { committeeProjection } from "../../src/l1/follower/projection.js";
import {
  type CommitteeRuntime,
  type RuntimeL1,
  type RuntimeResponder,
  startCommitteeRuntime,
} from "../../src/runtime/committee-runtime.js";
import { loadDaSigner } from "../../src/signer.js";
import type { PostgresCommitteeStore } from "../../src/store/postgres.postgres-committee-store.js";
import { SIM_K, SIM_QUEUE } from "../l1-follower/queue-sim-traffic.js";
import {
  COMMITMENT,
  CountingHeldBlocks,
  startTestBuilder,
  type TestBuilder,
} from "./committee-members.js";
import {
  openTestCommitteeStore,
  testStoreDatabase,
  testStoreFor,
} from "./committee-store.js";
import { blobRoot, testPool } from "./held-blocks.js";
import { FINGERPRINT, handClock, notify } from "./member-network-waits.js";
import type { Peer } from "./member-networks.js";
import type { PostgresTestDatabase } from "./postgres-database.js";

/** The DA parameters the runtime is configured with. */
export const CONFIGURED_DA_PARAMS = {
  committeeHex: "01".repeat(32) + "02".repeat(32),
  committeeSignersHash: "0c".repeat(32),
  threshold: 2,
};

/** The DA parameters governor's policy, its outputs at the tracked address. */
const PARAMS_POLICY = "55".repeat(28);

/** A DA parameters output; `differ` sets the fields that differ from the
 * configured ones. */
export const paramsOutput = (
  differ: Partial<typeof CONFIGURED_DA_PARAMS> = {},
): SimOutput => {
  const params = { ...CONFIGURED_DA_PARAMS, ...differ };
  const datum: SDK.DaParamsDatum = {
    committee: params.committeeHex,
    committee_signers_hash: params.committeeSignersHash,
    da_threshold: BigInt(params.threshold),
    owners: ["22".repeat(28), "33".repeat(28)],
    update_threshold: 2n,
  };
  return {
    address: simUniverse().trackedAddress,
    lovelace: 5_000_000n,
    assets: new Map([
      [PARAMS_POLICY, new Map([[SDK.DA_PARAMS_ASSET_NAME, 1n]])],
    ]),
    datum: Buffer.from(
      Data.to(datum as never, SDK.DaParamsDatum as never),
      "hex",
    ),
  };
};

/** A pool that backs an attestation. */
export const BACKED_POOL: DaBondPoolCheck = {
  checkedAt: "2026-12-01T00:00:00.000Z",
  state: "bonded",
  lovelace: 600_000_000n,
  backing: 500_000_000n,
  requiredBacking: 500_000_000n,
  short: false,
};

/** One hour: no interval tick runs in a test; the test runs each tick. */
const POLL_INTERVAL_MS = 3_600_000;

export type RuntimeChainOptions = Readonly<{
  /** The L1 slot length the follower reads (default 1 s). */
  slotLength?: number;
  /** `da_transport.retention_days` (default 15). */
  retentionDays?: number;
  /** The blob directory (default a fresh one). */
  blobStorePath?: string;
  /** Opens the trie builder (default the test owner binary). */
  openBuilder?: (
    builder: () => Promise<TestBuilder>,
  ) => Promise<NativeChildRpc>;
  /** What the follower reports while its source is unhealthy. */
  l1Readiness?: () => readonly CommitteeL1Readiness[];
  readBondPool?: () => Promise<DaBondPoolCheck>;
  responder?: RuntimeL1["responder"];
  /** The tick's monotonic clock (default the process's). */
  now?: () => number;
  /** How often the tick's interval comes round (default one hour). */
  pollIntervalMs?: number;
  /** The database (default a fresh one). */
  database?: PostgresTestDatabase;
  /** The block store (default one that counts). */
  heldBlocks?: (url: string, blobs: DaBlobStore) => CountingHeldBlocks;
  /** Why the follower does not start, when it does not. */
  followerRefusal?: Error;
}>;

/**
 * Starts a committee runtime for `peer` as signer 0 under `registry`, on a
 * fresh database and simulated chain. The follower installs the member's
 * block retention as the node's Postgres follower does. Stopped after the
 * test.
 */
export const startRuntimeChain = async (
  peer: Peer,
  registry: DaPeerRegistry,
  options: RuntimeChainOptions = {},
) => {
  const database = options.database ?? (await testStoreDatabase());
  const root = options.blobStorePath ?? (await blobRoot());
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const slotLength = options.slotLength ?? 1_000;
  const signer = await loadDaSigner(`hex:${"5e".repeat(32)}`);
  const exits: number[] = [];
  const lines: string[] = [];
  let builder: TestBuilder | undefined;
  let held: CountingHeldBlocks | undefined;
  let facts: FactStore | undefined;
  let wiring: CommitteeFollowerWiring | undefined;
  let prunedThroughSlot = SIM_ORIGIN.point.slot;
  // The last slot-time read; the runtime's reaction to it runs before an
  // `await` on it that comes later.
  let slotTimeRead: Promise<unknown> = Promise.resolve();
  const slotTime = () =>
    (slotTimeRead = Promise.resolve({ slotLength })) as Promise<{
      slotLength: number;
    }>;
  /** DA parameter reads that returned; each wakes `until` once the
   * verdict it gave is set. */
  let paramsReads = 0;

  const startL1 = async (
    committee: PostgresCommitteeStore,
    given: CommitteeFollowerWiring,
  ): Promise<RuntimeL1> => {
    wiring = given;
    if (options.followerRefusal !== undefined) throw options.followerRefusal;
    const storeOptions = simStoreOptions(
      [
        committeeProjection(
          SIM_QUEUE,
          undefined,
          blockRetention({ ...given.retention, slotTime }),
        ),
      ],
      SIM_K,
      "postgres",
    );
    const store = openPostgresFactStore({
      ...storeOptions,
      connection: { connectionString: database.url, maxConnections: 2 },
      writerLease: async () => committee.instanceLock.followerWriterLease(),
    });
    facts = store;
    expect(await store.start()).toMatchObject({ kind: "ready" });
    expect(await store.initialize(SIM_ORIGIN)).toMatchObject({
      kind: "initialized",
    });
    const reader = followerDaAttestationReader(store, {
      daParamsGovernorPolicyId: PARAMS_POLICY,
      daParamsGovernorAddress: credentialToAddress("Preprod", {
        type: "Script",
        hash: "5a".repeat(28),
      }),
    });
    return {
      store,
      readiness: options.l1Readiness ?? (() => []),
      slotTime,
      daParams: {
        fetchDaParams: async () => {
          try {
            return await reader.fetchDaParams();
          } finally {
            paramsReads += 1;
            setImmediate(notify);
          }
        },
      },
      readBondPool: options.readBondPool ?? (async () => BACKED_POOL),
      responder: options.responder ?? (() => undefined),
      stop: () => store.close(),
    };
  };

  const runtime: CommitteeRuntime<PostgresCommitteeStore> =
    await startCommitteeRuntime({
      config: {
        blobStorePath: root,
        deploymentFingerprint: FINGERPRINT,
        hubOraclePolicyId: COMMITMENT.deploymentIdentity,
        daParams: CONFIGURED_DA_PARAMS,
        retentionDays: options.retentionDays ?? 15,
        pollIntervalMs: options.pollIntervalMs ?? POLL_INTERVAL_MS,
        l1ViewFatalMs: 600_000,
      },
      signer,
      signerIndex: 0,
      commitment: COMMITMENT,
      network: {
        privateKey: peer.privateKey,
        registry,
        listenMultiaddrs: [`/ip4/127.0.0.1/tcp/${peer.port.toString()}`],
        announceMultiaddrs: [peer.address],
        clock: handClock().clock,
      },
      openStore: () => openTestCommitteeStore(database),
      openBuilder: () => {
        const opened = async () => (builder = await startTestBuilder());
        return options.openBuilder === undefined
          ? opened().then(({ rpc }) => rpc)
          : options.openBuilder(opened);
      },
      openHeld: (blobs) =>
        (held =
          options.heldBlocks?.(database.url, blobs) ??
          new CountingHeldBlocks(
            testPool(database.url),
            blobs,
            testStoreFor(database.url).instanceLock,
          )),
      startL1,
      write: (_stream, line) => {
        lines.push(line);
        notify();
      },
      exit: (code) => {
        exits.push(code);
        notify();
      },
      ...(options.now === undefined ? {} : { now: options.now }),
    });
  onTestFinished(() => runtime.stop());

  const apply = async (
    event: Parameters<typeof applyChainSyncEvent>[1],
  ): Promise<void> => {
    expect(stepSettled(await applyChainSyncEvent(facts!, event))).toBe(true);
  };
  /** Lands one block whose one tx creates `outputs` and spends `spends`;
   * returns the block's slot and the tx's outputs. */
  const land = async (
    outputs: readonly SimOutput[],
    spends: readonly OutRef[] = [],
  ) => {
    const step = chain.forward(
      outputs.length === 0 && spends.length === 0
        ? []
        : [
            {
              inputs: [chain.outsideInput(), ...spends],
              outputs,
              nonce: chain.nonce(),
            },
          ],
    );
    await apply(step.event);
    const txHash = step.encoded.txHashes[0];
    return {
      slot: chain.tip.point.slot,
      refs: outputs.map(
        (_output, index): OutRef => ({ txHash: txHash!, index }),
      ),
    };
  };

  /** The follower's status at its cursor, at the tip. */
  const statusNow = async (): Promise<FollowStatus> => {
    const cursor = await facts!.cursor();
    const at =
      cursor === null
        ? null
        : {
            slot: cursor.point.slot,
            height: cursor.height,
            generation: cursor.generation,
          };
    return {
      state: "following",
      readiness: [],
      interventions: [],
      waiting: null,
      stuck: null,
      protocolInit: "seen",
      cursor: at,
      node: null,
      tip: at === null ? null : { slot: at.slot, height: at.height },
      nodeBehind: null,
      atTip: true,
      replaying: false,
      events: 0,
      lastError: null,
      prune: {
        steps: 0,
        prunedThroughSlot,
        lastError: null,
        failures: 0,
        floorLags: [],
      },
    };
  };

  return {
    runtime,
    chain,
    url: database.url,
    root,
    /** The runtime's block store, counting its holds. */
    held: () => held!,
    builder: () => builder!,
    exits,
    lines,
    /** DA parameter reads that returned so far. */
    paramsReads: () => paramsReads,
    land,
    /** Lands `count` empty blocks. */
    advance: async (count: number) => {
      for (let block = 0; block < count; block += 1) await land([]);
    },
    /** Runs one prune step; the boundary goes into later statuses. */
    prune: async (): Promise<PruneResult> => {
      const result = await facts!.prune();
      if ("kind" in result)
        throw result.kind === "error"
          ? result.error
          : new Error(`prune step: ${result.kind}`);
      prunedThroughSlot = result.prunedThroughSlot;
      return result;
    },
    /** Hands the runtime the follower's status, as the follow loop does,
     * and waits until the manifest window has read the slot length. */
    status: async (): Promise<FollowStatus> => {
      const status = await statusNow();
      wiring!.onStatus(status);
      await slotTimeRead;
      return status;
    },
  };
};

export type RuntimeChain = Awaited<ReturnType<typeof startRuntimeChain>>;

/** A directory that does not exist. */
export const missingDirectory = async (): Promise<string> =>
  join(await mkdtemp(join(inject("tempRoot"), "runtime-")), "absent");

/** A runtime responder that records each drain; it answers nothing. */
export const recordingResponder = (): RuntimeResponder & {
  readonly drains: () => number;
  readonly closed: () => boolean;
} => {
  let drains = 0;
  let closed = false;
  return {
    responder: {
      drain: async () => {
        drains += 1;
        notify();
        return { challenges: 0, status: "idle" };
      },
    },
    close: () => {
      closed = true;
    },
    drains: () => drains,
    closed: () => closed,
  };
};
