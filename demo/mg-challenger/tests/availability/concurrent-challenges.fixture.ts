import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  type AvailabilityOperationJournal,
  openAvailabilityOperationJournal,
} from "@al-ft/midgard-core/availability-operation-journal";
import type { WatcherAuthenticatedStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { afterEach, beforeEach, vi } from "vitest";

import { createWatcherAvailabilityRuntime } from "../../src/availability/runtime.create-watcher-availability-runtime.js";
import { watcherAvailabilityTimeoutCollateralLovelace } from "../../src/availability/runtime.select-watcher-availability-funding.js";
import type { VerifiedWatcherDeploymentIdentity } from "../../src/runtime/deployment-identity.parse-trust-roots.js";
import type { WatcherProcessConfig } from "../../src/runtime/process-config.fault-proof-infrastructure.js";
import {
  DA_BOND_POOL_POLICY_ID,
  fixture,
  parametersFixture,
  utxo,
} from "../support/availability-challenge-fixture.js";
import { stubRunner } from "./concurrent-challenges.runner.js";

// The real runtime reconciliation and the real availability journal decide
// what runs; only chain I/O, signing and transaction bodies are stubbed. The
// stub runner checks workflows, builds, persists and confirms its intent.
// A test that needs the SDK's own runner and reconciliation (with signed
// transaction bytes) routes `run` and `reconcile` to the real functions.
const io = vi.hoisted(() => ({
  utxos: [] as UTxO[],
  sourceSignals: [] as AbortSignal[],
  publicPayload:
    vi.fn<
      (
        headerHash: string,
      ) => Promise<{ ok: false } | { ok: true; payloadEnvelopeCbor: Buffer }>
    >(),
  lucidInstances: [] as object[],
  pool: vi.fn<(...args: any[]) => any>(),
  snapshot: vi.fn<(...args: any[]) => any>(),
  detachedSnapshots:
    vi.fn<() => Promise<readonly SDKDa.DaAvailabilityChallengeSnapshot[]>>(),
  attestedCommitment: vi.fn<(...args: any[]) => any>(),
  run: vi.fn<(...args: any[]) => any>(),
  opens: [] as { validFrom: bigint; validTo: bigint }[],
  timeouts: [] as { pool: UTxO }[],
  tipPool: undefined as UTxO | undefined,
  /**
   * `sdk` reads `tipPool` through the SDK's own `fetchDaBondPool` (its pool
   * authentication and datum decoder); `stub` hands it back as a Bonded pool.
   */
  tipPoolRead: "stub" as "stub" | "sdk",
  workflowRelease: vi.fn<(...args: any[]) => any>(),
  reconcile: vi.fn<(...args: any[]) => any>(),
  operation: vi.fn<(...args: any[]) => any>(),
  submitTx: vi.fn<(...args: any[]) => any>(),
  walletAddress: "availability",
  queuePolicy: "policy",
  limits: undefined as
    | SDKDa.DaAvailabilityOperationLimits
    | typeof SDKDa.daAvailabilityOperationLimits
    | undefined,
  lucidAllocated: undefined as ((lucid: LucidEvolution) => void) | undefined,
  closeBuild: undefined as
    | (() => ReturnType<
        typeof SDKDa.buildCloseDaAvailabilityChallengeTxProgram
      >)
    | undefined,
  openBuild: undefined as
    | (() => ReturnType<typeof SDKDa.buildOpenDaAvailabilityChallengeTxProgram>)
    | undefined,
  minimumAda: undefined as
    | typeof import("@lucid-evolution/lucid").calculateMinLovelaceFromUTxO
    | undefined,
  timeoutTx: undefined as ((input: TimeoutInput) => unknown) | undefined,
  /** How far the observed ledger tip trails the clock, in ms (1 s slots). */
  tipLagMs: 0,
}));
export type TimeoutInput = Parameters<
  typeof SDKDa.buildTimeoutDaAvailabilityChallengeTxProgram
>[2];
vi.mock("@al-ft/midgard-sdk/da", async (original) => {
  const { Effect } = await import("effect");
  const actual = await original<typeof import("@al-ft/midgard-sdk/da")>();
  return {
    ...actual,
    daAvailabilityOperationLimits: (
      ...args: Parameters<typeof SDKDa.daAvailabilityOperationLimits>
    ) =>
      typeof io.limits === "function" ? io.limits(...args) : (io.limits ?? {}),
    reconcileDaAvailabilityOperations: io.reconcile,
    runDaAvailabilityOperation: io.run,
    buildDaAvailabilityFundingPreparationTx: async () => "prepare-tx",
    buildOpenDaAvailabilityChallengeTxProgram: (
      _lucid: unknown,
      _deployment: unknown,
      input: { validFrom: bigint; validTo: bigint },
    ) => {
      if (io.openBuild !== undefined) return io.openBuild();
      io.opens.push(input);
      return Effect.succeed({ tx: "open-tx" });
    },
    buildCloseDaAvailabilityChallengeTxProgram: () =>
      io.closeBuild?.() ?? Effect.succeed({ tx: "close-tx" }),
    buildTimeoutDaAvailabilityChallengeTxProgram: (
      _lucid: unknown,
      _deployment: unknown,
      input: TimeoutInput,
    ) => {
      io.timeouts.push(input);
      return Effect.succeed({
        tx: io.timeoutTx?.(input) ?? "timeout-tx",
        timeoutFeePartLovelace: 1n,
      });
    },
    fetchDaBondPool: async (
      _lucid: unknown,
      input: { policyId: string; address: string },
    ) => {
      if (input.policyId !== DA_BOND_POOL_POLICY_ID || input.address !== "pool")
        throw new Error("DA bond pool read at the wrong identity");
      if (io.tipPoolRead === "sdk")
        return actual.fetchDaBondPool(
          {
            utxosAtWithUnit: async () =>
              io.tipPool === undefined ? [] : [io.tipPool],
          } as unknown as Parameters<typeof actual.fetchDaBondPool>[0],
          input,
        );
      if (io.tipPool === undefined) throw new Error("no DA bond pool at tip");
      return { utxo: io.tipPool, datum: "Bonded" };
    },
  };
});
vi.mock("@al-ft/midgard-sdk/state-queue", async (original) => {
  const { Effect } = await import("effect");
  return {
    ...(await original<typeof import("@al-ft/midgard-sdk/state-queue")>()),
    walkStateQueueToTailFromNodeProgram: () =>
      Effect.succeed({ tail: { utxo: {} }, nodesFromStartToTail: 1 }),
  };
});
vi.mock("@lucid-evolution/lucid", async (original) => ({
  ...(await original<typeof import("@lucid-evolution/lucid")>()),
  Lucid: async () => {
    const instance = {
      selectWallet: { fromSeed() {} },
      wallet: () => ({
        address: async () => io.walletAddress,
        getUtxos: async () => io.utxos,
      }),
      switchProvider: async () => undefined,
      // One-second slots from the Unix epoch.
      unixTimeToSlot: (unixTime: number) => Math.floor(unixTime / 1000),
      slotToUnixTime: (slot: number) => slot * 1000,
      config: () => ({
        protocolParameters: { coinsPerUtxoByte: 1n, collateralPercentage: 150 },
        provider: { submitTx: io.submitTx },
        slotConfig: { zeroTime: 0, zeroSlot: 0, slotLength: 1000 },
      }),
    };
    io.lucidInstances.push(instance);
    io.lucidAllocated?.(instance as unknown as LucidEvolution);
    return instance;
  },
  calculateMinLovelaceFromUTxO: (
    ...args: Parameters<
      typeof import("@lucid-evolution/lucid").calculateMinLovelaceFromUTxO
    >
  ) => io.minimumAda?.(...args) ?? MIN_CHANGE,
  paymentCredentialOf: (address: string) => ({ hash: address }),
}));
vi.mock("@lucid-evolution/scalus-uplc", () => ({
  createScalusEvaluator: () => ({}),
}));
vi.mock(
  "../../src/runtime/process-config.parse-watcher-process-config.js",
  () => ({
    loadWatcherSecretText: async () => "seed",
  }),
);
vi.mock("@al-ft/midgard-replica/state-queue", () => ({
  assertWatcherStateQueueObservation() {},
}));
vi.mock(
  "../../src/storage/retained-da-runtime.create-watcher-retained-da-runtime-owner.js",
  () => ({
    createWatcherRetainedDaRuntime: async () => ({
      sources: [
        {
          sourceId: "public",
          fetchPayloadByHeaderHash: io.publicPayload,
        },
      ],
      async close() {},
    }),
  }),
);
vi.mock(
  "../../src/storage/retained-da-runtime.retained-da-request-permits.js",
  () => ({ bindWatcherL1AvailabilityPayloadSource: () => ({ close() {} }) }),
);
vi.mock("../../src/availability/deployment.js", async () => {
  const support = await import("../support/availability-challenge-fixture.js");
  return {
    createWatcherAvailabilityDeployment: async () => ({
      contracts: {
        stateQueue: {
          policyId: io.queuePolicy,
          spendingScriptAddress: "queue",
        },
        daBondPool: {
          policyId: support.DA_BOND_POOL_POLICY_ID,
          spendingScriptAddress: "pool",
        },
      },
      parameters: support.parametersFixture(),
    }),
  };
});
vi.mock("../../src/availability/observation.js", () => ({
  // An attempt's reads are bound to its own scope; record its signal.
  createWatcherAvailabilityObservation: (input: {
    scope?: SDKDa.DaAvailabilityReadScope;
  }) => {
    if (input.scope !== undefined) io.sourceSignals.push(input.scope.signal);
    return {
      pool: io.pool,
      snapshot: io.snapshot,
      detachedSnapshots: io.detachedSnapshots,
      attestedCommitment: io.attestedCommitment,
      workflowRelease: io.workflowRelease,
      operation: io.operation,
      confirmationDepth: 1,
    };
  },
}));
vi.mock("../../src/availability/published-payload.js", () => ({
  createWatcherL1AvailabilityPayloadSource: () => ({}),
}));

export const MIN_CHANGE = 1_000_000n;
export const ACTOR = "availability";
export const DEPLOYMENT = "deployment";
export const PARAMETERS = parametersFixture();
export const TIMEOUT_COLLATERAL = watcherAvailabilityTimeoutCollateralLovelace({
  parameters: PARAMETERS,
  collateralPercentage: 150,
  minimumReturnLovelace: MIN_CHANGE,
});
export const OPENING =
  PARAMETERS.challenger_bond_lovelace +
  PARAMETERS.challenge_record_lovelace +
  PARAMETERS.max_open_fee_lovelace;
export const ADA = 1_000_000n;

let directory: string;
let journalPath: string;
beforeEach(() => {
  directory = mkdtempSync(join(tmpdir(), "watcher-concurrent-challenges-"));
  journalPath = join(directory, "journal.sqlite");
  io.pool.mockReset().mockResolvedValue(undefined);
  io.snapshot.mockReset();
  io.publicPayload.mockReset().mockResolvedValue({ ok: false });
  io.detachedSnapshots.mockReset().mockResolvedValue([]);
  io.attestedCommitment.mockReset();
  io.utxos = [];
  io.sourceSignals = [];
  io.lucidInstances = [];
  io.opens = [];
  io.timeouts = [];
  io.tipPool = undefined;
  io.tipPoolRead = "stub";
  io.workflowRelease.mockReset().mockResolvedValue(undefined);
  io.run.mockReset().mockImplementation(stubRunner);
  io.reconcile.mockReset().mockResolvedValue([]);
  io.operation.mockReset();
  io.submitTx.mockReset().mockResolvedValue("submitted");
  io.walletAddress = "availability";
  io.queuePolicy = "policy";
  io.limits = undefined;
  io.openBuild = undefined;
  io.closeBuild = undefined;
  io.lucidAllocated = undefined;
  io.minimumAda = undefined;
  io.timeoutTx = undefined;
  io.tipLagMs = 0;
});
afterEach(() => {
  rmSync(directory, { recursive: true, force: true });
});

/** Records `header`'s landed Open in the shared journal, as a restart finds it. */
export const withJournal = <T>(
  run: (journal: AvailabilityOperationJournal) => T,
) => {
  const journal = openAvailabilityOperationJournal(journalPath);
  try {
    return run(journal);
  } finally {
    journal.close();
  }
};
export const openLanded = (
  headerHash: string,
  hubOraclePolicyId = DEPLOYMENT,
) =>
  withJournal((journal) => {
    const lease = journal.acquire(ACTOR, "earlier", Date.now(), 60_000);
    const id = `open-${headerHash}`;
    journal.persist(
      lease,
      {
        id,
        hubOraclePolicyId,
        actor: ACTOR,
        headerHash,
        action: "open",
        signedCbor: id,
        txHash: id,
        spentOutRefs: [`${id}#0`],
        collateralOutRefs: [],
        expectedOutRefs: [],
        validUntilSlot: 1,
        completesWorkflow: false,
      },
      Date.now(),
    );
    journal.transition(lease, id, "confirmed", "block", null, Date.now());
    journal.release(lease);
  });
export const workflowLive = (headerHash: string): boolean =>
  withJournal((journal) => {
    const lease = journal.acquire(ACTOR, "probe", Date.now(), 60_000);
    try {
      journal.assertWorkflow(
        lease,
        DEPLOYMENT,
        headerHash,
        "prepare",
        Date.now(),
      );
      return false;
    } catch {
      return true;
    } finally {
      journal.release(lease);
    }
  });

/** Every live workflow row of the actor, as (deployment, header). */
export const workflowRows = () =>
  withJournal((journal) =>
    journal
      .workflows(ACTOR)
      .map(({ hubOraclePolicyId, headerHash }) => [
        hubOraclePolicyId,
        headerHash,
      ]),
  );

export const runtime = (
  hubOraclePolicyId = DEPLOYMENT,
  extra: Pick<
    Parameters<typeof createWatcherAvailabilityRuntime>[0],
    "onDaBondPool" | "onDaBondPoolReadFailure"
  > &
    Partial<
      Pick<
        Parameters<typeof createWatcherAvailabilityRuntime>[0],
        "pinJournalTransactions"
      >
    > = {
    onDaBondPool: () => undefined,
    onDaBondPoolReadFailure: () => undefined,
  },
) =>
  createWatcherAvailabilityRuntime({
    ...extra,
    config: {
      watcherConfig: {
        l1: {
          requestTimeoutMs: 10_000,
          source: {
            sourceMode: "local_node",
          },
        },
      },
      availability: {
        keySource: {},
        journalPath,
        minimumFundingLovelace: "0",
      },
    } as unknown as WatcherProcessConfig,
    identity: {
      network: "Custom",
      hubOraclePolicyId,
    } as VerifiedWatcherDeploymentIdentity,
    l1: {
      reads: {},
      store: {},
      provider: {},
      ledgerTipSlot: async () => Math.floor((Date.now() - io.tipLagMs) / 1000),
    } as unknown as Parameters<
      typeof createWatcherAvailabilityRuntime
    >[0]["l1"],
    confirmationDepth: 17,
    proverWalletAddress: "prover",
    pinJournalTransactions:
      extra.pinJournalTransactions ?? (async () => undefined),
  });

export const observation = (
  snapshots: readonly SDKDa.DaAvailabilityChallengeSnapshot[],
): WatcherAuthenticatedStateQueueObservation => {
  io.snapshot.mockImplementation(async (_observation, headerHash: string) =>
    snapshots.find((snapshot) => snapshot.headerHash === headerHash),
  );
  return {
    observationDigest: "digest",
    hubOraclePolicyId: DEPLOYMENT,
    nativePoint: {
      slot: "1",
      blockNo: "1",
      blockHash: "11".repeat(32),
      finalityDepth: "30",
    },
    finalizedHeaders: snapshots.map((snapshot) => {
      const node =
        snapshot.queue === undefined
          ? undefined
          : Data.castFrom(snapshot.queue.datum.data, SDK.StateQueueNode);
      return {
        headerHash: snapshot.headerHash,
        stateQueueNodeCborHex:
          node === undefined ? undefined : Data.to(node, SDK.StateQueueNode),
        daCommitment: node?.da_commitment ?? "00".repeat(32),
        availabilityChallenge: node?.availability_challenge ?? null,
      };
    }),
    finalizedCorrectionLock: { datum: "Idle" },
  } as unknown as WatcherAuthenticatedStateQueueObservation;
};

/** A withheld header whose Open deadline is still ahead. */
export const withheld = (headerByte: string) => {
  const header = fixture(headerByte, BigInt(Date.now()));
  io.attestedCommitment.mockImplementation(
    async (_observation, headerHash: string) =>
      headerHash === header.attested.headerHash ? header.commitment : undefined,
  );
  return header;
};
/** A challenge opened now, so its response window is still running. */
export const liveChallenge = (headerByte: string) => {
  const now = BigInt(Date.now());
  return fixture(headerByte, now, now);
};
/** A live challenge whose every tranche was answered: its next step is close. */
export const answered = (snapshot: SDKDa.DaAvailabilityChallengeSnapshot) => ({
  ...snapshot,
  terminalDatum: {
    ...snapshot.terminalDatum!,
    next_tranche_index: BigInt(
      snapshot.recordDatum!.commitment.tranche_descriptors.length,
    ),
    has_timed_out_tranche: false,
  },
});
/** An expired challenge at the queue head: its next step is Timeout. */
export const timedOut = (snapshot: SDKDa.DaAvailabilityChallengeSnapshot) => ({
  ...snapshot,
  pool: { ...utxo(8, 100_000n * ADA), address: "pool" },
  terminalDatum: {
    ...snapshot.terminalDatum!,
    next_tranche_index: BigInt(
      snapshot.recordDatum!.commitment.tranche_descriptors.length,
    ),
    has_timed_out_tranche: true,
  },
});
export const actions = () =>
  io.run.mock.calls.map(([, operation]) => [
    operation.headerHash,
    operation.action,
  ]);

export { io };

vi.mock("../../src/storage/retained-da-runtime.read-scope.js", () => ({
  withWatcherRetainedDaReadScope: async (
    input: { scope: SDKDa.DaAvailabilityReadScope },
    read: () => Promise<unknown>,
  ) => input.scope.read(read),
}));
