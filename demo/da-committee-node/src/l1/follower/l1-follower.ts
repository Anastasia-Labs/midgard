import { L1NodeTransport } from "@al-ft/l1-node-transport";
import {
  createWalletSeeder,
  type DepthParameters,
  type FactStore,
  type FactStoreOptions,
  followChain,
  FOLLOWER_CATCHING_UP,
  FOLLOWER_NODE_UNAVAILABLE,
  type FollowStatus,
  openPostgresFactStore,
  projectionStoreOptions,
  slotTimeOnceRead,
  WALLET_SEED_PENDING,
  type WalletSeeder,
  type WriterLease,
} from "@al-ft/midgard-l1-follower";
import { L1FollowerProvider } from "@al-ft/midgard-l1-follower/provider";
import type { SlotConfig as SlotTime } from "@lucid-evolution/lucid";
import { Lucid, type LucidEvolution } from "@lucid-evolution/lucid";
import { createScalusEvaluator } from "@lucid-evolution/scalus-uplc";

import type { LoadedCommitteeConfig } from "../../config.committee-config.js";
import {
  blockRetention,
  type BlockRetentionOptions,
} from "../block-retention.js";
import {
  addressBytes,
  type CommitteeL1FollowerPlan,
  committeeL1FollowerPlan,
  committeeTracked,
  lucidNetwork,
  ownWallets,
} from "./committee-follower-config.js";
import { committeeProjection } from "./projection.js";
import {
  type CommitteeL1Retention,
  committeeL1Retention,
  pruneAfterPins,
} from "./retention-pins.js";

/** The committee's follower is not configured; the detail names what is missing. */
export const L1_FOLLOWER_UNCONFIGURED = "l1_follower_unconfigured";

/**
 * The L1 node refused the node-to-client handshake. The detail is the
 * refusal the node returned; likely causes are a wrong
 * `CARDANO_NETWORK_MAGIC`, or no node-to-client version both sides speak.
 * The transport keeps redialing, so a node that answers again clears it, but
 * a wrong configuration does not clear by waiting: an intervention, never
 * the transient `l1_node_unavailable`.
 */
export const L1_NODE_HANDSHAKE_FAILED = "l1_node_handshake_failed";

/** A reason the committee's L1 source holds it unready. */
export type CommitteeL1Readiness = Readonly<{ reason: string; detail: string }>;

export type CommitteeL1Source = Readonly<{
  /** Every reason the follower holds the committee unready; empty when it is ready. */
  readiness(): readonly CommitteeL1Readiness[];
  /**
   * Settles owed own-wallet seeds once the follower is ready (a seed is read
   * at the store's cursor); does nothing before then. Throws on a transient
   * read failure.
   */
  seedWallets(): Promise<void>;
}>;

/** The committee's running follower: its L1 source, store and provider. */
export type CommitteeL1Follower = Readonly<{
  source: CommitteeL1Source;
  /** Null when the follower is not configured. */
  store: FactStore | null;
  /**
   * The follower's provider: facts, the node's ledger state and its
   * LocalTxSubmission. Null when the follower is not configured.
   */
  provider: L1FollowerProvider | null;
  /**
   * The committee's retention pins on the follower's store; null when the
   * follower is not configured.
   */
  retention: CommitteeL1Retention | null;
  /** A Lucid client on the follower's provider; throws when not configured. */
  lucid(): Promise<LucidEvolution>;
  /** The node's slot configuration, read once; throws when not configured. */
  slotTime(): Promise<SlotTime>;
  /** Settles once the follower stopped and released its store and transport. */
  stop(): Promise<void>;
}>;

const message = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

export const depthParameters = (
  config: LoadedCommitteeConfig,
): DepthParameters => ({
  confirmationDepth: config.finalityDepth,
  // k: the manifest's automaticRecoveryMaxDepth.
  securityParameter: config.automaticRecoveryMaxDepth,
});

/** A source that holds the committee unready with `reason`. */
const unconfiguredSource = (reason: string): CommitteeL1Source => ({
  readiness: () => [{ reason: L1_FOLLOWER_UNCONFIGURED, detail: reason }],
  seedWallets: async () => undefined,
});

export type CommitteeL1SourceParts = Readonly<{
  /** The follower loop's latest status, or null before its first one. */
  status: () => FollowStatus | null;
  seeder?: WalletSeeder;
}>;

export const committeeL1Source = (
  parts: CommitteeL1SourceParts,
): CommitteeL1Source => {
  const followerReadiness = (): readonly CommitteeL1Readiness[] => {
    const status = parts.status();
    return status === null
      ? [
          {
            reason: FOLLOWER_CATCHING_UP,
            detail: "the follower has not started",
          },
        ]
      : status.readiness.map((entry) =>
          entry.reason === FOLLOWER_NODE_UNAVAILABLE &&
          status.node?.reason === "node_handshake_failed"
            ? {
                reason: L1_NODE_HANDSHAKE_FAILED,
                detail: `the L1 node refused the handshake: ${entry.detail}`,
              }
            : entry,
        );
  };
  const seedWallets = async (): Promise<void> => {
    if (
      parts.seeder === undefined ||
      parts.seeder.ready() ||
      followerReadiness().length > 0
    )
      return;
    await parts.seeder.step();
  };
  /** Read live: a seed in flight shows as `in_flight` while it runs. */
  const seedPending = (): CommitteeL1Readiness[] => {
    const seed = parts.seeder?.status();
    return seed === undefined || seed.kind === "ready"
      ? []
      : [
          {
            reason: WALLET_SEED_PENDING,
            detail: `${seed.reason}: ${seed.detail}`,
          },
        ];
  };
  return {
    readiness: () => [...followerReadiness(), ...seedPending()],
    seedWallets,
  };
};

/** The writer lease the committee holds for its follower, or null. */
type CommitteeWriterLease = () => Promise<WriterLease | null>;

type RunPlan = Extract<CommitteeL1FollowerPlan, { kind: "run" }>;

/** The follower's store, transport and provider, before any loop runs. */
type FollowerParts = Readonly<{
  store: FactStore;
  transport: L1NodeTransport;
  wallets: readonly Buffer[];
  provider: L1FollowerProvider;
  slotTime: () => Promise<SlotTime>;
  lucid: () => Promise<LucidEvolution>;
  close: () => Promise<void>;
}>;

/**
 * What the member gives its follower: the block retention's options but the
 * slot time, which the follower reads from its node, and a listener for
 * each status the follow loop reports.
 */
export type CommitteeFollowerWiring = Readonly<{
  retention: Omit<BlockRetentionOptions, "slotTime">;
  onStatus: (status: FollowStatus) => void;
}>;

/**
 * The committee follower's store options: the committee projection and its
 * tracked set, with the committee's own wallets tracked by address
 * (`wallets`: seeded, never in the store's tracked-set record). The block
 * retention is installed on a Postgres store only: its statements are
 * Postgres's.
 */
export const committeeFollowerStoreOptions = (
  config: LoadedCommitteeConfig,
  parameters: DepthParameters,
  wallets: readonly Buffer[],
  dialect: "postgres" | "sqlite",
  retention?: BlockRetentionOptions,
): FactStoreOptions => {
  const options = projectionStoreOptions(
    [
      committeeProjection(
        {
          stateQueueAddress: addressBytes(config.stateQueueAddress),
          stateQueuePolicyId: config.stateQueuePolicyId.toLowerCase(),
        },
        committeeTracked(config),
        dialect === "postgres" && retention !== undefined
          ? blockRetention(retention)
          : undefined,
      ),
    ],
    {
      securityParameter: parameters.securityParameter,
      trackedSet: {
        addresses: new Set(),
        paymentCredentials: new Set(),
        policies: new Set(),
      },
    },
    dialect,
  );
  return { ...options, wallets };
};

const openFollowerParts = async (
  config: LoadedCommitteeConfig,
  plan: RunPlan,
  parameters: DepthParameters,
  writerLease: CommitteeWriterLease,
  log: (line: string) => void,
  retention: CommitteeFollowerWiring["retention"] | undefined,
): Promise<FollowerParts> => {
  const wallets = await ownWallets(config);
  const transport = new L1NodeTransport({
    binaryPath: plan.binaryPath,
    socketPath: plan.socketPath,
    networkMagic: plan.networkMagic,
    onDiagnostic: (line) => log(`L1 follower transport: ${line}`),
  });
  // Read by the retention's prune steps, which run once the provider exists.
  let provider: L1FollowerProvider | undefined;
  const slotTime = (): Promise<SlotTime> =>
    provider!.cachedSlotConfig().catch((error: unknown) => {
      throw new Error(`L1 slot configuration unavailable: ${message(error)}`);
    });
  let store: FactStore;
  try {
    store = openPostgresFactStore({
      ...committeeFollowerStoreOptions(
        config,
        parameters,
        wallets,
        "postgres",
        retention === undefined ? undefined : { ...retention, slotTime },
      ),
      connection: {
        connectionString: plan.databaseUrl,
        maxConnections: 4,
        // A dropped connection fails the next query into the loop's backoff.
        onConnectionError: (error) =>
          log(`L1 follower: database connection lost: ${error.message}`),
      },
      writerLease,
    });
  } catch (error) {
    void transport.close();
    throw error;
  }
  const opened = (provider = new L1FollowerProvider({ store, transport }));
  const network = lucidNetwork(config.network);
  return {
    store,
    transport,
    wallets,
    provider: opened,
    slotTime,
    lucid: async () =>
      Lucid(opened, network, {
        slotConfig: await slotTime(),
        evaluator: createScalusEvaluator(),
      }),
    close: async () => {
      // The transport first: a wallet seed in flight holds the store's
      // writer lane on a read with no deadline, and ends with the sidecar.
      await transport.close().catch(() => undefined);
      await store.close().catch(() => undefined);
    },
  };
};

/**
 * Starts the committee's L1 follower: its own transport session and its own
 * tables in the committee's Postgres database, the committee projections
 * current, and its named reasons on `/readyz`. Its writer lease is
 * `writerLease`, the one the committee store's instance lock holds, so it
 * writes only while this process holds the store; while the lock is
 * suspended or passive, its loop waits on `store_locked`. Never throws for
 * a missing configuration: the committee then stays unready with
 * `l1_follower_unconfigured`.
 *
 * `onExhausted` is called once the loop stopped because transient store
 * failures outlived its budget (`l1_follower_transient_exhausted`).
 * `wiring` installs the member's block retention and hears every status.
 */
export const startCommitteeL1Follower = async (
  config: LoadedCommitteeConfig,
  writerLease: CommitteeWriterLease,
  log: (line: string) => void,
  onExhausted?: (detail: string) => void,
  wiring?: CommitteeFollowerWiring,
): Promise<CommitteeL1Follower> => {
  const parameters = depthParameters(config);
  const plan = committeeL1FollowerPlan(config);
  if (plan.kind === "unconfigured") {
    log(`L1 follower is not configured: ${plan.reason}`);
    const unconfigured = () =>
      Promise.reject(
        new Error(`L1 follower is not configured: ${plan.reason}`),
      );
    return {
      source: unconfiguredSource(plan.reason),
      store: null,
      provider: null,
      retention: null,
      lucid: unconfigured,
      slotTime: unconfigured,
      stop: async () => undefined,
    };
  }
  const parts = await openFollowerParts(
    config,
    plan,
    parameters,
    writerLease,
    log,
    wiring?.retention,
  );
  const { store } = parts;
  const seeder =
    parts.wallets.length === 0
      ? undefined
      : createWalletSeeder({
          store,
          ledger: parts.transport,
          wallets: parts.wallets,
        });
  const retention = committeeL1Retention(store);
  let status: FollowStatus | null = null;
  const abort = new AbortController();
  const running = followChain({
    store: pruneAfterPins(store, retention),
    transport: parts.transport,
    origin: plan.origin,
    signal: abort.signal,
    log: (line) => log(`L1 follower: ${line}`),
    // `l1_node_behind` at the follower's default bound: the tick holds
    // while it is set, and it clears when the node catches up. The slot
    // configuration's read queues behind any ledger read, a wallet seed's
    // included, so the slot time is unknown (not ready) until it answers
    // and the loop never waits on it.
    nodeBehind: {
      slotTime: slotTimeOnceRead(parts.slotTime),
    },
    onStatus: (next) => {
      status = next;
      wiring?.onStatus(next);
    },
  });
  // Transient store failures that outlived the loop's budget stop it
  // `exhausted`; the process exits non-zero (`transient-exhaustion.ts`).
  void running.then(
    (final) => {
      if (final.state === "exhausted" && !abort.signal.aborted)
        onExhausted?.(final.waiting?.detail ?? "transient budget exhausted");
    },
    () => undefined,
  );
  return {
    source: committeeL1Source({
      status: () => status,
      ...(seeder === undefined ? {} : { seeder }),
    }),
    store,
    provider: parts.provider,
    retention,
    lucid: parts.lucid,
    slotTime: parts.slotTime,
    stop: async () => {
      abort.abort();
      // The node connection before the loop: a wallet seed read in flight
      // (no request deadline) holds the store's writer lane, and a loop
      // parked behind it returns only once the read ends.
      await parts.transport.close().catch(() => undefined);
      await running.catch(() => undefined);
      seeder?.close();
      await parts.close();
    },
  };
};
