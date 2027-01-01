import { statSync } from "node:fs";

import { MIDGARD_RETENTION_WINDOW } from "@al-ft/midgard-core";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import {
  armExitDeadline,
  type FactStore,
  type FollowStatus,
} from "@al-ft/midgard-l1-follower";
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";

import type { CommitteeHealth, CommitteeReadiness } from "../api/server.js";
import type { HeldBlockReads } from "../availability/held-payload.js";
import type { AvailabilityResponderReport } from "../availability/responder.js";
import {
  type AvailabilityResponseLoop,
  createAvailabilityResponseLoop,
} from "../availability-response-loop.js";
import type { CommitteeConfig } from "../config.committee-config.js";
import {
  createDaBondPoolMonitor,
  type DaBondPoolCheck,
} from "../coordinator/pool-monitor.js";
import { holdsUndecodedQueueRow } from "../l1/block-retention.js";
import type { DaAttestationChainReader } from "../l1/da-attestation-reader.js";
import { DaParamsCheck } from "../l1/da-params-verdict.js";
import type {
  CommitteeFollowerWiring,
  CommitteeL1Readiness,
} from "../l1/follower/l1-follower.js";
import { LandingComparison } from "../l1/landing.js";
import { ManifestWindow } from "../l1/manifest-window.js";
import { Backfill } from "../member/backfill.js";
import type { DaAvailabilityCommitmentAuthority } from "../member/commitment-authority.js";
import {
  CommitteeMember,
  type MemberNetworkSettings,
} from "../member/committee-member.js";
import { memberHealth } from "../member/health.js";
import type { DaSigner } from "../signer.js";
import type { HeldBlocks } from "../store/held-blocks.js";
import {
  committeeReadinessReasons,
  memberHealthJson,
  type QueueTableState,
} from "./committee-readiness.js";
import { CommitteeTick } from "./committee-tick.js";

/** The log event of a fault that stops the runtime and exits the process. */
export const COMMITTEE_MEMBER_FAULT = "committee_member_fault";

/** The store the runtime opens first and closes last. */
export type RuntimeStore = Readonly<{
  initDeployment(hubOraclePolicyId: string): Promise<void>;
  close(): Promise<void>;
}>;

/** The availability responder the runtime drains, and closes. */
export type RuntimeResponder = Readonly<{
  responder: Readonly<{ drain: () => Promise<AvailabilityResponderReport> }>;
  close: () => void;
}>;

/** The runtime's L1 side: the follower, started with the member's
 * retention and status listener, and what is read through it. */
export type RuntimeL1 = Readonly<{
  store: Pick<FactStore, "transaction" | "rewindsSince" | "isTrackedLive">;
  /** The follower's named reasons; empty when its source is healthy. */
  readiness: () => readonly CommitteeL1Readiness[];
  slotTime: () => Promise<L1SlotConfig>;
  daParams: DaAttestationChainReader;
  readBondPool: () => Promise<DaBondPoolCheck>;
  /** The availability responder over the held blocks; undefined when this
   * member answers no challenge. */
  responder: (blocks: HeldBlockReads) => RuntimeResponder | undefined;
  stop: () => Promise<void>;
}>;

export type CommitteeRuntimeConfig = Readonly<
  Pick<
    CommitteeConfig,
    | "blobStorePath"
    | "deploymentFingerprint"
    | "hubOraclePolicyId"
    | "daParams"
    | "pollIntervalMs"
    | "l1ViewFatalMs"
  > & {
    /** `da_transport.retention_days`. */
    retentionDays: number;
  }
>;

export type CommitteeRuntimeParts<S extends RuntimeStore> = Readonly<{
  config: CommitteeRuntimeConfig;
  signer: DaSigner;
  signerIndex: number;
  commitment: DaAvailabilityCommitmentAuthority;
  network: MemberNetworkSettings;
  openStore: () => Promise<S>;
  /** Opens the native trie builder the member checks roots with. */
  openBuilder: () => Promise<NativeChildRpc>;
  /** Opens the block store in the follower's database over `blobs`. */
  openHeld: (blobs: DaBlobStore, store: S) => HeldBlocks;
  startL1: (store: S, wiring: CommitteeFollowerWiring) => Promise<RuntimeL1>;
  write: (stream: "stdout" | "stderr", line: string) => void;
  /** The process's exit, called once with 1 after a fault. */
  exit: (code: number) => void;
  /** Monotonic milliseconds, for the tick's liveness. */
  now?: () => number;
  checkWorkerEntry?: URL;
}>;

export type CommitteeRuntime<S extends RuntimeStore> = Readonly<{
  store: S;
  member: CommitteeMember;
  held: HeldBlocks;
  blobs: DaBlobStore;
  landing: LandingComparison;
  /** One tick now, or the one in flight. */
  runTick: () => Promise<void>;
  readiness: () => Promise<
    CommitteeReadiness &
      Readonly<{
        l1Source: readonly CommitteeL1Readiness[];
        poolReadStartedAt?: string;
      }>
  >;
  health: () => CommitteeHealth;
  /** Stops everything, in order; settles once all of it stopped. */
  stop: () => Promise<void>;
}>;

const asError = (error: unknown): Error =>
  error instanceof Error ? error : new Error(String(error));

const requireDirectory = (path: string): void => {
  let directory = false;
  try {
    directory = statSync(path).isDirectory();
  } catch {
    /* Refused below. */
  }
  if (!directory)
    throw new Error(`DA_BLOB_STORE_PATH ${path} is not an existing directory`);
};

/**
 * The manifest window, made once the follower's slot length is read. Until
 * then it refuses every manifest, as it does until a status carried the tip
 * and the prune boundary; a failed read is tried again at the next status.
 */
const manifestWindowOf = (
  slotTime: RuntimeL1["slotTime"],
  log: (event: Record<string, string>) => void,
) => {
  let window: ManifestWindow | undefined;
  let last: FollowStatus | undefined;
  let reading = false;
  return {
    onStatus: (status: FollowStatus): void => {
      last = status;
      if (window !== undefined) {
        window.onStatus(status);
        return;
      }
      if (reading) return;
      reading = true;
      slotTime()
        .then((time) => {
          window = new ManifestWindow(time);
          if (last !== undefined) window.onStatus(last);
        })
        .catch((error: unknown) => {
          log({
            event: "committee_slot_length_unread",
            error: asError(error).message,
          });
        })
        .finally(() => {
          reading = false;
        });
    },
    manifestSlot: (time: bigint) => window?.manifestSlot(time),
  };
};

/** What the runtime opened, each stopped by `stop` in order. */
type Opened<S> = {
  store?: S;
  builder?: NativeChildRpc;
  l1?: RuntimeL1;
  responder?: RuntimeResponder;
  responseLoop?: AvailabilityResponseLoop;
  member?: CommitteeMember;
  backfill?: Backfill;
  tick?: CommitteeTick;
};

/**
 * Starts the committee member's side of the process and owns it: the store,
 * the blob directory, the native trie builder, the follower with the
 * member's block retention, the block store, the member, the landing
 * comparison and backfill, the availability responder, and the tick. A
 * start that fails part-way stops what it started and throws.
 *
 * Each follower status goes to the manifest window, the member's prune
 * boundary, the tick and the DA parameters check, in that order. A fault of
 * the member, a throw from backfill, or a tick in flight past the L1 view
 * deadline stops the runtime and exits the process non-zero, once.
 */
export const startCommitteeRuntime = async <S extends RuntimeStore>(
  parts: CommitteeRuntimeParts<S>,
): Promise<CommitteeRuntime<S>> => {
  const { config, write } = parts;
  const now = parts.now ?? (() => performance.now());
  const opened: Opened<S> = {};
  let started = false;
  let fault: Readonly<{ source: string; error: Error }> | undefined;
  let stopping: Promise<void> | undefined;

  const log = (event: Record<string, string>): void => {
    write("stderr", `${JSON.stringify(event)}\n`);
  };
  const stopStep = async (step: string, run: () => unknown): Promise<void> => {
    try {
      await run();
    } catch (error) {
      log({
        event: "committee_runtime_stop_failed",
        step,
        error: asError(error).message,
      });
    }
  };
  // The tick first, so nothing new starts; the member before backfill,
  // whose block steps run in the member's turn; the responder and the
  // follower once nothing reads them; the builder once the member's checks
  // ended; the store last, as the follower writes on its lock's session.
  const stop = (): Promise<void> =>
    (stopping ??= (async () => {
      await stopStep("tick", () => opened.tick?.stop());
      await stopStep("member", () => opened.member?.stop());
      await stopStep("backfill", () => opened.backfill?.stop());
      await stopStep("responder", () => {
        opened.responseLoop?.stop();
        opened.responder?.close();
      });
      await stopStep("follower", () => opened.l1?.stop());
      await stopStep("builder", () => opened.builder?.close());
      await stopStep("store", () => opened.store?.close());
    })());
  const onFault = (source: string, error: Error): void => {
    if (fault !== undefined || stopping !== undefined) return;
    fault = { source, error };
    log({
      event: COMMITTEE_MEMBER_FAULT,
      source,
      error: error.message,
      outcome: "the member stopped on a fault; the process exits non-zero",
    });
    // A fault during the start fails the start instead.
    if (!started) return;
    const disarm = armExitDeadline({ exit: parts.exit, code: 1 });
    void stop().then(() => {
      if (disarm()) parts.exit(1);
    });
  };

  try {
    const store = (opened.store = await parts.openStore());
    await store.initDeployment(config.hubOraclePolicyId);
    requireDirectory(config.blobStorePath);
    const blobs = new DaBlobStore(config.blobStorePath);
    const builder = (opened.builder = await parts.openBuilder());

    // Statuses come from the follower's start on; the receivers, made just
    // after, are given the last status then.
    let last: FollowStatus | undefined;
    const fanOut: { receive?: (status: FollowStatus) => void } = {};
    // Nothing in memory names a blob before the member starts.
    let named = (_blobId: Buffer): boolean => false;
    const l1 = (opened.l1 = await parts.startL1(store, {
      retention: {
        blobs,
        isNamed: (blobId) => named(blobId),
        retentionDays: config.retentionDays,
        maturityMs: MIDGARD_RETENTION_WINDOW.maturityMs,
      },
      onStatus: (status) => {
        last = status;
        fanOut.receive?.(status);
      },
    }));
    const held = parts.openHeld(blobs, store);
    const landing = new LandingComparison(l1.store);
    const window = manifestWindowOf(l1.slotTime, log);
    const late: { member?: CommitteeMember; backfill?: Backfill } = {};
    const daParams = new DaParamsCheck(
      l1.daParams,
      l1.store,
      config.daParams,
      () => late.member?.onMatch(),
    );
    const member = (late.member = new CommitteeMember({
      network: parts.network,
      deploymentFingerprint: config.deploymentFingerprint,
      held,
      blobs,
      signer: parts.signer,
      signerIndex: parts.signerIndex,
      commitment: parts.commitment,
      builder,
      manifestSlot: window.manifestSlot,
      daParamsVerdict: () => daParams.current(),
      onFailure: (error) => onFault("member", error),
      alsoNamed: (blobId) => late.backfill?.isNamed(blobId) ?? false,
      ...(parts.checkWorkerEntry === undefined
        ? {}
        : { checkWorkerEntry: parts.checkWorkerEntry }),
    }));
    const bondPool = createDaBondPoolMonitor({ writeEvent: log });
    let poolReadStartedAt: string | undefined;
    const tick = new CommitteeTick({
      landing: (status) => landing.step(status),
      backfill: () => late.backfill?.step() ?? Promise.resolve(),
      readBondPool: async () => {
        try {
          const startedAt = new Date().toISOString();
          bondPool.record(await l1.readBondPool());
          // A reader can ask whether a complete read began after an L1 event.
          poolReadStartedAt = startedAt;
        } catch (error) {
          bondPool.recordReadFailure(error);
        }
      },
      nudgeResponder: () => {
        void opened.responseLoop?.nudge();
      },
      onBackfillFault: (error) => onFault("backfill", error),
      hungAfterMs: config.l1ViewFatalMs,
      // Nothing in the process ends a tick that never returns, so the
      // process exits and whatever supervises it starts a new one.
      onHung: (inFlightMs) =>
        onFault(
          "tick",
          new Error(
            `a tick has been in flight ${Math.round(inFlightMs).toString()} ms, past the ${config.l1ViewFatalMs.toString()} ms L1 view deadline`,
          ),
        ),
      onLandingFailure: (error) => {
        log({ event: "committee_landing_step_failed", error: error.message });
      },
      now,
    });
    // Synchronous receivers first, each keeping only its own state; the DA
    // parameters check reads the follower's facts and resumes the waiting
    // blocks as member steps, by when the others have this status.
    fanOut.receive = (status) => {
      try {
        window.onStatus(status);
        const boundary = status.prune.prunedThroughSlot;
        if (boundary !== null) member.prunedThrough(BigInt(boundary));
        tick.onStatus(status);
        daParams.observe(status).catch((error: unknown) => {
          log({
            event: "committee_da_params_check_failed",
            error: asError(error).message,
          });
        });
      } catch (error) {
        log({
          event: "committee_follower_status_failed",
          error: asError(error).message,
        });
      }
    };
    if (last !== undefined) fanOut.receive(last);

    opened.responder = l1.responder({ held, blobs });
    const responder = opened.responder;
    if (responder !== undefined)
      opened.responseLoop = createAvailabilityResponseLoop({
        drain: () => responder.responder.drain(),
        write,
        pollIntervalMs: config.pollIntervalMs,
      });

    opened.member = member;
    await member.start();
    named = member.isNamed;
    opened.backfill = late.backfill = new Backfill({
      landing,
      held,
      blobs,
      network: member.network!,
      member,
      commitment: parts.commitment,
    });
    if (fault !== undefined) throw fault.error;
    started = true;
    opened.tick = tick;
    tick.start(config.pollIntervalMs);
    opened.responseLoop?.start();

    const queueTable = async (): Promise<QueueTableState> => {
      try {
        return (await l1.store.transaction("read", holdsUndecodedQueueRow))
          ? { kind: "undecoded" }
          : { kind: "decoded" };
      } catch (error) {
        return { kind: "unread", reason: asError(error).message };
      }
    };
    return {
      store,
      member,
      held,
      blobs,
      landing,
      runTick: () => tick.run(),
      readiness: async () => {
        const l1Source = l1.readiness();
        const reasons = [
          ...committeeReadinessReasons({
            l1: l1Source,
            queueTable: await queueTable(),
            memberFault: fault?.error.message,
            daParams: daParams.current(),
            bondPool: bondPool.latest(),
            wantedListFull: landing.listFull,
          }),
          ...(opened.responseLoop?.reasons() ?? []),
        ];
        return {
          ready: reasons.length === 0,
          reasons,
          l1Source,
          poolReadStartedAt,
        };
      },
      health: () => {
        const numbers = memberHealthJson(memberHealth(landing, member));
        const inFlightMs = tick.inFlightMs();
        // A tick in flight past the L1-view deadline cannot recover in the
        // process: the tick's next interval exits it (`onHung`), and this
        // names the reason until then.
        return inFlightMs !== undefined && inFlightMs > config.l1ViewFatalMs
          ? {
              ok: false,
              reason: `committee_tick_hung:${Math.round(inFlightMs).toString()}`,
              member: numbers,
            }
          : { ok: true, member: numbers };
      },
      stop,
    };
  } catch (error) {
    await stop();
    throw error;
  }
};
