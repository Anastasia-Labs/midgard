import { canonicalJson } from "@al-ft/midgard-core/canonical-json";
import { computeHash32 } from "@al-ft/midgard-core/codec";
import {
  MIDGARD_CONSENSUS_PROFILE,
  MIDGARD_CONSENSUS_PROFILE_DIGEST,
  type MidgardConsensusProfile,
} from "@al-ft/midgard-core/consensus-profile";
import type { WirePhaseACandidateV1 } from "@al-ft/midgard-validation/wire";
import { TxHash } from "@lucid-evolution/lucid";
import { Deferred, Effect, MutableRef, Ref, SubscriptionRef } from "effect";

import type { DaProducerTransport } from "../da/libp2p-producer.parse-committee-peers.js";
import {
  type CommitWorkerHost,
  makeCommitWorkerHost,
} from "../fibers/block-commitment.run-commit-worker-in-thread.js";
import type { OperatorMembershipState } from "../l1-operator-set/membership.js";
import type { PublishedOperatorSet } from "../l1-operator-set/snapshot.js";
import type { AdmittedTxValidationCert } from "../mpf/admission-validation-cert.js";
import type { SoftFeedPublisher } from "../soft-feed/publisher.js";
import {
  initialValidationTraceDefenseHealth,
  type ValidationTraceDefenseHealth,
} from "../validation-trace-defense/health.js";
import type { CommitPlanningSnapshot } from "../workers/commit-planning-notice.js";
import { SerializedStateQueueUTxO } from "../workers/utils/commit-block-header.js";
import type { CommitDaFramePressureSnapshot } from "../workers/utils/commit-block-planner.commit-da-frame-notice.js";
import {
  type AdmissionInputClaims,
  makeAdmissionInputClaims,
} from "./admission-input-claims.js";
import {
  type FollowerWriteGateLocal,
  initialFollowerWriteGateLocal,
} from "./follower-write-gate.local.js";
import {
  type CommitBuildAlarms,
  NO_COMMIT_BUILD_ALARMS,
} from "./globals.commit-build-alarms.js";
import type { IdleBackoffState } from "./globals.idle-backoff.js";
import {
  initialL1ControlPlaneActivity,
  type L1ControlPlaneActivity,
} from "./globals.l1-control-plane.js";
import {
  type AdmissionBacklogGauge,
  type AdmissionBacklogGaugeState,
  type AttestationTimeoutCorrectionHealth,
  type CommitPipelinePhase,
  type L1ProviderHealthEvidence,
  type MempoolLedgerStale,
} from "./globals.next-l1-provider-health-evidence.js";
import {
  L1_FOLLOWER_NOT_STARTED,
  type L1FollowerState,
} from "./l1-follower.readiness.js";
import type { NativeMpfOwnerService } from "./mpf-native-owner/index.js";
import type { SettlementHealth } from "./settlement.js";
import type {
  TransientBudgetExhaustedError,
  TransientExhaustion,
} from "./transient-exhaustion.js";

export type PhaseACacheEntry = {
  readonly rulesKey: string;
  readonly wireCandidate: WirePhaseACandidateV1;
};

export type PhaseACache = Map<string, PhaseACacheEntry>;

export type PendingWithdrawalOutRefsCacheEntry = {
  readonly withdrawalsVersion: number;
  readonly gateEpoch: string | undefined;
  readonly outRefs: ReadonlySet<string>;
};

export const PHASE_A_CACHE_MAX_ENTRIES = 8_192;

const consensusProfileDigests = new WeakMap<MidgardConsensusProfile, string>();

const consensusProfileDigest = (profile: MidgardConsensusProfile): string => {
  if (profile === MIDGARD_CONSENSUS_PROFILE) {
    return MIDGARD_CONSENSUS_PROFILE_DIGEST;
  }
  let digest = consensusProfileDigests.get(profile);
  if (digest === undefined) {
    digest = computeHash32(
      Buffer.from(canonicalJson(profile, "V1 consensus profile"), "utf8"),
    ).toString("hex");
    consensusProfileDigests.set(profile, digest);
  }
  return digest;
};

export const phaseACacheRulesKey = (rules: {
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly consensusProfile?: MidgardConsensusProfile;
}): string => {
  const profile = rules.consensusProfile ?? MIDGARD_CONSENSUS_PROFILE;
  return `${rules.expectedNetworkId.toString()}:${rules.minFeeA.toString()}:${rules.minFeeB.toString()}:${consensusProfileDigest(profile)}`;
};

export const putPhaseACache = (
  cache: PhaseACache,
  txIdHex: string,
  entry: PhaseACacheEntry,
  maxEntries = PHASE_A_CACHE_MAX_ENTRIES,
): void => {
  if (cache.has(txIdHex)) {
    cache.delete(txIdHex);
  } else if (cache.size >= maxEntries) {
    const oldest = cache.keys().next().value;
    if (oldest !== undefined) cache.delete(oldest);
  }
  cache.set(txIdHex, entry);
};

/**
 * Process-wide mutable references shared between long-running fibers.
 *
 * These refs hold operational state that does not belong in durable storage but
 * still needs coordination across workers, readiness checks, and recovery
 * paths.
 */
export class Globals extends Effect.Service<Globals>()("Globals", {
  effect: Effect.gen(function* () {
    const now = Date.now();

    // Blocks in the landed state queue, as last read.
    const BLOCKS_IN_QUEUE = yield* Ref.make<number>(0);

    // The latest merge this process submitted whose landing it still awaits,
    // and when its landing wait failed on the monotonic clock (null while it
    // runs): a scheduled merge skips while the landed queue shows its header,
    // until one landing-wait budget after that failure.
    const MERGE_AWAITING_LANDING = yield* Ref.make<{
      readonly txHash: string;
      readonly headerHash: string;
      readonly waitFailedAtMonotonicMs: number | null;
    } | null>(null);
    // This operator's membership and the operator set, as the follower
    // driver's operator-set hook last derived them (unknown and unset until
    // its first run).
    const OPERATOR_MEMBERSHIP =
      yield* Ref.make<OperatorMembershipState>("unknown");
    const OPERATOR_SET = yield* Ref.make<PublishedOperatorSet | undefined>(
      undefined,
    );
    // Completed by the first published removal; the node then shuts down
    // (`untilOperatorRemoved`).
    const OPERATOR_REMOVED = yield* Deferred.make<void>();

    // Prevents overlapping commitment workers (periodic + manual trigger).
    const COMMIT_WORKER_ACTIVE = yield* Ref.make<boolean>(false);
    // Single warm reusable block-commitment worker thread for this node.
    const COMMIT_WORKER: CommitWorkerHost = makeCommitWorkerHost();

    // Latest measured worker candidate, separate from liveness holds. Null is
    // unmeasured/idle, not evidence that the ledger has zero frame pressure.
    const COMMIT_DA_FRAME_PRESSURE =
      yield* Ref.make<CommitDaFramePressureSnapshot | null>(null);

    // The commit stage the last held build stopped at, and the stages whose
    // rejections reached a build's limit; see globals.commit-build-alarms.ts.
    const COMMIT_BUILD_ALARMS = yield* Ref.make<CommitBuildAlarms>(
      NO_COMMIT_BUILD_ALARMS,
    );

    // Serializes pre-worker scheduler alignment with actual mutation workers.
    // COMMIT_WORKER_ACTIVE intentionally remains true only for the worker phase.
    const COMMIT_PLANNING = yield* Ref.make<CommitPlanningSnapshot | null>(
      null,
    );
    const COMMIT_PIPELINE_PHASE = yield* Ref.make<CommitPipelinePhase>("idle");

    // Parent fibers hold this permit across provider-using child-worker
    // lifetimes. Child workers and commit-time barriers never acquire it
    // themselves, which keeps the acquisition non-reentrant.
    const L1_CONTROL_PLANE = yield* Effect.makeSemaphore(1);
    // Raw provider liveness probes intentionally do not use L1_CONTROL_PLANE:
    // they never touch shared Lucid state. This separate permit deduplicates
    // concurrent readiness requests while a long-running Lucid action owns the
    // control plane.
    const L1_PROVIDER_DIRECT_PROBE = yield* Effect.makeSemaphore(1);
    const L1_PROVIDER_HEALTH = yield* Ref.make<L1ProviderHealthEvidence>({
      evidenceRevision: 0,
      lastObservationKind: null,
      lastExactEvidenceRevision: 0,
      lastExactObservationKind: null,
      lastSuccessAtMs: 0,
      lastExactSuccessAtMs: 0,
      lastExactFailureAtMs: 0,
      lastExactFailure: null,
      lastSuccessKind: null,
      lastFailureAtMs: 0,
      lastFailure: null,
      lastLedgerSlot: null,
    });

    // The state queue's tail commit base, from the last landed state-queue
    // snapshot.
    const AVAILABLE_CONFIRMED_BLOCK = yield* Ref.make<
      "" | SerializedStateQueueUTxO
    >("");
    // Header hash (hex) of the latest landed state-queue tail block, used as
    // `parentHeaderHash` for signed soft-confirmation batches.
    const LATEST_LANDED_HEADER_HASH = yield* Ref.make<string | undefined>(
      undefined,
    );
    // Single libp2p host transport shared across DA, snapshots, soft-feed,
    // and operator mempool gossip while `retainedPayloadServerThread` runs.
    const LIBP2P_NODE_TRANSPORT = yield* Ref.make<
      DaProducerTransport | undefined
    >(undefined);
    // Batched push-only soft-confirmation publisher bound to the libp2p host.
    const SOFT_FEED_PUBLISHER = yield* Ref.make<SoftFeedPublisher | undefined>(
      undefined,
    );

    // Accumulator for the number of processed mempool transactions (only used
    // in metrics)
    const PROCESSED_UNSUBMITTED_TXS_COUNT = yield* Ref.make<number>(0);

    // Accumulator for the total size of L2 transactions submitted in a state
    // queue block.
    const PROCESSED_UNSUBMITTED_TXS_SIZE = yield* Ref.make<number>(0);

    const UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH = yield* Ref.make<"" | TxHash>(
      "",
    );
    const UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS = yield* Ref.make<number>(0);

    // The end time of the latest block the node has locally accepted as the
    // pre-state boundary for the next block (confirmed on startup, then
    // advanced optimistically on successful submissions).
    const LATEST_LOCAL_BLOCK_END_TIME_MS = yield* Ref.make<number>(0);

    // Every writer of mempool_ledger outside the validation cache marks the
    // keys it changed, once its write has committed, or every key when it
    // cannot name them.
    const MEMPOOL_LEDGER_STALE = yield* Ref.make<MempoolLedgerStale>({
      all: false,
      keys: new Set(),
    });

    // Coordinates event-driven tx queue wakeups without allowing overlapping
    // validation processors.
    const TX_QUEUE_PROCESSOR_ACTIVE = yield* Ref.make<number>(0);
    // Monotone generation avoids losing a wake when two drain loops finish
    // concurrently after a submit-side wakeup was coalesced.
    const TX_QUEUE_WAKE_GENERATION = yield* Ref.make<bigint>(0n);

    // Architecture G is the only component allowed to hold the ledger Level
    // lock. Workers receive opaque MessagePorts and never see this service or
    // its Level path directly.
    const SETTLEMENT_HEALTH = yield* Ref.make<SettlementHealth>({
      observedAt: now,
      state: "starting",
      detail: "settlement worker starting",
    });
    // This process's side of the follower write gate: the epoch
    // its driver took, whether a recompute is pending, and the producers
    // running under permits (`follower-write-gate.ts`).
    const FOLLOWER_WRITE_GATE = yield* Ref.make<FollowerWriteGateLocal>(
      initialFollowerWriteGateLocal(),
    );
    // The node's L1 follower: the shared follow loop and its
    // follower-change driver, or why the node has none.
    const L1_FOLLOWER = yield* Ref.make<L1FollowerState>(
      L1_FOLLOWER_NOT_STARTED,
    );
    // Bumped by the follower driver each time it applies a new view:
    // the head change the planner fibers wake on (`l1-head-trigger.ts`).
    const L1_HEAD_SEQUENCE = yield* SubscriptionRef.make<number>(0);
    // Bumped after the tx-queue processor accepts transactions: the wake of
    // the forwarder that shares them with the other operators.
    const L2_PEER_FORWARD_GENERATION = yield* SubscriptionRef.make<number>(0);
    // By peer operator key hash: the pending tx ids (hex) that peer's last
    // signed inventory answer showed it holds. Written by the forwarder,
    // read by the scheduler push at a shift end.
    const L2_PEER_HELD_TXS = yield* Ref.make<
      ReadonlyMap<string, ReadonlySet<string>>
    >(new Map());

    const NATIVE_MPF_OWNER = yield* Ref.make<NativeMpfOwnerService | undefined>(
      undefined,
    );
    // Hybrid durable-admission backlog gauge. These fields share one cell so
    // a refresh can roll the local delta into the base without exposing an
    // under-counted intermediate state to concurrent submit handlers.
    const ADMISSION_BACKLOG_GAUGE: AdmissionBacklogGauge =
      MutableRef.make<AdmissionBacklogGaugeState>({
        ADMISSION_BACKLOG_BASE: 0n,
        ADMISSION_BACKLOG_LOCAL_DELTA: 0n,
        ADMISSION_BACKLOG_IN_FLIGHT: 0n,
        ADMISSION_BACKLOG_BYTES_BASE: 0n,
        ADMISSION_BACKLOG_BYTES_LOCAL_DELTA: 0n,
        ADMISSION_BACKLOG_BYTES_IN_FLIGHT: 0n,
        ADMISSION_BACKLOG_REFRESHED_AT: 0,
      });

    // First-seen input claims of the txs pending admission or validation.
    // Read and written only in synchronous sections, by
    // admission, the tx-queue processor's verdict hooks and the startup
    // rebuild.
    const ADMISSION_INPUT_CLAIMS: AdmissionInputClaims =
      makeAdmissionInputClaims();
    // Bounded one-shot FIFO cache of Phase A candidates built on submit-check
    // workers and consumed by the tx-queue processor on the first batch.
    const PHASE_A_CACHE: PhaseACache = new Map();
    // Cached pending withdrawal ledger outrefs for tx-queue-processor Phase B,
    // invalidated whenever withdrawal_utxos or the applied L1 follower view changes.
    const PENDING_WITHDRAWAL_OUTREFS = MutableRef.make<
      PendingWithdrawalOutRefsCacheEntry | undefined
    >(undefined);

    // Worker liveness signals used by readiness checks.
    const HEARTBEAT_BLOCK_COMMITMENT = yield* Ref.make<number>(now);
    const HEARTBEAT_MERGE = yield* Ref.make<number>(now);
    const HEARTBEAT_TX_QUEUE_PROCESSOR = yield* Ref.make<number>(now);

    // Who holds and who waits for L1_CONTROL_PLANE, read by readiness to tell
    // a wedged permit from a busy one.
    const L1_CONTROL_PLANE_ACTIVITY = yield* Ref.make<L1ControlPlaneActivity>(
      initialL1ControlPlaneActivity(),
    );
    // Conditions that stop the node making progress without stopping any
    // fiber, keyed by their source; each source clears its own once it
    // recovers. Readiness reports them.
    const LIVENESS_REASONS = yield* Ref.make<ReadonlyMap<string, string>>(
      new Map(),
    );
    // Failed once a transient failure outlived its bound; the node exits
    // non-zero on it (`transient-exhaustion.ts`).
    const TRANSIENT_EXHAUSTION: TransientExhaustion = yield* Deferred.make<
      never,
      TransientBudgetExhaustedError
    >();
    // Commit-worker attempts since the last successful commit that failed on
    // a local fault (this process's Ed25519 verifier fault, or a withdrawal
    // row it cannot classify), whichever row each named; only a successful
    // commit resets it. `row` is the latest such row, kept for the exit's
    // detail. Bounded by `LOCAL_FAULT_RUN_LIMIT`
    // (`block-commitment.worker-readiness.ts`).
    const COMMIT_WORKER_LOCAL_FAULT_RUNS = yield* Ref.make<{
      readonly runs: number;
      readonly row: string | undefined;
    }>({ runs: 0, row: undefined });
    // Set by the commitment fiber each tick: true while it found no pending
    // tx or user-event work, so the confirmation fiber may back off.
    const COMMIT_PIPELINE_IDLE = yield* Ref.make<boolean>(false);
    // The backlog that tick counted, which sizes the commitment's L1
    // control-plane hold without querying it again under the permit.
    const COMMIT_PIPELINE_BACKLOG = yield* Ref.make<{
      readonly mempoolTxCount: number;
      readonly pendingUserEventCount: number;
    }>({ mempoolTxCount: 0, pendingUserEventCount: 0 });
    const IDLE_BACKOFF = yield* Ref.make<ReadonlyMap<string, IdleBackoffState>>(
      new Map(),
    );
    // The last state each recurring status log reported, so it logs once per
    // change rather than once per tick.
    const LOGGED_STATES = yield* Ref.make<ReadonlyMap<string, string>>(
      new Map(),
    );
    const ATTESTATION_TIMEOUT_CORRECTION_HEALTH =
      yield* Ref.make<AttestationTimeoutCorrectionHealth>({
        lastProgressAtMs: now,
        lastQueueReadAtMs: now,
        lastFailureAtMs: 0,
        lastError: null,
        consecutiveFailures: 0,
        oldestUnattestedHeader: null,
      });
    const VALIDATION_TRACE_DEFENSE_HEALTH =
      yield* Ref.make<ValidationTraceDefenseHealth>(
        initialValidationTraceDefenseHealth(now),
      );

    return {
      BLOCKS_IN_QUEUE,
      MERGE_AWAITING_LANDING,
      OPERATOR_MEMBERSHIP,
      OPERATOR_SET,
      OPERATOR_REMOVED,
      COMMIT_WORKER_ACTIVE,
      COMMIT_WORKER,
      COMMIT_DA_FRAME_PRESSURE,
      COMMIT_PLANNING,
      COMMIT_BUILD_ALARMS,
      COMMIT_PIPELINE_PHASE,
      L1_CONTROL_PLANE,
      SETTLEMENT_HEALTH,
      L1_PROVIDER_DIRECT_PROBE,
      L1_PROVIDER_HEALTH,
      AVAILABLE_CONFIRMED_BLOCK,
      LATEST_LANDED_HEADER_HASH,
      LIBP2P_NODE_TRANSPORT,
      SOFT_FEED_PUBLISHER,
      PROCESSED_UNSUBMITTED_TXS_COUNT,
      PROCESSED_UNSUBMITTED_TXS_SIZE,
      UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH,
      UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS,
      LATEST_LOCAL_BLOCK_END_TIME_MS,
      MEMPOOL_LEDGER_STALE,
      TX_QUEUE_PROCESSOR_ACTIVE,
      TX_QUEUE_WAKE_GENERATION,
      NATIVE_MPF_OWNER,
      FOLLOWER_WRITE_GATE,
      L1_FOLLOWER,
      L1_HEAD_SEQUENCE,
      L2_PEER_FORWARD_GENERATION,
      L2_PEER_HELD_TXS,
      ADMISSION_BACKLOG_GAUGE,
      ADMISSION_INPUT_CLAIMS,
      ADMISSION_VALIDATION_CERTS: new Map<string, AdmittedTxValidationCert>(),
      PHASE_A_CACHE,
      PENDING_WITHDRAWAL_OUTREFS,
      HEARTBEAT_BLOCK_COMMITMENT,
      HEARTBEAT_MERGE,
      HEARTBEAT_TX_QUEUE_PROCESSOR,
      ATTESTATION_TIMEOUT_CORRECTION_HEALTH,
      VALIDATION_TRACE_DEFENSE_HEALTH,
      L1_CONTROL_PLANE_ACTIVITY,
      LIVENESS_REASONS,
      TRANSIENT_EXHAUSTION,
      COMMIT_WORKER_LOCAL_FAULT_RUNS,
      COMMIT_PIPELINE_IDLE,
      COMMIT_PIPELINE_BACKLOG,
      IDLE_BACKOFF,
      LOGGED_STATES,
    };
  }),
}) {}

/**
 * Runs `effect` under the process-wide L1 control-plane permit, with its hold
 * capped; see `globals.l1-control-plane.ts`.
 */
export { withL1ControlPlane } from "./globals.l1-control-plane.js";
