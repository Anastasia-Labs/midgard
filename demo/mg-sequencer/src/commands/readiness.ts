import type { OperatorMembershipState } from "../l1-operator-set/membership.js";

/** Path segment of the node's readiness route, `GET /readyz`. */
export const READINESS_ENDPOINT = "readyz";

/**
 * Latest heartbeat timestamps reported by each long-running worker.
 */
export type WorkerHeartbeats = {
  readonly blockCommitment: number;
  readonly merge: number;
  readonly txQueueProcessor: number;
};

/**
 * Inputs required to evaluate node readiness.
 */
export type ReadinessInput = {
  readonly nowMillis: number;
  readonly maxHeartbeatAgeMs: number;
  readonly maxQueueDepth: number;
  readonly queueDepth: number;
  readonly workerHeartbeats: WorkerHeartbeats;
  readonly unresolvedBlockSubmissionAgeMs: number;
  readonly maxUnresolvedBlockSubmissionAgeMs: number;
  readonly dbHealthy: boolean;
  /** Only a registered key awaiting activation is unready here: removal
   * arrives as the liveness reason `operator_removed`, and `unknown` is a
   * readiness detail. */
  readonly operatorMembership?: OperatorMembershipState;
  readonly validationPool?: {
    readonly configuredWorkers: number;
    readonly liveWorkers: number;
    readonly restartingWorkers: number;
    readonly oldestInFlightAgeMs: number;
    readonly jobTimeoutMs: number;
  };
  /** The active state-queue mutation lease, if any: its holder, how long it
   * has held the lease by the database clock, and the longest a hold may
   * last. Renewal keeps a wedged holder's lease active, so only the hold time
   * shows it. */
  readonly stateQueueMutationLease?: {
    readonly holder: string;
    readonly heldMs: number;
    readonly maxHoldMs: number;
  };
};

/**
 * Readiness outcome returned by the readiness endpoint/command.
 */
export type ReadinessResult = {
  readonly ready: boolean;
  readonly reasons: readonly string[];
};

/**
 * Evaluates whether the node is ready to serve traffic based on database
 * health, worker liveness, queue depth, and local recovery state.
 */
export const evaluateReadiness = (input: ReadinessInput): ReadinessResult => {
  const reasons: string[] = [];
  if (input.operatorMembership === "awaiting_activation") {
    reasons.push("operator_not_yet_active");
  }

  if (!input.dbHealthy) {
    reasons.push("db_unhealthy");
  }

  const heartbeatThreshold = Math.max(1, input.maxHeartbeatAgeMs);
  const heartbeatEntries: readonly [string, number][] = [
    ["blockCommitment", input.workerHeartbeats.blockCommitment],
    ["merge", input.workerHeartbeats.merge],
    ["txQueueProcessor", input.workerHeartbeats.txQueueProcessor],
  ];

  for (const [workerName, heartbeatMillis] of heartbeatEntries) {
    const age = input.nowMillis - heartbeatMillis;
    if (age > heartbeatThreshold) {
      reasons.push(`stale_heartbeat:${workerName}:${age}`);
    }
  }

  const queueLimit = Math.max(0, input.maxQueueDepth);
  if (input.queueDepth > queueLimit) {
    reasons.push(`queue_depth_exceeded:${input.queueDepth}:${queueLimit}`);
  }

  if (input.validationPool !== undefined) {
    const pool = input.validationPool;
    if (
      pool.configuredWorkers > 0 &&
      pool.liveWorkers < pool.configuredWorkers
    ) {
      reasons.push(
        `validation_worker_pool_degraded:${pool.liveWorkers}:${pool.configuredWorkers}:${pool.restartingWorkers}`,
      );
    }
    if (pool.oldestInFlightAgeMs > Math.max(1, pool.jobTimeoutMs)) {
      reasons.push(
        `validation_worker_job_timeout:${pool.oldestInFlightAgeMs}:${pool.jobTimeoutMs}`,
      );
    }
  }

  if (
    input.unresolvedBlockSubmissionAgeMs >
    Math.max(0, input.maxUnresolvedBlockSubmissionAgeMs)
  ) {
    reasons.push(
      `unresolved_block_submission:${input.unresolvedBlockSubmissionAgeMs}:${input.maxUnresolvedBlockSubmissionAgeMs}`,
    );
  }

  const lease = input.stateQueueMutationLease;
  if (lease !== undefined && lease.heldMs > lease.maxHoldMs) {
    reasons.push(`state_queue_lease_held_long:${lease.holder}:${lease.heldMs}`);
  }

  return {
    ready: reasons.length === 0,
    reasons,
  };
};
