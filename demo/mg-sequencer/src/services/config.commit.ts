import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { isProductionDeploymentProfileName } from "@al-ft/midgard-core/deployment-profile";
import { Config, Option } from "effect";

import { positiveSafeInteger } from "../artifact-schema.js";
import { blockExUnitsBudgetConfig } from "./config.block-ex-units-budget.js";
import {
  cappedPositiveSafeIntegerConfig,
  integerConfig,
  nonNegativeSafeIntegerConfig,
  positiveSafeIntegerConfig,
  stringConfig,
} from "./config.parse.js";

/** Default operator L2 fee claim threshold (50 ADA). */
export const DEFAULT_FEE_CLAIM_THRESHOLD_LOVELACE = 50_000_000n;

/** Default cadence for checking accrued L2 fees to claim (60 s). */
export const DEFAULT_L2_FEE_CLAIM_INTERVAL_MS = 60_000;

const feeClaimThresholdConfig = stringConfig(
  "FEE_CLAIM_THRESHOLD_LOVELACE",
  DEFAULT_FEE_CLAIM_THRESHOLD_LOVELACE.toString(),
).pipe(
  Config.mapAttempt((value) => {
    const parsed = BigInt(value.trim());
    if (parsed <= 0n) {
      throw new Error(
        "FEE_CLAIM_THRESHOLD_LOVELACE must be a positive integer",
      );
    }
    return parsed;
  }),
);

/** Production default time ceiling between non-empty block commits (15 min). */
export const PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS = 900_000;

/** Non-production (test/devnet/emulator) default commit interval (1 s). */
export const NON_PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS = 1_000;

/**
 * Maximum time a pending L1 user event (deposit, withdrawal, forced tx) waits
 * for a time-based commit on production profiles (10 min): leaves 8 min of
 * `max_validity_range_ms` headroom inside the 20-min shift grace period and
 * 30-min negligence timeout.
 */
export const L1_EVENT_COMMIT_CLAMP_MS = 600_000;

/**
 * Resolves `WAIT_BETWEEN_BLOCK_COMMITMENT` from an optional explicit override
 * and the active deployment profile (`900_000 ms` on production profiles,
 * `1_000 ms` on test/devnet profiles).
 */
export const resolveWaitBetweenBlockCommitmentMs = ({
  configured,
  profileName,
}: {
  readonly configured: number | undefined;
  readonly profileName: string;
}): number => {
  if (configured !== undefined) {
    return positiveSafeInteger(configured, "WAIT_BETWEEN_BLOCK_COMMITMENT");
  }
  return isProductionDeploymentProfileName(profileName)
    ? PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS
    : NON_PRODUCTION_DEFAULT_WAIT_BETWEEN_BLOCK_COMMITMENT_MS;
};

/**
 * How the node builds, commits and merges blocks: block limits and the build
 * cost model, the commit and merge cadence, the state-queue mutation lease
 * and the operator watchdog.
 */
export const commitConfig = Config.all({
  WAIT_BETWEEN_BLOCK_COMMITMENT: Config.option(
    Config.integer("WAIT_BETWEEN_BLOCK_COMMITMENT"),
  ),
  UNCONFIRMED_BLOCK_MAX_AGE_MS: integerConfig(
    "UNCONFIRMED_BLOCK_MAX_AGE_MS",
    180_000,
  ),
  WAIT_BETWEEN_MERGE_TXS: integerConfig("WAIT_BETWEEN_MERGE_TXS", 10000),
  FEE_CLAIM_THRESHOLD_LOVELACE: feeClaimThresholdConfig,
  L2_FEE_CLAIM_INTERVAL_MS: positiveSafeIntegerConfig(
    "L2_FEE_CLAIM_INTERVAL_MS",
    DEFAULT_L2_FEE_CLAIM_INTERVAL_MS,
  ),
  OPERATOR_WATCHDOG_ENABLED: Config.boolean("OPERATOR_WATCHDOG_ENABLED").pipe(
    Config.withDefault(true),
  ),
  OPERATOR_WATCHDOG_PATIENCE_MS: nonNegativeSafeIntegerConfig(
    "OPERATOR_WATCHDOG_PATIENCE_MS",
    120_000,
  ),
  STATE_QUEUE_MUTATION_LEASE_TTL_MS: positiveSafeIntegerConfig(
    "STATE_QUEUE_MUTATION_LEASE_TTL_MS",
    10 * 60 * 1000,
  ),
  /** Unset is a third of the TTL, at most a minute. */
  STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS: Config.option(
    Config.integer("STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS").pipe(
      Config.mapAttempt((value) =>
        positiveSafeInteger(
          value,
          "STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS",
        ),
      ),
    ),
  ),
  /** The longest a state-queue mutation lease may be held before `/readyz`
   * names its holder (`state_queue_lease_held_long`): the
   * `commit_worker_failed` escalation bound, until real hold times are
   * measured. */
  STATE_QUEUE_MUTATION_LEASE_MAX_HOLD_MS: positiveSafeIntegerConfig(
    "STATE_QUEUE_MUTATION_LEASE_MAX_HOLD_MS",
    10 * 60 * 1000,
  ),
  /** The commit-event depth d: the deployment profile's
   * `l1_finality.commit_event_depth`. A commit's anchor is the follower
   * block d below the view it is planned at, and its header end is at most
   * the anchor's time + event_wait - 1 (`database/commit-anchor.ts`). */
  COMMIT_EVENT_DEPTH: Config.succeed(
    DEPLOYMENT_MANIFEST_L1_FINALITY.commitEventDepth,
  ),
  /** The per-block declared ex-units budget for normal transactions
   * (`config.block-ex-units-budget.ts`). */
  BLOCK_EX_UNITS_BUDGET: blockExUnitsBudgetConfig,
  COMMIT_MAX_L2_TX_COUNT: cappedPositiveSafeIntegerConfig(
    "COMMIT_MAX_L2_TX_COUNT",
    MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount,
    MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount,
  ),
  COMMIT_MAX_LEDGER_OP_COUNT: cappedPositiveSafeIntegerConfig(
    "COMMIT_MAX_LEDGER_OP_COUNT",
    MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount,
    MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount,
  ),
  COMMIT_MAX_TRANSITION_STEP_COUNT: cappedPositiveSafeIntegerConfig(
    "COMMIT_MAX_TRANSITION_STEP_COUNT",
    MIDGARD_CONSENSUS_LIMITS.maxTransitionStepCount,
    MIDGARD_CONSENSUS_LIMITS.maxTransitionStepCount,
  ),
}).pipe(
  Config.mapAttempt(
    ({ STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS: renew, ...settings }) => {
      const ttl = settings.STATE_QUEUE_MUTATION_LEASE_TTL_MS;
      const renewIntervalMs = Option.getOrElse(renew, () =>
        Math.min(60 * 1000, Math.max(1, Math.floor(ttl / 3))),
      );
      if (renewIntervalMs >= ttl) {
        throw new Error(
          "STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS must be less than STATE_QUEUE_MUTATION_LEASE_TTL_MS",
        );
      }
      return {
        ...settings,
        STATE_QUEUE_MUTATION_LEASE_RENEW_INTERVAL_MS: renewIntervalMs,
      };
    },
  ),
);
