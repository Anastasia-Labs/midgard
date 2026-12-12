import { availableParallelism } from "node:os";

import { isProductionDeploymentProfileName } from "@al-ft/midgard-core/deployment-profile";
import { Config, Option } from "effect";

import {
  rawImportCheckConfig,
  resolveImportCheckBacklogWorkers,
} from "./config.import-check.js";
import { positiveSafeIntegerConfig, stringConfig } from "./config.parse.js";

const MAX_AUTO_VALIDATION_WORKERS = 4;

export const resolveValidationWorkerPoolSize = (
  configured: number | undefined,
  availableCpus = availableParallelism(),
): number => {
  if (configured === undefined) {
    return Math.max(
      1,
      Math.min(MAX_AUTO_VALIDATION_WORKERS, availableCpus - 2),
    );
  }
  if (!Number.isSafeInteger(configured) || configured < 0) {
    throw new Error(
      "VALIDATION_WORKER_POOL_SIZE must be a non-negative safe integer",
    );
  }
  return configured;
};

export const resolveValidationG4BucketConcurrency = (
  configured: number | undefined,
  workerPoolSize: number,
): number => {
  if (configured === undefined) {
    return Math.max(8, workerPoolSize);
  }
  if (!Number.isSafeInteger(configured) || configured <= 0) {
    throw new Error(
      "VALIDATION_G4_BUCKET_CONCURRENCY must be a positive safe integer",
    );
  }
  return configured;
};

const feeCoefficient = (name: string) =>
  stringConfig(name, "0").pipe(Config.mapAttempt((value) => BigInt(value)));

/**
 * Validates the L2 linear fee floor (`MIN_FEE_A` per byte + `MIN_FEE_B`).
 * Negative coefficients are always rejected; production deployment profiles
 * refuse a zero-fee floor (`MIN_FEE_A === 0n && MIN_FEE_B === 0n`) so a
 * production node cannot start with free L2 spam enabled by default.
 */
export const resolveMinFeeCoefficients = ({
  minFeeA,
  minFeeB,
  profileName,
}: {
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly profileName: string;
}): { readonly MIN_FEE_A: bigint; readonly MIN_FEE_B: bigint } => {
  if (minFeeA < 0n) {
    throw new Error(
      `MIN_FEE_A must be a non-negative integer, received ${minFeeA.toString()}`,
    );
  }
  if (minFeeB < 0n) {
    throw new Error(
      `MIN_FEE_B must be a non-negative integer, received ${minFeeB.toString()}`,
    );
  }
  if (
    isProductionDeploymentProfileName(profileName) &&
    minFeeA === 0n &&
    minFeeB === 0n
  ) {
    throw new Error(
      `MIN_FEE_A and MIN_FEE_B must not both be 0 on production deployment profile ${profileName}`,
    );
  }
  return { MIN_FEE_A: minFeeA, MIN_FEE_B: minFeeB };
};

/**
 * How the node validates admitted transactions: batching, the worker pool,
 * leases and retries, the minimum fee and the import checker.
 */
export const validationConfig = Config.all({
  VALIDATION_BATCH_SIZE: positiveSafeIntegerConfig(
    "VALIDATION_BATCH_SIZE",
    2_048,
  ),
  VALIDATION_BATCH_HARD_CAP: positiveSafeIntegerConfig(
    "VALIDATION_BATCH_HARD_CAP",
    8_192,
  ),
  VALIDATION_MIN_BATCH: positiveSafeIntegerConfig("VALIDATION_MIN_BATCH", 128),
  VALIDATION_G4_BUCKET_CONCURRENCY: Config.option(
    Config.integer("VALIDATION_G4_BUCKET_CONCURRENCY"),
  ),
  VALIDATION_WORKER_POOL_SIZE: Config.option(
    Config.integer("VALIDATION_WORKER_POOL_SIZE"),
  ).pipe(
    Config.mapAttempt((value) =>
      resolveValidationWorkerPoolSize(Option.getOrUndefined(value)),
    ),
  ),
  VALIDATION_WORKER_JOB_TIMEOUT_MS: positiveSafeIntegerConfig(
    "VALIDATION_WORKER_JOB_TIMEOUT_MS",
    30_000,
  ),
  VALIDATION_DRAIN_LOOPS: positiveSafeIntegerConfig(
    "VALIDATION_DRAIN_LOOPS",
    4,
  ),
  TX_QUEUE_POLL_INTERVAL_MS: positiveSafeIntegerConfig(
    "TX_QUEUE_POLL_INTERVAL_MS",
    250,
  ),
  VALIDATION_RETRY_BACKOFF_BASE_MS: positiveSafeIntegerConfig(
    "VALIDATION_RETRY_BACKOFF_BASE_MS",
    250,
  ),
  VALIDATION_RETRY_BACKOFF_MAX_MS: positiveSafeIntegerConfig(
    "VALIDATION_RETRY_BACKOFF_MAX_MS",
    10_000,
  ),
  MIN_FEE_A: feeCoefficient("MIN_FEE_A"),
  MIN_FEE_B: feeCoefficient("MIN_FEE_B"),
  /** The import checker's kill and per-block cap (`config.import-check.ts`). */
  IMPORT_CHECK: rawImportCheckConfig,
}).pipe(
  Config.mapAttempt((settings) => {
    if (settings.VALIDATION_MIN_BATCH > settings.VALIDATION_BATCH_HARD_CAP) {
      throw new Error(
        "VALIDATION_MIN_BATCH must not exceed VALIDATION_BATCH_HARD_CAP",
      );
    }
    if (
      settings.VALIDATION_RETRY_BACKOFF_MAX_MS <
      settings.VALIDATION_RETRY_BACKOFF_BASE_MS
    ) {
      throw new Error(
        "VALIDATION_RETRY_BACKOFF_MAX_MS must not be less than VALIDATION_RETRY_BACKOFF_BASE_MS",
      );
    }
    return {
      ...settings,
      VALIDATION_G4_BUCKET_CONCURRENCY: resolveValidationG4BucketConcurrency(
        Option.getOrUndefined(settings.VALIDATION_G4_BUCKET_CONCURRENCY),
        Math.max(
          settings.VALIDATION_WORKER_POOL_SIZE,
          Math.min(32, Math.max(1, availableParallelism() - 2)),
        ),
      ),
      IMPORT_CHECK: {
        ...settings.IMPORT_CHECK,
        backlogWorkers: resolveImportCheckBacklogWorkers(
          Option.getOrUndefined(settings.IMPORT_CHECK.backlogWorkers),
          settings.VALIDATION_WORKER_POOL_SIZE,
        ),
      },
    };
  }),
);
