import {
  MIDGARD_RETENTION_WINDOW,
  requireRetentionDays,
} from "@al-ft/midgard-core";
import { Config, Option } from "effect";

import {
  integerConfig,
  positiveSafeIntegerConfig,
  stringConfig,
} from "./config.parse.js";

/**
 * The node's Postgres database: the connection and its pools, the
 * write-behind queue, the mempool page size and housekeeping retention.
 */
export const databaseConfig = Config.all({
  POSTGRES_HOST: stringConfig("POSTGRES_HOST", "postgres"), // service name
  POSTGRES_PORT: integerConfig("POSTGRES_PORT", 5432),
  POSTGRES_PASSWORD: stringConfig("POSTGRES_PASSWORD", "postgres"),
  POSTGRES_DB: stringConfig("POSTGRES_DB", "midgard"),
  POSTGRES_USER: stringConfig("POSTGRES_USER", "postgres"),
  POSTGRES_BATCH_POOL_SIZE: positiveSafeIntegerConfig(
    "POSTGRES_BATCH_POOL_SIZE",
    20,
  ),
  POSTGRES_WORKER_POOL_SIZE: positiveSafeIntegerConfig(
    "POSTGRES_WORKER_POOL_SIZE",
    10,
  ),
  MEMPOOL_RETRIEVE_PAGE_SIZE: positiveSafeIntegerConfig(
    "MEMPOOL_RETRIEVE_PAGE_SIZE",
    150_000,
  ),
  WRITE_BEHIND_FLUSH_INTERVAL_MS: positiveSafeIntegerConfig(
    "WRITE_BEHIND_FLUSH_INTERVAL_MS",
    100,
  ),
  WRITE_BEHIND_MAX_BATCH: positiveSafeIntegerConfig(
    "WRITE_BEHIND_MAX_BATCH",
    1_000,
  ),
  WRITE_BEHIND_QUEUE_CAPACITY: positiveSafeIntegerConfig(
    "WRITE_BEHIND_QUEUE_CAPACITY",
    50_000,
  ),
  /** Unset uses the housekeeping default. Zero disables SQL housekeeping. */
  RETENTION_DAYS: Config.option(Config.integer("RETENTION_DAYS")).pipe(
    Config.mapAttempt((value) => {
      if (Option.isNone(value)) return undefined;
      const days = requireRetentionDays(value.value, "RETENTION_DAYS");
      const minimum = MIDGARD_RETENTION_WINDOW.retentionDays;
      if (days !== 0 && days < minimum) {
        throw new Error(
          `RETENTION_DAYS must be 0 or at least ${minimum.toString()} days for housekeeping.`,
        );
      }
      return days;
    }),
  ),
  WAIT_BETWEEN_RETENTION_SWEEPS: integerConfig(
    "WAIT_BETWEEN_RETENTION_SWEEPS",
    150_000,
  ),
});
