import { openPostgresFactStore } from "@al-ft/midgard-l1-follower";
import {
  forkCorpus,
  type ForkRunOptions,
  runForkScenario,
} from "@al-ft/midgard-l1-follower/testing";
import { afterAll, describe, expect, it } from "vitest";

import { postgresTestDatabases } from "../helpers/postgres-database.js";
import {
  availabilityReadsSimProjection,
  zeroAvailabilityReadStats,
} from "./availability-reads-sim.js";
import {
  committeeForkCorpus,
  committeeSimProjection,
  SIM_K,
  zeroStats,
} from "./queue-sim.js";

export const registerPostgresForkSimShard = (
  shardIndex: number,
  shardCount: number,
  prefix: string,
): void => {
  const databases = postgresTestDatabases(prefix);

  afterAll(async () => {
    await databases.dropAll();
  }, 120_000);

  const openPostgres: ForkRunOptions["open"] = async (optionsFor) => {
    const database = await databases.reuse();
    return openPostgresFactStore({
      ...optionsFor("postgres"),
      connection: { connectionString: database.url },
    });
  };

  // Interleave generic and committee-specific corpus scenarios round-robin so
  // every shard gets an even mix of light and heavy scenarios.
  const entries = [...forkCorpus(SIM_K), ...committeeForkCorpus()].filter(
    (_, index) => index % shardCount === shardIndex,
  );

  describe(`committee projections in the fork simulator (Postgres, shard ${shardIndex + 1}/${shardCount})`, () => {
    it.each(entries.map((entry) => [entry.name, entry.scenario] as const))(
      "corpus: %s",
      { timeout: 60_000 },
      async (_, scenario) => {
        const stats = zeroStats();
        const outcome = await runForkScenario(scenario, {
          open: openPostgres,
          k: SIM_K,
          projections: [
            committeeSimProjection(stats, { expectHealthy: true }),
            availabilityReadsSimProjection(zeroAvailabilityReadStats()),
          ],
        });
        expect(
          outcome.ok
            ? "ok"
            : `step ${outcome.step.toString()}: ${outcome.reason}`,
        ).toBe("ok");
        expect(stats.steps).toBe(outcome.stats.events);
      },
    );
  });
};
