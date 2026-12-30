import { afterAll, describe, expect, it } from "vitest";

import { openPostgresFactStore } from "../src/index.js";
import { testDatabases } from "./support/postgres.js";
import { runProperty } from "./support/property.js";

const databases = testDatabases();

afterAll(async () => {
  await databases.dropAll();
});

describe("fact-store property test with interleaved pruning (Postgres adapter)", () => {
  it("matches a fresh replay inside the retained window and keeps INV1-INV6", async () => {
    const database = await databases.reuse();
    const outcome = await runProperty({
      open: async (optionsFor) =>
        openPostgresFactStore({
          ...optionsFor("postgres"),
          connection: { connectionString: database.url },
        }),
      seed: 0x5eed_0006,
      ops: 3_000,
      k: 8,
      pruneEvery: 3,
      pruneBudget: 7,
      rollbackProbability: 0.15,
    });
    console.info("postgres prune property", JSON.stringify(outcome));
    expect(outcome).toMatchObject({ ok: true });
  });
});
