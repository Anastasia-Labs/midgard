import { describe, expect, it } from "vitest";

import { openSqliteFactStore } from "../src/index.js";
import { runProperty } from "./support/property.js";

describe("fact-store property test with interleaved pruning (SQLite adapter)", () => {
  it("matches a fresh replay inside the retained window and keeps INV1-INV6", async () => {
    const outcome = await runProperty({
      open: async (optionsFor) =>
        openSqliteFactStore({ ...optionsFor("sqlite"), path: ":memory:" }),
      seed: 0x5eed_0005,
      ops: 3_000,
      k: 8,
      pruneEvery: 3,
      pruneBudget: 7,
      rollbackProbability: 0.15,
    });
    console.info("sqlite prune property", JSON.stringify(outcome));
    expect(outcome).toMatchObject({ ok: true });
  });
});
