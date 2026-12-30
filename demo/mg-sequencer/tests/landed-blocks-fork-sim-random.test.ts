/**
 * In-order landed-block processing under the fork simulator: fast-check random
 * scenarios (prune on). Companion to `landed-blocks-fork-sim.test.ts` and
 * `landed-blocks-fork-sim-long.test.ts`.
 */
import { forkScenarioArbitrary } from "@al-ft/midgard-l1-follower/testing";
import { Effect, Runtime } from "effect";
import fc from "fast-check";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
import {
  openPooledPostgres,
  testDatabases,
} from "./helpers/l1-events-store.js";
import { zeroLandedSimStats } from "./helpers/landed-blocks-sim.ports.js";
import {
  inLandedSimNode,
  runLandedBlocksScenario,
  SIM_K,
} from "./helpers/landed-blocks-sim.runner.js";
import {
  createSimUniverse,
  type SimUniverse,
} from "./helpers/landed-blocks-sim.universe.js";

const RUNS = Number(process.env.LANDED_BLOCKS_FORK_SIM_RUNS ?? "6");
const databases = testDatabases();
const openPostgres = openPooledPostgres(databases);
let universe: SimUniverse;

beforeAll(async () => {
  await prepareEventFlatDigest();
  universe = await createSimUniverse();
}, 600_000);

afterAll(async () => {
  await databases.dropAll();
});

describe.each([["postgres", openPostgres]] as const)(
  "landed-block processing under the fork simulator (%s) — random",
  (name, open) => {
    it(`equals a fresh derivation for ${RUNS} random scenarios (fast-check, prune on)`, async () => {
      const stats = zeroLandedSimStats();
      let index = 0;
      await inLandedSimNode((runtime) =>
        Effect.promise(() =>
          fc.assert(
            fc.asyncProperty(forkScenarioArbitrary(SIM_K), (scenario) =>
              Runtime.runPromise(runtime)(
                runLandedBlocksScenario(
                  runtime,
                  universe,
                  scenario,
                  open,
                  stats,
                  `${name}:fc:${index++}`,
                ),
              ).then(() => undefined),
            ),
            { numRuns: RUNS, seed: 0x0b3_0001 },
          ),
        ),
      );
      console.info("landed-blocks fork-sim (random)", JSON.stringify(stats));
      expect(stats.comparedChecks).toBeGreaterThan(0);
    }, 1_800_000);
  },
);
