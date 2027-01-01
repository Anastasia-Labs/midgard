/**
 * In-order landed-block processing under the fork simulator: long and
 * merge-heavy offline runs (prune on). Companion to
 * `landed-blocks-fork-sim.test.ts` and `landed-blocks-fork-sim-random.test.ts`.
 */
import { type ForkScenario } from "@al-ft/midgard-l1-follower/testing";
import { Effect } from "effect";
import { afterAll, beforeAll, describe, it } from "vitest";

import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
import {
  openPooledPostgres,
  testDatabases,
} from "./helpers/l1-events-store.js";
import { zeroLandedSimStats } from "./helpers/landed-blocks-sim.ports.js";
import {
  expectLandedSimCoverage,
  inLandedSimNode,
  runLandedBlocksScenario,
  SIM_K,
} from "./helpers/landed-blocks-sim.runner.js";
import {
  createSimUniverse,
  type SimUniverse,
} from "./helpers/landed-blocks-sim.universe.js";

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

/** Long enough for blocks to land, merge, be rolled back and reland. */
const LONG: ForkScenario = {
  seed: 0x0b3,
  episodes: Array.from({ length: 10 }, (_, index) => ({
    shape: (
      ["reland", "never_reland", "changed_valid_to", "new_fork_only"] as const
    )[index % 4]!,
    depth: 1 + (index % SIM_K),
    extra: 1 + (index % 2),
    landAt: index,
    variant: index,
    lead: 3,
    prune: index % 2 === 1,
  })),
};

const LONG_COVERAGE_FIELDS = [
  "comparedChecks",
  "prunedChecks",
  "appends",
  "merges",
  "folds",
  "relandedAppends",
  "relands",
  "unfolds",
  "offlineChecks",
  "coalescedMerges",
  "firstRunsPastGenesis",
  "heldPastMerge",
] as const;

describe.each([["postgres", openPostgres]] as const)(
  "landed-block processing under the fork simulator (%s) — long runs",
  (name, open) => {
    it("equals a fresh derivation from the canonical chain over long and offline merge-heavy runs (prune on)", async () => {
      const stats = zeroLandedSimStats();
      const prunes = await inLandedSimNode((runtime) =>
        Effect.gen(function* () {
          let total = 0;
          total += yield* runLandedBlocksScenario(
            runtime,
            universe,
            LONG,
            open,
            stats,
            `${name}:long`,
          );
          // The root moves often: the node comes up past several merges,
          // and a late payload stays missing past its block's merge.
          total += yield* runLandedBlocksScenario(
            runtime,
            universe,
            { ...LONG, seed: 0x0b4 },
            open,
            stats,
            `${name}:long-down`,
            { offlineFor: 40, lateFor: 24, mergeHeavy: true },
          );
          return total;
        }),
      );
      expectLandedSimCoverage(
        "landed-blocks fork-sim (long)",
        stats,
        prunes,
        LONG_COVERAGE_FIELDS,
      );
    }, 1_800_000);
  },
);
