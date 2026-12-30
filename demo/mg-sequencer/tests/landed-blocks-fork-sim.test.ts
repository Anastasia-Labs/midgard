/**
 * In-order landed-block processing under the fork simulator: fork corpus
 * scenarios (prune on). Companion suites run the long/merge-heavy runs
 * (`landed-blocks-fork-sim-long.test.ts`) and fast-check random runs
 * (`landed-blocks-fork-sim-random.test.ts`) in parallel.
 */
import { forkCorpus } from "@al-ft/midgard-l1-follower/testing";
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

const CORPUS_COVERAGE_FIELDS = [
  "comparedChecks",
  "prunedChecks",
  "appends",
  "merges",
  "tailRemovals",
  "folds",
  "badBlocks",
  "invalidHeld",
  "awaitingDaHeld",
  "transientHeld",
  "rebases",
  "restoredRoots",
  "crashResumes",
  "ownerRestarts",
  "deferredRebases",
  "relandedAppends",
  "relands",
  "unfolds",
  "retainedFolds",
  "prunedFolds",
  "rollbacksRemovingProcessed",
  "correctionsAdmitted",
  "correctionRollbacks",
  "correctionsReadmitted",
  "beyondKRefused",
  "terminalRemovals",
  "admitted",
  "directRejections",
  "dependentRejections",
  "rejectionsOnRollback",
  "latentHoleClosed",
  "foreignIncluded",
  "ownCommits",
  "ownAppends",
  "liveRebases",
  "ownProcessed",
  "ownApplied",
  "ownResolutions",
  "ownOnRemovedBase",
  "ownRevivals",
  "ownRolledBack",
  "ownRelanded",
  "ownStatusChecks",
  "ownPrunedFolds",
  "revivalUnrejected",
  "offlineChecks",
  "firstRunsPastGenesis",
] as const;

describe.each([["postgres", openPostgres]] as const)(
  "landed-block processing under the fork simulator (%s) — corpus",
  (name, open) => {
    it("equals a fresh derivation from the canonical chain over the fork corpus (prune on)", async () => {
      const stats = zeroLandedSimStats();
      const prunes = await inLandedSimNode((runtime) =>
        Effect.gen(function* () {
          let total = 0;
          let index = 0;
          for (const { scenario } of forkCorpus(SIM_K))
            total += yield* runLandedBlocksScenario(
              runtime,
              universe,
              scenario,
              open,
              stats,
              `${name}:corpus:${index++}`,
            );
          return total;
        }),
      );
      expectLandedSimCoverage(
        "landed-blocks fork-sim (corpus)",
        stats,
        prunes,
        CORPUS_COVERAGE_FIELDS,
      );
    }, 1_800_000);
  },
);
