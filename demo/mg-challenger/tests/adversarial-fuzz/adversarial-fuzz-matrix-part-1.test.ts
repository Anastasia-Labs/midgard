import { expect } from "vitest";

import { buildAll49DirBMatrixScenarios } from "./adversarial-fuzz.dir-b-all.js";
import {
  ALL_SINGLE_PARTY_CATEGORIES,
  buildFullSinglePartyMatrix,
} from "./adversarial-fuzz.registry.js";
import {
  filterAdversarialScenarios,
  registerAdversarialFuzzSuite,
} from "./adversarial-fuzz.suite-runner.js";

registerAdversarialFuzzSuite(
  "cross-stack adversarial fuzzing: 51-family matrix part 1 (mg-challenger -> Plutarch V3 -> PV11 Emulator)",
  (config) => {
    const fullMatrix = buildFullSinglePartyMatrix(config.seed, null);
    const part1 = filterAdversarialScenarios(
      config.familyFilter,
      fullMatrix.filter((_, index) => index % 3 === 0),
    );
    return [
      {
        name: "covers part 1 of the 51 installed single-party fault families across Direction A, Direction B, and block faults",
        label: "51-family matrix part 1",
        timeoutMs: 1_200_000,
        scenarios: part1,
        beforeRun: () => {
          if (config.familyFilter !== null) return;
          const allDirB = buildAll49DirBMatrixScenarios(
            config.seed ^ 0x6666_7777,
          );
          expect(allDirB).toHaveLength(51);
          const matrixCovered = new Set(
            fullMatrix.map((scenario) => scenario.family),
          );
          expect(matrixCovered.size).toBe(ALL_SINGLE_PARTY_CATEGORIES.length);
          const combinedCovered = new Set<string>([
            ...matrixCovered,
            ...allDirB.flatMap((scenario) => scenario.expectedCategories),
          ]);
          for (const category of ALL_SINGLE_PARTY_CATEGORIES) {
            expect(combinedCovered.has(category)).toBe(true);
          }
        },
      },
    ];
  },
);
