import { randomInt } from "node:crypto";

import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  makeExtendedRng,
  readAdversarialFuzzConfig,
  summarizeTelemetry,
} from "./adversarial-fuzz.config.js";
import { buildDifferentialScenarios } from "./adversarial-fuzz.differential.js";
import {
  assertAll49RejectionReasonArmsCovered,
  buildAdversarialDirBAttackScenarios,
  buildAll49DirBMatrixScenarios,
} from "./adversarial-fuzz.dir-b-all.js";
import {
  type AdversarialFuzzHost,
  createAdversarialFuzzHost,
} from "./adversarial-fuzz.emulator-host.js";
import {
  buildCrashRestartScenarios,
  buildMultiBlockChainScenarios,
} from "./adversarial-fuzz.multiblock.js";
import {
  buildCompoundScenarios,
  buildHonestRandomScenario,
} from "./adversarial-fuzz.mutations-block.js";
import {
  ALL_SINGLE_PARTY_CATEGORIES,
  buildFullSinglePartyMatrix,
  generateRandomizedScenario,
  KNOWN_ADVERSARIAL_FAMILY_TAGS,
  PINNED_REGRESSION_SEEDS,
} from "./adversarial-fuzz.registry.js";
import { buildAdversarialScaleScenarios } from "./adversarial-fuzz.scale.js";
import type {
  AdversarialScenario,
  CaseTelemetry,
} from "./adversarial-fuzz.types.js";

const config = readAdversarialFuzzConfig();

const filterScenarios = (
  filter: ReadonlySet<string> | null,
  scenarios: readonly AdversarialScenario[],
): readonly AdversarialScenario[] =>
  filter === null
    ? scenarios
    : scenarios.filter(
        (scenario) => filter.has(scenario.family) || filter.has(scenario.id),
      );

const buildPinnedRegressionScenarios = (): readonly AdversarialScenario[] => {
  const resolved: AdversarialScenario[] = [];
  for (const pinned of PINNED_REGRESSION_SEEDS) {
    const id = `pinned-${pinned.family}-${pinned.seed.toString()}-${pinned.direction}`;
    if (pinned.direction === "B") {
      const dirBMatches = buildAll49DirBMatrixScenarios(pinned.seed).filter(
        (scenario) => scenario.expectedCategories.includes(pinned.family),
      );
      if (dirBMatches.length === 0) {
        throw new Error(
          `Pinned Dir-B regression ${id} matched no authoritative dir-b-all scenario`,
        );
      }
      for (const match of dirBMatches) {
        resolved.push({
          ...match,
          id,
          family: pinned.family,
          direction: "B",
        });
      }
    } else {
      const matrixMatches = buildFullSinglePartyMatrix(
        pinned.seed,
        new Set([pinned.family]),
      ).filter((scenario) => scenario.direction === pinned.direction);
      if (matrixMatches.length === 0) {
        throw new Error(
          `Pinned regression ${id} matched no matrix scenario for direction=${pinned.direction}`,
        );
      }
      for (const match of matrixMatches) {
        resolved.push({ ...match, id });
      }
    }
  }
  return Object.freeze(resolved);
};

const fullMatrix = buildFullSinglePartyMatrix(config.seed, null);
const matrix = filterScenarios(config.familyFilter, fullMatrix);

describe("cross-stack adversarial fuzzing (mg-challenger -> Plutarch V3 -> PV11 Emulator)", () => {
  let host: AdversarialFuzzHost;
  const telemetry: CaseTelemetry[] = [];

  beforeAll(async () => {
    host = await createAdversarialFuzzHost({ rootSeed: config.seed });
  }, 300_000);

  afterAll(async () => {
    if (telemetry.length > 0) {
      console.info(
        `[adversarial-fuzz summary] ${summarizeTelemetry(telemetry)}`,
      );
      const scaleRecords = telemetry.filter(
        (record) => record.scaleTag !== undefined,
      );
      if (scaleRecords.length > 0) {
        console.info(
          `[adversarial-fuzz scale-summary] ${summarizeTelemetry(scaleRecords)}`,
        );
      }
    }
    await host?.close();
  }, 60_000);

  const runBatch = async (
    label: string,
    scenarios: readonly AdversarialScenario[],
  ): Promise<void> => {
    const failures: string[] = [];
    for (const scenario of scenarios) {
      try {
        const record = await host.runScenario(scenario);
        if (scenario.expectHealthy || record.oracleValid === true) {
          expect(record.classifiedDecision).toBe("healthy");
          expect(record.proofTxCount).toBe(0);
        } else {
          expect(record.classifiedDecision).toBe("fault_detected");
          expect(record.proofTxCount).toBeGreaterThan(0);
          if (scenario.restartAfterTx !== undefined) {
            expect(record.restarted).toBe(true);
          }
        }
        telemetry.push(record);
      } catch (error) {
        failures.push(error instanceof Error ? error.message : String(error));
      }
    }
    if (failures.length > 0) {
      throw new Error(
        `${label}: ${failures.length.toString()}/${scenarios.length.toString()} scenario(s) failed:\n\n${failures.join("\n\n")}`,
      );
    }
  };

  it(
    "classifies randomized honest blocks as healthy with zero false positives",
    { timeout: 300_000 },
    async () => {
      const rng = makeExtendedRng(config.seed ^ 0x1111_2222);
      const allHonest = Array.from({ length: 3 }, () =>
        buildHonestRandomScenario(rng.int(0x7fff_ffff)),
      );
      const scenarios = filterScenarios(config.familyFilter, allHonest);
      if (scenarios.length === 0) return;
      await runBatch("honest", scenarios);
    },
  );

  it(
    "covers all 51 installed single-party fault families across Direction A, Direction B, and block faults",
    { timeout: 1_800_000 },
    async () => {
      if (config.familyFilter === null) {
        const allDirB = buildAll49DirBMatrixScenarios(
          config.seed ^ 0x6666_7777,
        );
        expect(allDirB).toHaveLength(51);
        const matrixCovered = new Set(
          matrix.map((scenario) => scenario.family),
        );
        expect(matrixCovered.size).toBe(ALL_SINGLE_PARTY_CATEGORIES.length);
        const combinedCovered = new Set<string>([
          ...matrixCovered,
          ...allDirB.flatMap((scenario) => scenario.expectedCategories),
        ]);
        for (const category of ALL_SINGLE_PARTY_CATEGORIES) {
          expect(combinedCovered.has(category)).toBe(true);
        }
      }
      if (matrix.length === 0) return;
      await runBatch("51-family matrix", matrix);
    },
  );

  it(
    "proves unconstrained differential oracle mutations (CBOR, semantic, block, and benign)",
    { timeout: 1_200_000 },
    async () => {
      const scenarios = filterScenarios(
        config.familyFilter,
        buildDifferentialScenarios(config.seed ^ 0x2222_3333, 16),
      );
      if (scenarios.length === 0) return;
      await runBatch("differential oracle", scenarios);
    },
  );

  it(
    "proves adversarial-scale blocks (Tier-2/Tier-3 15-28 KB fields, 100+ assets, 140-node scripts, deep MPF)",
    { timeout: 1_800_000 },
    async () => {
      const scenarios = filterScenarios(
        config.familyFilter,
        buildAdversarialScaleScenarios(config.seed ^ 0x4444_5555),
      );
      if (scenarios.length === 0) return;
      await runBatch("adversarial scale", scenarios);
    },
  );

  it(
    "covers all 49 RejectionReason variants, both multi-owner Dir-B routes, and all-vs-all Direction B attacks",
    { timeout: 1_800_000 },
    async () => {
      assertAll49RejectionReasonArmsCovered();
      const allDirB = buildAll49DirBMatrixScenarios(config.seed ^ 0x6666_7777);
      const attacks = buildAdversarialDirBAttackScenarios(
        config.seed ^ 0x7777_8888,
        16,
      );
      const scenarios = filterScenarios(config.familyFilter, [
        ...allDirB,
        ...attacks,
      ]);
      if (scenarios.length === 0) return;
      await runBatch("dir-b all-vs-all", scenarios);
    },
  );

  it(
    "proves multi-block chains with live cross-block replay, non-tail peeling, and mid-proof crash/restarts",
    { timeout: 1_200_000 },
    async () => {
      const scenarios = filterScenarios(config.familyFilter, [
        ...buildMultiBlockChainScenarios(config.seed ^ 0x8888_9999),
        ...buildCrashRestartScenarios(config.seed ^ 0x9999_aaaa),
      ]);
      if (scenarios.length === 0) return;
      await runBatch("multi-block & restart", scenarios);
    },
  );

  it(
    "proves compound multi-fault Direction A blocks",
    { timeout: 600_000 },
    async () => {
      const compounds = filterScenarios(
        config.familyFilter,
        buildCompoundScenarios(config.seed ^ 0x3333_4444),
      );
      if (compounds.length === 0) return;
      await runBatch("compound", compounds);
    },
  );

  it(
    "proves seeded randomized adversarial fuzz corpus and pinned regressions",
    {
      timeout:
        config.soakSeconds > 0 ? (config.soakSeconds + 600) * 1_000 : 1_800_000,
    },
    async () => {
      const scenarios: AdversarialScenario[] = [
        ...filterScenarios(
          config.familyFilter,
          buildPinnedRegressionScenarios(),
        ),
      ];
      const familyTokens =
        config.familyFilter === null
          ? null
          : new Set(
              [...config.familyFilter].filter((token) =>
                KNOWN_ADVERSARIAL_FAMILY_TAGS.has(token),
              ),
            );
      const idTokens =
        config.familyFilter === null
          ? null
          : new Set(
              [...config.familyFilter].filter(
                (token) => !KNOWN_ADVERSARIAL_FAMILY_TAGS.has(token),
              ),
            );
      const rng = makeExtendedRng(config.seed ^ 0x5555_6666);
      const randomSeeds = Array.from({ length: config.randomCases }, () =>
        rng.int(0x7fff_ffff),
      );
      if (familyTokens === null || familyTokens.size > 0) {
        for (const [index, caseSeed] of randomSeeds.entries()) {
          scenarios.push(
            generateRandomizedScenario(caseSeed, index, familyTokens),
          );
        }
      }
      if (idTokens !== null && idTokens.size > 0) {
        for (const [index, caseSeed] of randomSeeds.entries()) {
          const candidate = generateRandomizedScenario(caseSeed, index, null);
          if (idTokens.has(candidate.id)) {
            scenarios.push(candidate);
          }
        }
      }
      if (scenarios.length > 0) {
        await runBatch("pinned & randomized corpus", scenarios);
      }

      if (
        config.soakSeconds > 0 &&
        (familyTokens === null || familyTokens.size > 0)
      ) {
        const deadlineMs = Date.now() + config.soakSeconds * 1_000;
        let soakIndex = config.randomCases;
        while (Date.now() < deadlineMs) {
          const caseSeed = randomInt(2 ** 31);
          await runBatch("time-boxed soak", [
            generateRandomizedScenario(caseSeed, soakIndex, familyTokens),
          ]);
          soakIndex += 1;
        }
      }
    },
  );
});
