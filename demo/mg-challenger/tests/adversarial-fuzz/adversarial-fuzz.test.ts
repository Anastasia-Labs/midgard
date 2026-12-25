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
  PINNED_REGRESSION_SEEDS,
} from "./adversarial-fuzz.registry.js";
import { buildAdversarialScaleScenarios } from "./adversarial-fuzz.scale.js";
import type {
  AdversarialScenario,
  CaseTelemetry,
} from "./adversarial-fuzz.types.js";

const config = readAdversarialFuzzConfig();
const matrix = buildFullSinglePartyMatrix(config.seed, config.familyFilter);

const matchesFilter = (
  filter: ReadonlySet<string> | null,
  tag: string,
): boolean => filter === null || filter.has(tag);

describe("cross-stack adversarial fuzzing (mg-challenger -> Plutarch V3 -> PV11 Emulator)", () => {
  let host: AdversarialFuzzHost;
  const telemetry: CaseTelemetry[] = [];

  beforeAll(async () => {
    host = await createAdversarialFuzzHost();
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
      if (!matchesFilter(config.familyFilter, "honest")) return;
      const rng = makeExtendedRng(config.seed ^ 0x1111_2222);
      const scenarios = Array.from({ length: 3 }, () =>
        buildHonestRandomScenario(rng.int(0x7fff_ffff)),
      );
      await runBatch("honest", scenarios);
    },
  );

  it(
    "covers all 51 installed single-party fault families across Direction A, Direction B, and block faults",
    { timeout: 1_800_000 },
    async () => {
      if (config.familyFilter === null) {
        const covered = new Set(matrix.map((scenario) => scenario.family));
        expect(covered.size).toBe(ALL_SINGLE_PARTY_CATEGORIES.length);
      }
      await runBatch("51-family matrix", matrix);
    },
  );

  it(
    "proves unconstrained differential oracle mutations (CBOR, semantic, block, and benign)",
    { timeout: 1_200_000 },
    async () => {
      if (!matchesFilter(config.familyFilter, "differential")) return;
      const scenarios = buildDifferentialScenarios(
        config.seed ^ 0x2222_3333,
        16,
      );
      await runBatch("differential oracle", scenarios);
    },
  );

  it(
    "proves adversarial-scale blocks (Tier-2/Tier-3 15-28 KB fields, 100+ assets, 140-node scripts, deep MPF)",
    { timeout: 1_800_000 },
    async () => {
      if (!matchesFilter(config.familyFilter, "scale")) return;
      const scenarios = buildAdversarialScaleScenarios(
        config.seed ^ 0x4444_5555,
      );
      await runBatch("adversarial scale", scenarios);
    },
  );

  it(
    "covers all 49 RejectionReason variants and all-vs-all Direction B attacks (masking, spoofing, CBOR bait)",
    { timeout: 1_800_000 },
    async () => {
      if (!matchesFilter(config.familyFilter, "dir_b_all")) return;
      assertAll49RejectionReasonArmsCovered();
      const all49 = buildAll49DirBMatrixScenarios(config.seed ^ 0x6666_7777);
      const attacks = buildAdversarialDirBAttackScenarios(
        config.seed ^ 0x7777_8888,
        16,
      );
      await runBatch("dir-b all-vs-all", [...all49, ...attacks]);
    },
  );

  it(
    "proves multi-block chains with live cross-block replay, non-tail peeling, and mid-proof crash/restarts",
    { timeout: 1_200_000 },
    async () => {
      const scenarios: AdversarialScenario[] = [];
      if (matchesFilter(config.familyFilter, "multi_block")) {
        scenarios.push(
          ...buildMultiBlockChainScenarios(config.seed ^ 0x8888_9999),
        );
      }
      if (matchesFilter(config.familyFilter, "restart")) {
        scenarios.push(
          ...buildCrashRestartScenarios(config.seed ^ 0x9999_aaaa),
        );
      }
      if (scenarios.length === 0) return;
      await runBatch("multi-block & restart", scenarios);
    },
  );

  it(
    "proves compound multi-fault, earlier-phase masking, and out-of-domain Direction B blocks",
    { timeout: 600_000 },
    async () => {
      if (!matchesFilter(config.familyFilter, "compound")) return;
      const compounds = buildCompoundScenarios(config.seed ^ 0x3333_4444);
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
      const scenarios: AdversarialScenario[] = [];
      for (const pinned of PINNED_REGRESSION_SEEDS) {
        if (
          config.familyFilter !== null &&
          !config.familyFilter.has(pinned.family)
        ) {
          continue;
        }
        const pinnedFilter = new Set<string>([pinned.family]);
        for (const scenario of buildFullSinglePartyMatrix(
          pinned.seed,
          pinnedFilter,
        )) {
          scenarios.push({
            ...scenario,
            id: `pinned-${pinned.family}-${pinned.seed.toString()}-${scenario.direction}`,
          });
        }
      }
      const rng = makeExtendedRng(config.seed ^ 0x5555_6666);
      for (let index = 0; index < config.randomCases; index += 1) {
        const caseSeed = rng.int(0x7fff_ffff);
        scenarios.push(
          generateRandomizedScenario(caseSeed, index, config.familyFilter),
        );
      }
      await runBatch("pinned & randomized corpus", scenarios);

      if (config.soakSeconds > 0) {
        const deadlineMs = Date.now() + config.soakSeconds * 1_000;
        let soakIndex = config.randomCases;
        while (Date.now() < deadlineMs) {
          const caseSeed = randomInt(2 ** 31);
          await runBatch("time-boxed soak", [
            generateRandomizedScenario(
              caseSeed,
              soakIndex,
              config.familyFilter,
            ),
          ]);
          soakIndex += 1;
        }
      }
    },
  );
});
