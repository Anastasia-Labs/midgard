import { randomInt } from "node:crypto";

import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  makeExtendedRng,
  readAdversarialFuzzConfig,
  summarizeTelemetry,
} from "./adversarial-fuzz.config.js";
import {
  type AdversarialFuzzHost,
  createAdversarialFuzzHost,
} from "./adversarial-fuzz.emulator-host.js";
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
import type { CaseTelemetry } from "./adversarial-fuzz.types.js";

const config = readAdversarialFuzzConfig();
const matrix = buildFullSinglePartyMatrix(config.seed, config.familyFilter);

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
    }
    await host?.close();
  }, 60_000);

  it(
    "classifies randomized honest blocks as healthy with zero false positives",
    { timeout: 300_000 },
    async () => {
      if (config.familyFilter !== null && !config.familyFilter.has("honest")) {
        return;
      }
      const rng = makeExtendedRng(config.seed ^ 0x1111_2222);
      const honestCount = 3;
      for (let index = 0; index < honestCount; index += 1) {
        const scenario = buildHonestRandomScenario(rng.int(0x7fff_ffff));
        const record = await host.runScenario(scenario);
        expect(record.classifiedDecision).toBe("healthy");
        expect(record.proofTxCount).toBe(0);
        telemetry.push(record);
      }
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
      const failures: string[] = [];
      for (const scenario of matrix) {
        try {
          const record = await host.runScenario(scenario);
          expect(record.classifiedDecision).toBe("fault_detected");
          expect(record.proofTxCount).toBeGreaterThan(0);
          telemetry.push(record);
        } catch (error) {
          failures.push(error instanceof Error ? error.message : String(error));
        }
      }
      if (failures.length > 0) {
        throw new Error(
          `${failures.length.toString()}/${matrix.length.toString()} matrix scenarios failed:\n\n${failures.join("\n\n")}`,
        );
      }
    },
  );

  it(
    "proves compound multi-fault, earlier-phase masking, and out-of-domain Direction B blocks",
    { timeout: 600_000 },
    async () => {
      if (
        config.familyFilter !== null &&
        !config.familyFilter.has("compound")
      ) {
        return;
      }
      const compounds = buildCompoundScenarios(config.seed ^ 0x3333_4444);
      for (const scenario of compounds) {
        const record = await host.runScenario(scenario);
        expect(record.classifiedDecision).toBe("fault_detected");
        expect(record.proofTxCount).toBeGreaterThan(0);
        telemetry.push(record);
      }
    },
  );

  it(
    "proves seeded randomized adversarial fuzz corpus and pinned regressions",
    {
      timeout:
        config.soakSeconds > 0 ? (config.soakSeconds + 600) * 1_000 : 1_800_000,
    },
    async () => {
      const failures: string[] = [];
      const runOne = async (
        scenario: ReturnType<typeof generateRandomizedScenario>,
      ): Promise<void> => {
        try {
          const record = await host.runScenario(scenario);
          if (scenario.expectHealthy) {
            expect(record.classifiedDecision).toBe("healthy");
          } else {
            expect(record.classifiedDecision).toBe("fault_detected");
            expect(record.proofTxCount).toBeGreaterThan(0);
          }
          telemetry.push(record);
        } catch (error) {
          failures.push(error instanceof Error ? error.message : String(error));
        }
      };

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
          await runOne({
            ...scenario,
            id: `pinned-${pinned.family}-${pinned.seed.toString()}-${scenario.direction}`,
          });
        }
      }

      const rng = makeExtendedRng(config.seed ^ 0x5555_6666);
      for (let index = 0; index < config.randomCases; index += 1) {
        const caseSeed = rng.int(0x7fff_ffff);
        await runOne(
          generateRandomizedScenario(caseSeed, index, config.familyFilter),
        );
      }

      if (config.soakSeconds > 0) {
        const deadlineMs = Date.now() + config.soakSeconds * 1_000;
        let soakIndex = config.randomCases;
        while (Date.now() < deadlineMs) {
          const caseSeed = randomInt(2 ** 31);
          await runOne(
            generateRandomizedScenario(
              caseSeed,
              soakIndex,
              config.familyFilter,
            ),
          );
          soakIndex += 1;
        }
      }

      if (failures.length > 0) {
        throw new Error(
          `${failures.length.toString()} fuzz/regression scenario(s) failed:\n\n${failures.join("\n\n")}`,
        );
      }
    },
  );
});
