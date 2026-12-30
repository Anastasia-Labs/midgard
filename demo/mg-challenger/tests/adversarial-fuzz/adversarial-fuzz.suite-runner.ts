import { randomInt } from "node:crypto";

import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  type AdversarialFuzzEnvConfig,
  makeExtendedRng,
  readAdversarialFuzzConfig,
  summarizeTelemetry,
} from "./adversarial-fuzz.config.js";
import { buildAll49DirBMatrixScenarios } from "./adversarial-fuzz.dir-b-all.js";
import {
  type AdversarialFuzzHost,
  createAdversarialFuzzHost,
} from "./adversarial-fuzz.emulator-host.js";
import {
  buildFullSinglePartyMatrix,
  generateRandomizedScenario,
  KNOWN_ADVERSARIAL_FAMILY_TAGS,
  PINNED_REGRESSION_SEEDS,
} from "./adversarial-fuzz.registry.js";
import type {
  AdversarialScenario,
  CaseTelemetry,
} from "./adversarial-fuzz.types.js";

export const filterAdversarialScenarios = (
  filter: ReadonlySet<string> | null,
  scenarios: readonly AdversarialScenario[],
): readonly AdversarialScenario[] =>
  filter === null
    ? scenarios
    : scenarios.filter(
        (scenario) => filter.has(scenario.family) || filter.has(scenario.id),
      );

export const buildPinnedRegressionScenarios =
  (): readonly AdversarialScenario[] => {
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

export type AdversarialFuzzBatchCase = Readonly<{
  readonly name: string;
  readonly label: string;
  readonly timeoutMs: number;
  readonly scenarios: readonly AdversarialScenario[];
  readonly beforeRun?: () => void;
  readonly enableSoak?: boolean;
}>;

export const registerAdversarialFuzzSuite = (
  suiteName: string,
  buildCases: (
    config: AdversarialFuzzEnvConfig,
  ) => readonly AdversarialFuzzBatchCase[],
): void => {
  const config = readAdversarialFuzzConfig();
  const cases = buildCases(config);
  const familyTokens =
    config.familyFilter === null
      ? null
      : new Set(
          [...config.familyFilter].filter((token) =>
            KNOWN_ADVERSARIAL_FAMILY_TAGS.has(token),
          ),
        );
  const needsHost = cases.some(
    (entry) =>
      entry.scenarios.length > 0 ||
      (entry.enableSoak === true &&
        config.soakSeconds > 0 &&
        (familyTokens === null || familyTokens.size > 0)),
  );

  describe(suiteName, () => {
    let host: AdversarialFuzzHost | undefined;
    const telemetry: CaseTelemetry[] = [];

    beforeAll(async () => {
      if (!needsHost) return;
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
          const record = await host!.runScenario(scenario);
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

    for (const entry of cases) {
      it(entry.name, { timeout: entry.timeoutMs }, async () => {
        entry.beforeRun?.();
        if (entry.scenarios.length > 0) {
          await runBatch(entry.label, entry.scenarios);
        }
        if (
          entry.enableSoak === true &&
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
      });
    }
  });
};

export const buildRandomizedCorpusScenarios = (
  config: AdversarialFuzzEnvConfig,
): readonly AdversarialScenario[] => {
  const scenarios: AdversarialScenario[] = [
    ...filterAdversarialScenarios(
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
      scenarios.push(generateRandomizedScenario(caseSeed, index, familyTokens));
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
  return Object.freeze(scenarios);
};
