import { afterAll, beforeAll, describe, expect, it } from "vitest";

import {
  readAdversarialFuzzConfig,
  summarizeTelemetry,
} from "./adversarial-fuzz.config.js";
import { buildValidationTraceDisputeScenarios } from "./adversarial-fuzz.dispute.js";
import {
  type AdversarialFuzzHost,
  createAdversarialFuzzHost,
} from "./adversarial-fuzz.emulator-host.js";
import type { CaseTelemetry } from "./adversarial-fuzz.types.js";

const config = readAdversarialFuzzConfig();
const allScenarios = buildValidationTraceDisputeScenarios(config.seed);
const scenarios =
  config.familyFilter === null
    ? allScenarios
    : allScenarios.filter(
        (scenario) =>
          config.familyFilter!.has(scenario.family) ||
          config.familyFilter!.has(scenario.id) ||
          config.familyFilter!.has("validationTraceDispute"),
      );

describe("cross-stack adversarial fuzzing: Phase-9 Plutus CEK validationTraceDispute (00000006)", () => {
  let host: AdversarialFuzzHost | undefined;
  const telemetry: CaseTelemetry[] = [];

  beforeAll(async () => {
    if (scenarios.length === 0) return;
    host = await createAdversarialFuzzHost({ rootSeed: config.seed });
  }, 300_000);

  afterAll(async () => {
    if (telemetry.length > 0) {
      console.info(
        `[adversarial-fuzz-dispute summary] ${summarizeTelemetry(telemetry)}`,
      );
    }
    await host?.close();
  }, 60_000);

  if (scenarios.length === 0) {
    it("skips when MIDGARD_ADVERSARIAL_FUZZ_FAMILIES excludes validationTraceDispute scenarios", () => {
      expect(scenarios).toHaveLength(0);
    });
  } else {
    for (const scenario of scenarios) {
      it(scenario.label, { timeout: 1_200_000 }, async () => {
        const record = await host!.runScenario(scenario);
        if (scenario.expectHealthy) {
          expect(record.classifiedDecision).toBe("healthy");
          expect(record.proofTxCount).toBe(0);
        } else {
          expect(record.classifiedDecision).toBe("fault_detected");
          expect(record.classifiedCategory).toBe("validationTraceDispute");
          expect(record.proofTxCount).toBeGreaterThan(0);
          if (scenario.restartAfterTx !== undefined) {
            expect(record.restarted).toBe(true);
          }
        }
        telemetry.push(record);
      });
    }
  }
});
