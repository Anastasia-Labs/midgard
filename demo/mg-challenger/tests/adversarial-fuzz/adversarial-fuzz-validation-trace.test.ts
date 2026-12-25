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
const scenarios = buildValidationTraceDisputeScenarios(config.seed);

describe("cross-stack adversarial fuzzing: Phase-9 Plutus CEK validationTraceDispute (00000006)", () => {
  let host: AdversarialFuzzHost;
  const telemetry: CaseTelemetry[] = [];

  beforeAll(async () => {
    host = await createAdversarialFuzzHost();
  }, 300_000);

  afterAll(async () => {
    if (telemetry.length > 0) {
      console.info(
        `[adversarial-fuzz-dispute summary] ${summarizeTelemetry(telemetry)}`,
      );
    }
    await host?.close();
  }, 60_000);

  for (const scenario of scenarios) {
    it(scenario.label, { timeout: 1_200_000 }, async () => {
      const record = await host.runScenario(scenario);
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
});
