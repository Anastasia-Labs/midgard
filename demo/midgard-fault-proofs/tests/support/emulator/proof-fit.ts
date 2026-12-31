import { inspect } from "node:util";

import { expect } from "vitest";

import {
  captureEmulatorSubmission,
  type CompleteSignedTransactionMeasurement,
} from "./measurement.js";

/**
 * Proof-fit thresholds (`docs/spec/protocol-decisions.md#margin-thresholds`), shared by every emulator suite that
 * measures a complete correction path.
 *
 * 1. Byte fit: `l1ByteMargin` is computed against the real
 *    `PROTOCOL_PARAMETERS_DEFAULT.maxTxSize` (16,384), not the emulator's
 *    relaxed 65,536 ceiling, so a non-negative margin is exactly the
 *    byte-fit check.
 * 2. Execution fit: memory and CPU are at or below the deployment's measured
 *    limits with at least a 20% reserve. A path that fits the raw limit but
 *    not the reserve is a FAILING result, not a smaller margin.
 */
export const EXECUTION_RESERVE_FRACTION = 20n;

export const expectProofFit = ({
  stage,
  measurement,
  maxTxExMem,
  maxTxExSteps,
}: {
  readonly stage: string;
  readonly measurement: CompleteSignedTransactionMeasurement;
  readonly maxTxExMem: bigint;
  readonly maxTxExSteps: bigint;
}): void => {
  // Byte fit against the real L1 envelope.
  expect(
    measurement.l1ByteMargin,
    `${stage} exceeds the 16,384-byte L1 envelope`,
  ).toBeGreaterThanOrEqual(0);
  // Execution fit with a 20% reserve.
  const memoryCeiling =
    (maxTxExMem * (100n - EXECUTION_RESERVE_FRACTION)) / 100n;
  const stepCeiling =
    (maxTxExSteps * (100n - EXECUTION_RESERVE_FRACTION)) / 100n;
  expect(
    measurement.executionMemory <= memoryCeiling,
    `${stage} execution memory ${measurement.executionMemory.toString()} exceeds the 20%-reserve ceiling ${memoryCeiling.toString()}`,
  ).toBe(true);
  expect(
    measurement.executionSteps <= stepCeiling,
    `${stage} execution steps ${measurement.executionSteps.toString()} exceeds the 20%-reserve ceiling ${stepCeiling.toString()}`,
  ).toBe(true);
};

export const checkStepFit = (
  measurement: CompleteSignedTransactionMeasurement,
) => {
  expect(measurement.completeSignedBytes).toBeLessThanOrEqual(16_384);
  expect(measurement.executionMemory).toBeLessThanOrEqual(13_200_000n);
  expect(measurement.executionSteps).toBeLessThanOrEqual(8_000_000_000n);
};

/** A `record` that submits `operation` on `emulator`, names it by `label` in
 * any failure, and checks every submitted measurement for proof fit. */
export const proofFitRecorder =
  (emulator: Parameters<typeof captureEmulatorSubmission>[0]) =>
  async <T>(label: string, operation: () => Promise<T>): Promise<T> => {
    const capture = await captureEmulatorSubmission(emulator, async () => {
      try {
        return await operation();
      } catch (cause) {
        throw new Error(`${label}: ${inspect(cause, { depth: 10 })}`);
      }
    });
    for (const measurement of capture.measurements) {
      expectProofFit({
        stage: label,
        measurement,
        maxTxExMem: emulator.protocolParameters.maxTxExMem,
        maxTxExSteps: emulator.protocolParameters.maxTxExSteps,
      });
    }
    return capture.result;
  };

/**
 * Debug-only proof-fit dump, gated on `MIDGARD_PRINT_PROOF_FIT=1`. `headline`
 * is the caller's own label text, so each suite prints exactly the line it
 * printed before; `extra` is merged into the same object the stage map
 * produces, and `includeReferenceInputs` adds the reference-input count the
 * published-chunk carriage suite reports.
 */
export const printProofFit = ({
  headline,
  stages,
  extra,
  includeReferenceInputs = false,
}: {
  readonly headline: string;
  readonly stages: Record<string, CompleteSignedTransactionMeasurement>;
  readonly extra?: Record<string, unknown>;
  readonly includeReferenceInputs?: boolean;
}): void => {
  if (process.env["MIDGARD_PRINT_PROOF_FIT"] !== "1") {
    return;
  }
  const stageEntries = Object.fromEntries(
    Object.entries(stages).map(([stage, measurement]) => [
      stage,
      {
        bytes: measurement.completeSignedBytes,
        l1ByteMargin: measurement.l1ByteMargin,
        memory: measurement.executionMemory.toString(),
        steps: measurement.executionSteps.toString(),
        ...(includeReferenceInputs
          ? { referenceInputs: measurement.referenceInputCount }
          : {}),
      },
    ]),
  );
  console.log(
    `${headline}: ${JSON.stringify(
      extra === undefined ? stageEntries : { ...stageEntries, ...extra },
      null,
      2,
    )}`,
  );
};
