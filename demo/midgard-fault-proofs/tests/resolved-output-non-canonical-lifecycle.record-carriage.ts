import { expect } from "vitest";

import type { CompleteSignedTransactionMeasurement } from "./support/emulator/measurement.js";
import { createLifecycleCoverageRecorder } from "./support/lifecycle-coverage.js";

/** The envelope suite's seams; the datum suite's are {@link DATUM_SEAMS}. */

export const AUTHENTICATION_SEAMS = [
  "tx_membership",
  "prior_root",
  "pre_state_header",
  "pre_state_event",
  "pre_state_step",
  "prior_output_descriptor",
  "prior_output_membership",
  "field_certificate",
  "forced_leaf_reason_coordinate",
  "forced_leaf_header",
  "forced_leaf_root",
  "forced_leaf_direction",
  "output_chunk",
  "scan_checkpoint",
  "wrong_successor",
  "finishable_advance",
  "premature_finalize",
] as const;

export const DATUM_SEAMS = [
  "datum_chunk",
  "datum_checkpoint",
  "datum_stack",
] as const;

/** The envelope suite's cancels; the datum suite cancels `step-04-datum`. */

export const CANCELLABLE_STEPS = [
  "step-01",
  "step-01-pre-state",
  "step-02",
  "step-03",
  "step-04",
  "step-05",
] as const;

export const coverage = createLifecycleCoverageRecorder();

export const record = (
  name: string,
  measurement: CompleteSignedTransactionMeasurement,
  { runsScripts = true } = {},
) => {
  if (!runsScripts) return;
  expect(measurement.executionMemory, name).toBeGreaterThan(0n);
  expect(measurement.executionSteps, name).toBeGreaterThan(0n);
};

/** Step 02 submits its carriage chunks and certificate before the step itself. */
export const recordCarriage = (
  prefix: string,
  captured: {
    readonly measurements: readonly CompleteSignedTransactionMeasurement[];
  },
) => {
  const auxiliary = captured.measurements.slice(0, -1);
  expect(auxiliary.length).toBeGreaterThanOrEqual(2);
  auxiliary.forEach((measurement, index) => {
    const last = index === auxiliary.length - 1;
    // Chunk publications carry bytes only; the certificate runs its mint.
    record(
      last
        ? `${prefix}-carriage-certificate`
        : `${prefix}-carriage-chunk${(index + 1).toString().padStart(2, "0")}`,
      measurement,
      { runsScripts: last },
    );
  });
};
