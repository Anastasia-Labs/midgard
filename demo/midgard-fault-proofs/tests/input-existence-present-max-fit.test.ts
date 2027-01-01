import { describe, expect, it } from "vitest";

import {
  type PresentMaxClaim,
  type PresentMaxField,
  type PresentMaxShape,
  runPresentMaxJourney,
} from "./support/input-existence-present-max-journey.js";

/** Per-transaction fit limits for every input-existence step. */
const MAX_MEMORY = 13_200_000n;
const MAX_CPU = 8_000_000_000n;
const MAX_SIGNED_BYTES = 16_384;

const cases: readonly (readonly [PresentMaxField, PresentMaxShape])[] = [
  [0, "branches"],
  [0, "forks_leaf"],
  [0, "forks_branch"],
  [1, "branches"],
  [1, "forks_leaf"],
  [1, "forks_branch"],
];

const claims: readonly PresentMaxClaim[] = ["present", "kindOutsideInputs"];

describe("input-existence forced wrongful-rejection maximum fit", () => {
  it.each(
    claims.flatMap((claim) =>
      cases.map(([field, shape]) => [claim, field, shape] as const),
    ),
  )(
    "fits every transaction of the deep 819-input wrongful-rejection proof (%s, field %i, %s)",
    async (claim, field, shape) => {
      const rows = await runPresentMaxJourney({ field, shape, claim });
      // Every proof step and the removal ran scripts and were measured.
      for (const label of ["step-1", "step-2", "step-3", "step-4", "remove"])
        expect(
          rows.some(
            (row) =>
              row.label === label && row.measurement.executionMemory > 0n,
          ),
          label,
        ).toBe(true);
      for (const { label, measurement } of rows) {
        expect(measurement.completeSignedBytes, label).toBeLessThanOrEqual(
          MAX_SIGNED_BYTES,
        );
        expect(measurement.executionMemory, label).toBeLessThanOrEqual(
          MAX_MEMORY,
        );
        expect(measurement.executionSteps, label).toBeLessThanOrEqual(MAX_CPU);
      }
    },
    300_000,
  );
});
