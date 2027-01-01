/** `scriptIntegrityHashMismatch` consensus-maximum purpose shape: field caps
 * and conviction on a wrong hash. */
import { describe, expect, it } from "vitest";

import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import { WRONG_HASH } from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import { driveIntegrityMaxShape } from "./support/script-integrity-hash-mismatch-max-shape.js";
import {
  FIELD_CAP,
  fieldBytes,
  maximumShape,
  type PurposeDimensions,
  shapeOf,
} from "./support/script-purpose-max-shape.js";

describe("script-integrity-hash-mismatch consensus-maximum purpose shape", () => {
  it("fills every purpose field to its cap, with witnesses and redeemers within theirs", () => {
    const dimensions = maximumShape();
    const at = fieldBytes(shapeOf(dimensions, WRONG_HASH));
    for (const value of Object.values(at))
      expect(value).toBeLessThanOrEqual(FIELD_CAP);
    for (const key of Object.keys(dimensions) as (keyof PurposeDimensions)[])
      expect(
        fieldBytes(
          shapeOf({ ...dimensions, [key]: dimensions[key] + 1 }, WRONG_HASH),
        )[key],
      ).toBeGreaterThan(FIELD_CAP);
  }, 120_000);

  it("convicts an accepted transaction carrying a wrong hash", async () => {
    const dimensions = maximumShape();
    const { harness, scenario, run } = await driveIntegrityMaxShape(
      shapeOf(dimensions, WRONG_HASH),
    );
    expect(run.prepared.convicts).toBe(true);
    expect(run.prepared.final.facts.language_bitmap).toBe(1n);
    const outcome = await run.terminal();
    expectWithinBounds(run.steps);
    expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
    await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.direct.fraudProof.spendingScriptAddress,
      outcome.fraudProofUnit,
    );
  }, 3_600_000);
});
