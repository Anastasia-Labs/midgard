/** `unusedScriptWitness` consensus-maximum shape: largest single unused
 * witness admitted in field 6. */
import { describe, expect, it } from "vitest";

import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import { largest } from "./support/largest-fitting.js";
import { FIELD_CAP, fieldBytes } from "./support/script-purpose-max-shape.js";
import {
  driveUnusedWitnessMaxShape,
  withUnused,
  witnessCount,
} from "./support/unused-script-witness-max-shape.js";

describe("unused-script-witness consensus-maximum shape (largest unused witness)", () => {
  it("convicts an unused witness as large as field 6 admits at the audited index", async () => {
    const fits = (bytes: number) =>
      fieldBytes(withUnused(bytes)).witnesses <= FIELD_CAP;
    const size = largest(2, FIELD_CAP, fits);
    const shape = withUnused(size);
    const field6Bytes = fieldBytes(shape).witnesses;
    expect(FIELD_CAP - field6Bytes).toBeLessThan(4);
    const scriptIndex = BigInt(witnessCount(shape) - 1);
    const { harness, scenario, run } = await driveUnusedWitnessMaxShape(
      shape,
      scriptIndex,
    );
    expect(run.prepared).toMatchObject({ scriptIndex, unused: true });
    expect(run.prepared.convicts).toBe(true);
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
