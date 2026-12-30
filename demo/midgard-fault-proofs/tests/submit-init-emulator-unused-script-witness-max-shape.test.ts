/** `unusedScriptWitness` consensus-maximum shape: field caps and deep last
 * unused witness conviction. */
import { hashMidgardVersionedScript } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import { nativeScript } from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import {
  FIELD_CAP,
  fieldBytes,
  maximumShape,
  type PurposeDimensions,
  shapeOf,
  SPENT,
} from "./support/script-purpose-max-shape.js";
import {
  deepShapeOf,
  driveUnusedWitnessMaxShape,
  FILLER_SLOT,
  fillWitnesses,
  honestMaximum,
  witnessCount,
} from "./support/unused-script-witness-max-shape.js";

describe("unused-script-witness consensus-maximum shape", () => {
  it("fills every purpose field and field 6 to their caps", () => {
    const dimensions = maximumShape();
    const base = shapeOf(dimensions);
    for (const value of Object.values(fieldBytes(base)))
      expect(value).toBeLessThanOrEqual(FIELD_CAP);
    for (const key of Object.keys(dimensions) as (keyof PurposeDimensions)[])
      expect(
        fieldBytes(shapeOf({ ...dimensions, [key]: dimensions[key] + 1 }))[key],
      ).toBeGreaterThan(FIELD_CAP);
    const filled = fillWitnesses(base, []);
    expect(fieldBytes(filled).witnesses).toBeLessThanOrEqual(FIELD_CAP);
    expect(
      fieldBytes({
        ...filled,
        witnesses: [
          ...filled.witnesses!,
          nativeScript(BigInt(FILLER_SLOT - 1)),
        ],
      }).witnesses,
    ).toBeGreaterThan(FIELD_CAP);
    const honest = honestMaximum(dimensions);
    const honestBytes = fieldBytes(honest).witnesses;
    expect(honestBytes).toBeLessThanOrEqual(FIELD_CAP);
    expect(FIELD_CAP - honestBytes).toBeLessThan(4);
  }, 120_000);

  it("convicts the last witness of a capped field 6 over a deep ledger and source map", async () => {
    const dimensions = maximumShape();
    const { shape, audited, received } = deepShapeOf(dimensions);
    for (const bytes of Object.values(fieldBytes(shape)))
      expect(bytes).toBeLessThanOrEqual(FIELD_CAP);
    const scriptIndex = BigInt(witnessCount(shape) - 1);
    const { harness, scenario, run } = await driveUnusedWitnessMaxShape(
      shape,
      scriptIndex,
    );
    expect(run.prepared.scriptIndex).toBe(scriptIndex);
    expect(run.prepared.unused).toBe(true);
    expect(run.prepared.convicts).toBe(true);
    const ledgerDepths = (
      await Promise.all(
        scenario.material.fields[0]!.map((item) =>
          scenario.material.resolvedInputs.proof(item),
        ),
      )
    ).map((proof) => proof.length);
    const opened = new Set(
      [
        SPENT,
        received,
        audited,
        ...[...(shape.observers ?? []), ...(shape.mints ?? [])].map(
          (entry) => entry.script,
        ),
      ].map(hashMidgardVersionedScript),
    );
    const sourceDepths = await Promise.all(
      [...opened].map(
        async (hash) => (await run.prepared.evidence.lookup(hash)).proof.length,
      ),
    );
    expect(Math.min(...ledgerDepths)).toBeGreaterThanOrEqual(5);
    expect(Math.min(...sourceDepths)).toBeGreaterThanOrEqual(5);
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
