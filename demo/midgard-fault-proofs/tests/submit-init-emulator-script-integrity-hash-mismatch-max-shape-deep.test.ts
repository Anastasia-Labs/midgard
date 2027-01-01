/** `scriptIntegrityHashMismatch` consensus-maximum purpose shape over a deep
 * predecessor ledger and deep source map. */
import { hashMidgardVersionedScript } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { expectWithinBounds } from "./support/direct-walk-emulator.js";
import { expectSingleUtxoWithUnit } from "./support/emulator/emulator-context.js";
import {
  buildIntegritySubject,
  WRONG_HASH,
} from "./support/script-integrity-hash-mismatch-emulator.subject.js";
import {
  driveIntegrityMaxShape,
  pageSizes,
} from "./support/script-integrity-hash-mismatch-max-shape.js";
import {
  deepPurposeShape,
  FIELD_CAP,
  maximumShape,
  SPENT,
} from "./support/script-purpose-max-shape.js";

describe("script-integrity-hash-mismatch consensus-maximum purpose shape (deep tries)", () => {
  it("fits every page to the budget over a deep ledger and source map, and convicts", async () => {
    const dimensions = maximumShape();
    const { shape } = deepPurposeShape(dimensions, WRONG_HASH);
    const tx = buildIntegritySubject(shape);
    for (const bytes of [
      tx.body.spendInputsPreimageCbor,
      tx.body.outputsPreimageCbor,
      tx.body.requiredObserversPreimageCbor,
      tx.body.mintPreimageCbor,
      tx.witnessSet.scriptTxWitsPreimageCbor,
      tx.witnessSet.redeemerTxWitsPreimageCbor,
    ])
      expect(bytes.length).toBeLessThanOrEqual(FIELD_CAP);
    const { harness, scenario, run } = await driveIntegrityMaxShape(shape);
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
        ...[
          ...(shape.receives ?? []),
          ...(shape.observers ?? []),
          ...(shape.mints ?? []),
        ].map((entry) => entry.script),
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
    const sizes = {
      spend: pageSizes(run.steps, "spend take"),
      mint: pageSizes(run.steps, "field 5 walk"),
      observe: pageSizes(run.steps, "field 3 walk"),
      receive: pageSizes(run.steps, "field 2 walk"),
    };
    expectWithinBounds(run.steps);
    expect(sizes.spend.reduce((sum, size) => sum + size, 0)).toBe(
      dimensions.spends,
    );
    expect(Math.max(...sizes.spend)).toBeLessThanOrEqual(8);
    expect(outcome.fraudulentHeaderHash).toBe(scenario.setup.headerHash);
    await expectSingleUtxoWithUnit(
      harness.proverLucid,
      harness.direct.fraudProof.spendingScriptAddress,
      outcome.fraudProofUnit,
    );
  }, 3_600_000);
});
