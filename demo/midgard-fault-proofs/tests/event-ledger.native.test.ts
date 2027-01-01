import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { describe, expect, it } from "vitest";

import {
  ledgerBeforeStep,
  nativeEventRootsMatch,
} from "../src/event-ledger.ledger.js";
import { openNativeKvLedgerStore } from "../src/ledger-store/native-kv.js";
import { buildFixtureTransaction } from "./helpers/canonical-block-evidence-fixture.js";
import {
  block,
  NATIVE,
  OTHER,
  SPENT,
} from "./helpers/event-ledger-committed-steps.js";
import { ledgerSnapshot } from "./helpers/event-ledger-ledger-snapshots.js";
import { hex, outRef } from "./helpers/event-ledger-seeded-blocks.js";
import { entriesOf } from "./support/fixture-ledger.js";

const first = {
  spendInputs: [SPENT.outRef],
  outputs: [makeOutput(1_500_000n)],
  fee: 1n,
};
const created = outRef(buildFixtureTransaction(first).txId);
const second = {
  spendInputs: [created],
  outputs: [makeOutput(1_000_000n)],
  fee: 2n,
};
const last = outRef(buildFixtureTransaction(second).txId);
const probes = [SPENT.outRef, OTHER.outRef, created, last, NATIVE.outRef];

describe("native event walk", () => {
  it.each([true, false])(
    "resolves each exact pre-state and materializes the same proofs when roots match=%s",
    async (matches) => {
      const path = await mkdtemp(join(tmpdir(), "event-walk-"));
      const handle = openNativeKvLedgerStore({ path: join(path, "native") });
      try {
        const fixture = await block([
          { input: first, applied: true },
          { input: second, applied: matches },
          { input: { spendInputs: [OTHER.outRef], fee: 3n }, applied: true },
        ]);
        const current = fixture.evidence.reconstruction;
        const predecessor = await handle.store.admit(
          [SPENT, OTHER, NATIVE],
          current.header.prevUtxosRoot,
        );
        const before = (index: number) =>
          ledgerBeforeStep({
            block: fixture.evidence,
            eventKey: fixture.key(index),
            stepIndex: BigInt(index),
            predecessor,
          });
        const [middle, checked] = await Promise.all([
          before(1),
          nativeEventRootsMatch(current, predecessor),
        ]);
        expect(checked).toBe(matches);
        if (!matches) {
          await expect(before(2)).rejects.toMatchObject({
            reason: "post_root_changed",
            step: 1n,
          });
          expect(await entriesOf(middle)).toEqual(
            await entriesOf(await fixture.before(1)),
          );
          return;
        }
        const later = await before(2);
        for (const [index, ledger] of [
          [2, later],
          [1, middle],
        ] as const) {
          const expected = await fixture.before(index);
          expect(await ledger.held!(probes.map(hex))).toEqual(
            await expected.held!(probes.map(hex)),
          );
          expect(await ledgerSnapshot(ledger, probes)).toEqual(
            await ledgerSnapshot(expected, probes),
          );
          expect(await entriesOf(ledger)).toEqual(await entriesOf(expected));
        }
        expect(await handle.storage.retainedRoots()).toEqual([
          predecessor.root,
        ]);
        await handle.store.retain(new Set());
        await expect(middle.read([OTHER.outRef])).rejects.toThrow();
      } finally {
        await handle.close();
        await rm(path, { recursive: true, force: true });
      }
    },
  );
});
