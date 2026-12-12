/**
 * A foreign block's import, and an import check's rebuild, give the event
 * loop a turn between their transactions and between their runs. The turns
 * are counted: an immediate queued while the work runs is run once per
 * turn, so at least once per transaction, and once per run.
 */
import { evaluateMidgardCekVerdict } from "@al-ft/midgard-validation/phase-b";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  importCheckOutRefs,
  rebuildAndEvaluate,
} from "../src/import-check/rebuild.js";
import {
  committedBlock,
  fundedBy,
  type LedgerEntry,
} from "./import-check.fixture.js";

/**
 * Runs `work` while an immediate re-queues itself. Each turn of the event
 * loop runs it once, so the count is the turns `work` gave.
 */
const turnsDuring = async <A>(work: () => Promise<A>) => {
  let turns = 0;
  const turn = () => {
    turns += 1;
    pending = setImmediate(turn);
  };
  let pending = setImmediate(turn);
  try {
    const value = await work();
    return { value, turns };
  } finally {
    clearImmediate(pending);
  }
};

/** `count` outputs locked by an accepting script, from `byte` on. */
const funded = (byte: number, count: number): LedgerEntry[] =>
  Array.from({ length: count }, (_, index) => fundedBy(byte + index, "accept"));

/** Outputs every transaction references, so each has work of its own. */
const referenced = funded(0x80, 40);
const references = referenced.map((entry) => entry.outRef);

/** The transactions in the imported block, and the runs in the rebuilt
 * check. */
const UNITS = 16;

describe("foreign import and import checks keep the event loop turning", () => {
  it("gives the event loop a turn between a block's transactions", async () => {
    const spent = funded(0x10, UNITS);
    const block = await committedBlock(
      [...spent, ...referenced],
      spent.map((entry) => ({
        input: entry.outRef,
        references,
        body: "accept" as const,
        next: "accept" as const,
      })),
    );
    const run = await turnsDuring(() => block.imported());
    expect(run.value._tag).toBe("Right");
    expect(run.turns).toBeGreaterThanOrEqual(UNITS);
  });

  it("gives the event loop a turn between a check's runs, with an evaluator that answers at once", async () => {
    const spent = funded(0x10, UNITS);
    const block = await committedBlock(
      [...spent, ...referenced],
      [
        {
          input: spent[0]!.outRef,
          extra: spent.slice(1).map((entry) => entry.outRef),
          references,
          body: "accept",
          next: "accept",
          // The transaction's declared cpu, shared between its runs.
          cpu: 1_000_000_000n / BigInt(UNITS),
        },
      ],
    );
    const imported = await block.imported();
    if (imported._tag === "Left") throw imported.left;
    const { context, checks, outputs } = imported.right.scriptChecks;
    const [check] = checks;
    expect(check!.runs).toBe(UNITS);
    const material = {
      transactionCbor: check!.transactionCbor,
      context,
      outputs: importCheckOutRefs(check!.transactionCbor).map((outRef) => ({
        outRef,
        output: outputs.get(outRef.toString("hex"))!,
      })),
    };
    const rebuilt = () =>
      Effect.runPromise(
        rebuildAndEvaluate(check!.transactionId, material, (request) =>
          Effect.sync(() => ({
            kind: "evaluated" as const,
            result: evaluateMidgardCekVerdict(request),
          })),
        ),
      );
    const run = await turnsDuring(rebuilt);
    expect(run.value).toEqual({ kind: "accepted" });
    expect(run.turns).toBeGreaterThanOrEqual(UNITS);
  });
});
