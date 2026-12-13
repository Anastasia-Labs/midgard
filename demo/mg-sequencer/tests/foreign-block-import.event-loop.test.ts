/** A replay yields as its time budget expires. An independent checker
 * gives the event loop a turn before each run. */
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { replayBlockEvents } from "@al-ft/midgard-fault-proofs/block-replay";
import { evaluateMidgardCekVerdict } from "@al-ft/midgard-validation/phase-b";
import { Effect } from "effect";
import { describe, expect, it, vi } from "vitest";

import {
  decodeImportCheck,
  rebuildAndEvaluate,
} from "../src/import-check/rebuild.js";
import { fixture } from "./foreign-block-import.fixture.js";
import { verdict } from "./helpers/foreign-block.js";
import { ledgerOf } from "./helpers/ledger-of.js";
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
  it("services I/O while looking for duplicate keys across a large payload", async () => {
    const payload = await fixture();
    const transactions = Array.from(
      { length: 32_768 },
      (_, index): [string, string] => [
        index.toString(16).padStart(64, "0"),
        "",
      ],
    );
    // An alternate spelling of the first key with a hex letter.
    transactions.push([transactions[10]![0].toUpperCase(), ""]);
    let serviced = false;
    const result = await verdict({
      ...payload,
      view: {
        ...payload.view,
        get transactions() {
          setImmediate(() => {
            serviced = true;
          });
          return transactions;
        },
      },
    });
    expect(result).toMatchObject({
      _tag: "Left",
      left: {
        reason: "invalid",
        detail: "foreign DA payload names a transactions key twice",
      },
    });
    expect(serviced).toBe(true);
  });

  it("yields during the verdict fold when an 8 ms slice is spent", async () => {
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
    const parent = await ledgerOf(
      [...spent, ...referenced].map(({ outRef, output }) => ({
        outref: outRef,
        output,
      })),
    );
    // Advance the observed clock only when the operator handles a verdict.
    // Waiting for Rust or reading the ledger gives no credit for this loop.
    // Integer ticks keep two 4 ms advances exactly at the 8 ms boundary.
    let now = 0;
    const clock = vi.spyOn(performance, "now").mockImplementation(() => now);
    let burst = 0,
      longest = 0,
      recorded = 0;
    let pending: NodeJS.Immediate | undefined;
    try {
      await Effect.runPromise(
        replayBlockEvents({
          header: block.header,
          view: block.view,
          parent,
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          blockSlot: 0n,
          blockTimeMs: 2,
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          replayUserEvent: () => Effect.die("unexpected user event"),
          verifyForcedSource: () => Effect.die("unexpected forced event"),
          committedVerdicts: {
            onScriptRun: () => undefined,
            onScriptSummary: () => undefined,
            onTransaction: () => {
              if (burst === 0)
                pending = setImmediate(() => {
                  burst = 0;
                });
              recorded += 1;
              burst += 1;
              longest = Math.max(longest, burst);
              now += 4;
            },
          },
        }),
      );
    } finally {
      clock.mockRestore();
      if (pending !== undefined) clearImmediate(pending);
    }
    expect(recorded).toBe(UNITS);
    expect(longest).toBeLessThanOrEqual(2);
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
    const { preDecodedNormalTx, outRefs } = decodeImportCheck(
      check!.transactionCbor,
    );
    const material = {
      preDecodedNormalTx,
      transactionCbor: check!.transactionCbor,
      context,
      outputs: outRefs.map((hex) => ({
        outRef: Buffer.from(hex, "hex"),
        output: outputs.get(hex)!,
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
