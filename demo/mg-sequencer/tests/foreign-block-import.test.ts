import {
  encodeEventToStepValueCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { MINT_ADMITTED_UNDECODABLE } from "./forced-mint-boundary.fixtures.js";
import { fixture } from "./foreign-block-import.fixture.js";
import { normalFixture } from "./foreign-block-import.normal-fixture.js";
import { rebind, rehash, verdict } from "./helpers/foreign-block.js";
import { simDigest, simOutput } from "./helpers/landed-blocks-sim.universe.js";
import { ledgerOf, ledgerWithoutOutputs } from "./helpers/ledger-of.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";

describe("complete foreign block import", () => {
  it("honestly imports a nonempty rejected forced event with unchanged ledger root", async () => {
    const payload = await fixture();
    expect(payload.header.forcedTransactionsRoot).not.toBe(
      SDK.EMPTY_MERKLE_TREE_ROOT,
    );
    const result = await verdict(payload);
    expect(result._tag).toBe("Right");
    if (result._tag === "Right")
      expect(result.right).toEqual({
        headerHash: payload.headerHash,
        after: expect.objectContaining({ root: SDK.EMPTY_MERKLE_TREE_ROOT }),
        spent: [],
        produced: [],
        // A forced transaction is replayed in full: it leaves no check.
        scriptChecks: expect.objectContaining({
          checks: [],
          outputs: new Map(),
        }),
      });
  });
  it.each(MINT_ADMITTED_UNDECODABLE)(
    "imports a forced order with %s under its committed rejection",
    async (_name, reason, bytes) => {
      const payload = await fixture({
        forced: {
          cbor: bytes(),
          reason,
        },
      });
      const result = await verdict(payload);
      if (result._tag === "Left") throw result.left;
      expect(result.right).toEqual({
        headerHash: payload.headerHash,
        after: expect.objectContaining({ root: SDK.EMPTY_MERKLE_TREE_ROOT }),
        spent: [],
        produced: [],
        // A forced transaction is replayed in full: it leaves no check.
        scriptChecks: expect.objectContaining({
          checks: [],
          outputs: new Map(),
        }),
      });
    },
  );
  it("imports two forced orders, one whose items do not decode, each at its own step", async () => {
    const first = await fixture();
    const [, reason, bytes] = MINT_ADMITTED_UNDECODABLE[0]!;
    const second = await fixture({
      orderByte: "5b",
      forced: {
        cbor: bytes(),
        reason,
      },
    });
    const step = Data.from(
      second.block.transitionTrace![0]![1],
      SDK.TransitionStep,
    );
    const merged = await rebind({
      ...first.block,
      header: {
        ...first.header,
        forcedTransactionCount: 2n,
        totalEventCount: 2n,
        transitionStepCount: 2n,
        validationTraceCount: 2n,
      },
      forcedTransactions: [
        ...first.block.forcedTransactions!,
        ...second.block.forcedTransactions!,
      ],
      transitionTrace: [
        ...first.block.transitionTrace!,
        [
          encodeTransitionIntegerCbor(1n).toString("hex"),
          encodeTransitionStepCbor({ ...step, step_index: 1n }).toString("hex"),
        ],
      ],
      eventToStep: [
        ...first.block.eventToStep!,
        [
          second.block.eventToStep![0]![0],
          encodeEventToStepValueCbor({
            step_index: 1n,
            phase: "ForcedTransaction",
          }).toString("hex"),
        ],
      ],
      validationTraces: [
        ...first.block.validationTraces!,
        ...second.block.validationTraces!,
      ],
    });
    const result = await verdict(merged);
    expect(result._tag).toBe("Right");
    if (result._tag === "Left") throw result.left;
  });
  it.each(["transition", "mapping"] as const)(
    "refuses a self-consistent %s forgery with the same ledger root",
    async (field) => {
      const payload = await fixture();
      // The fixture's block has one step and one mapping; each is replaced.
      const [stepKey, stepValue] = payload.view.transition_trace[0]!;
      const [eventKey] = payload.view.event_to_step[0]!;
      const forged = await rebind(
        field === "transition"
          ? {
              ...payload.block,
              transitionTrace: [
                [
                  stepKey,
                  encodeTransitionStepCbor({
                    ...Data.from(stepValue, SDK.TransitionStep),
                    pre_utxos_root: "ab".repeat(32),
                  }).toString("hex"),
                ],
              ],
            }
          : {
              ...payload.block,
              eventToStep: [
                [
                  eventKey,
                  encodeEventToStepValueCbor({
                    step_index: 1n,
                    phase: "ForcedTransaction",
                  }).toString("hex"),
                ],
              ],
            },
      );
      expect(forged.header.utxosRoot).toBe(payload.header.utxosRoot);
      const result = await verdict(forged);
      expect(result._tag).toBe("Left");
      if (result._tag === "Left")
        expect(result.left).toMatchObject({
          reason: "invalid",
          detail: expect.stringMatching(/foreign (transition|event-to-step)/),
        });
    },
  );
  it.each([
    "utxosRoot",
    "withdrawalsRoot",
    "forcedTransactionsRoot",
    "transactionsRoot",
    "depositsRoot",
    "transitionTraceRoot",
    "eventToStepRoot",
    "validationTracesRoot",
  ] as const)("refuses changed header root %s", async (field) => {
    const honest = await fixture();
    const payload = await rehash({
      ...honest.block,
      header: { ...honest.header, [field]: "ab".repeat(32) },
    });
    expect((await verdict(payload))._tag).toBe("Left");
  });
  it.each([
    "withdrawalCount",
    "forcedTransactionCount",
    "l2TransactionCount",
    "depositCount",
    "totalEventCount",
    "transitionStepCount",
    "validationTraceCount",
  ] as const)("refuses changed header count %s", async (field) => {
    const honest = await fixture();
    const payload = await rehash({
      ...honest.block,
      header: { ...honest.header, [field]: honest.header[field] + 1n },
    });
    expect((await verdict(payload))._tag).toBe("Left");
  });
  it("waits for missing DA rather than declaring a matching ledger ready", async () => {
    const payload = await fixture();
    const result = await verdict(payload, { view: undefined });
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({ reason: "missing" });
  });
  it("refuses a stale parent binding after rollback even with unchanged ledger roots", async () => {
    const result = await verdict(await fixture(), {
      parentHeaderHash: "bb".repeat(28),
    });
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: expect.stringContaining("verified parent"),
      });
  });
});

describe("foreign block import failure attribution", () => {
  it("passes a caller callback's verdict through unchanged", async () => {
    const verdictOfCaller = new Error("the caller's own verdict");
    const result = await verdict(await fixture(), {
      verifyForcedSource: () => Effect.fail(verdictOfCaller),
    });
    expect(result._tag).toBe("Left");
    if (result._tag === "Left") expect(result.left).toBe(verdictOfCaller);
  });

  it("calls a forced preimage that is not a transaction envelope invalid", async () => {
    const payload = await fixture();
    const [forced] = payload.block.forcedTransactions!;
    const result = await verdict(
      await rebind({
        ...payload.block,
        forcedTransactions: [{ ...forced!, tx: "00" }],
      }),
    );
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({ reason: "invalid" });
  });

  it("calls a header naming a root other than its parent ledger's invalid", async () => {
    const payload = await fixture();
    const result = await verdict(payload, {
      parent: await ledgerOf([
        {
          outref: makeOutRefCbor(simDigest("import:other-parent"), 0),
          output: simOutput(2_000_000n),
        },
      ]),
    });
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: "foreign header does not extend the verified parent",
      });
  });

  it("calls a block whose replay misses the post-state root it commits invalid", async () => {
    const payload = await fixture();
    const result = await verdict(
      await rebind({
        ...payload.block,
        header: { ...payload.header, utxosRoot: "ab".repeat(32) },
      }),
    );
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "invalid",
        detail: "foreign replay UTxO root mismatch",
      });
  });

  it("calls a parent ledger whose output cannot be read a local fault, never invalid", async () => {
    // The parent holds the spent out-ref, but its store has no output for
    // it: reading the parent, this node's own work, fails.
    const f = await normalFixture();
    const result = await verdict(f, {
      parent: await ledgerWithoutOutputs([
        { outref: f.spentEntry.outRef, output: f.spentEntry.output },
      ]),
    });
    expect(result._tag).toBe("Left");
    if (result._tag === "Left")
      expect(result.left).toMatchObject({
        reason: "local_fault",
        detail: expect.stringContaining("LedgerOutputMissing"),
      });
  });
});
