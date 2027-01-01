import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  evaluateMidgardCekVerdict,
  RejectCodes,
  runPhaseBValidationWithPatch,
} from "../src/index.js";
import {
  EVALUATE_DRAFT_SLOT as SLOT,
  makeEvaluateDraft,
} from "./phase-b.evaluate-tx-redeemers.fixture.js";
import { outRefFromByte } from "./validation-fixtures.js";

const L1_SLOT_CONFIG = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;

describe("Phase B intra-transaction parallel script evaluation", () => {
  it("runs a multi-script transaction's redeemers concurrently when pooled and preserves deterministic first-failure ordering", async () => {
    const spent = [
      outRefFromByte(0x5d),
      outRefFromByte(0x5e),
      outRefFromByte(0x5f),
    ];
    const tx = makeEvaluateDraft([50_000n, 50_000_000n], false, { spent });

    let inFlight = 0;
    let maxInFlight = 0;
    const seenIndices: bigint[] = [];
    const accepted = await Effect.runPromise(
      runPhaseBValidationWithPatch([tx.candidate], tx.state, {
        l1SlotConfig: L1_SLOT_CONFIG,
        nowCardanoSlotNo: SLOT + 100n,
        bucketConcurrency: 4,
        onScriptEvaluated: (_txId, evaluation) => {
          seenIndices.push(evaluation.executionIndex);
        },
        evaluateCekVerdict: (request) =>
          Effect.async((resume) => {
            inFlight += 1;
            maxInFlight = Math.max(maxInFlight, inFlight);
            setTimeout(() => {
              inFlight -= 1;
              resume(Effect.succeed(evaluateMidgardCekVerdict(request)));
            }, 15);
          }),
      }),
    );

    expect(accepted.accepted).toHaveLength(1);
    expect(maxInFlight).toBe(3);
    expect(seenIndices).toEqual([0n, 1n, 2n]);

    // When multiple redeemers fail and later redeemers resolve first, the
    // verdict and onScriptEvaluated reports still follow executionIndex order.
    const failingTx = makeEvaluateDraft([50_000n, 50_000_000n], true, {
      spent,
    });
    const failedSeen: bigint[] = [];
    const rejected = await Effect.runPromise(
      runPhaseBValidationWithPatch([failingTx.candidate], failingTx.state, {
        l1SlotConfig: L1_SLOT_CONFIG,
        nowCardanoSlotNo: SLOT + 100n,
        bucketConcurrency: 4,
        onScriptEvaluated: (_txId, evaluation) => {
          failedSeen.push(evaluation.executionIndex);
        },
        evaluateCekVerdict: (request) =>
          Effect.async((resume) => {
            // Delay earlier scripts longer so script 2 finishes before script 0.
            const delayMs = Number(3n - request.executionIndex) * 10;
            setTimeout(() => {
              resume(Effect.succeed(evaluateMidgardCekVerdict(request)));
            }, delayMs);
          }),
      }),
    );

    expect(rejected.accepted).toHaveLength(0);
    expect(rejected.rejected).toHaveLength(1);
    expect(rejected.rejected[0]).toMatchObject({
      code: RejectCodes.PlutusScriptInvalid,
      subject: {
        arm: "PlutusExecutionFailed",
        purposeKind: 0n,
        purposeIndex: 0n,
      },
    });
    expect(failedSeen).toEqual([0n]);

    // bucketConcurrency === 1 keeps sequential execution (trace/event replay).
    let seqInFlight = 0;
    let seqMaxInFlight = 0;
    await Effect.runPromise(
      runPhaseBValidationWithPatch([tx.candidate], tx.state, {
        l1SlotConfig: L1_SLOT_CONFIG,
        nowCardanoSlotNo: SLOT + 100n,
        bucketConcurrency: 1,
        evaluateCekVerdict: (request) =>
          Effect.async((resume) => {
            seqInFlight += 1;
            seqMaxInFlight = Math.max(seqMaxInFlight, seqInFlight);
            setTimeout(() => {
              seqInFlight -= 1;
              resume(Effect.succeed(evaluateMidgardCekVerdict(request)));
            }, 5);
          }),
      }),
    );
    expect(seqMaxInFlight).toBe(1);
  });
});
