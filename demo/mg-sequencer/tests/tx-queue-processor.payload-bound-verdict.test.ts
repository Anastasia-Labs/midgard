/**
 * Node admission of a Plutus spend whose script takes a builtin step past
 * the proof evaluator's 9,215-byte payload bounds (equalsByteString,
 * appendByteString, decodeUtf8, serialiseData). Admission decides its batch
 * in verdict mode via the native async PV11 evaluator: Cardano accepts each
 * script, so admission accepts it, and rejects one that then fails on its own.
 * Neither fails the batch for a retry.
 */
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { withdrawalReservations } from "@al-ft/midgard-sdk/core";
import { evaluateMidgardCekVerdictAsync } from "@al-ft/midgard-validation/phase-b";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { type ProgramSpend } from "../../midgard-validation/tests/phase-b.indeterminate.fixture.js";
import { payloadBoundRows } from "../../midgard-validation/tests/phase-b.payload-bound.fixture.js";
import { decideAdmissionBatch } from "../src/fibers/tx-queue-processor.classify-plutus-evaluation-failure.js";

const ROWS = payloadBoundRows(0x61);

/** Verdicts computed by the native async evaluator. */
let asyncVerdicts = 0;

/** One admission batch of `spends`, as the tx-queue processor decides it. */
const admit = (spends: readonly ProgramSpend[]) =>
  Effect.runPromise(
    Effect.either(
      decideAdmissionBatch({
        candidates: spends.map((spend) => spend.candidate),
        reservations: withdrawalReservations([]),
        ledgerState: new Map(
          spends.flatMap((spend) => [...spend.preState.entries()]),
        ),
        phaseBConfig: {
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          nowCardanoSlotNo: 100n,
          bucketConcurrency: 1,
          enforceScriptBudget: true,
          evaluateCekVerdict: (request) =>
            evaluateMidgardCekVerdictAsync(request).pipe(
              Effect.tap(() =>
                Effect.sync(() => {
                  asyncVerdicts += 1;
                }),
              ),
            ),
        },
      }),
    ),
  );

const txIdHex = (spend: ProgramSpend) =>
  Buffer.from(spend.candidate.ledgerTx.txId).toString("hex");

describe("admission of a builtin step past the proof evaluator's payload bounds", () => {
  it.each(ROWS)(
    "$label: admission accepts the script and rejects it failing on its own",
    async ({ over, overFailing }) => {
      const before = asyncVerdicts;
      const decided = await admit([over, overFailing]);
      expect(
        decided._tag,
        decided._tag === "Left" ? String(decided.left) : "",
      ).toBe("Right");
      if (decided._tag === "Left") return;
      const { phaseB, allRejected } = decided.right;
      expect(
        phaseB.accepted.map((tx) =>
          Buffer.from(tx.ledgerTx.txId).toString("hex"),
        ),
      ).toEqual([txIdHex(over)]);
      expect(
        allRejected.map((rejected) => [
          rejected.txId.toString("hex"),
          rejected.code,
        ]),
      ).toEqual([[txIdHex(overFailing), RejectCodes.PlutusScriptInvalid]]);
      expect(asyncVerdicts - before).toBe(2);
    },
    120_000,
  );
});
