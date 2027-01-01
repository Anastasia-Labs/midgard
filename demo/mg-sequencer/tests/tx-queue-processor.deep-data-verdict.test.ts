/**
 * Node admission of Plutus spends whose redeemer, or whose spent output's
 * datum, is Data nested thousands of levels deep, up to the deepest a
 * transaction can carry. Admission decides its batch in verdict mode via the
 * native async PV11 evaluator: each spend gets its script's own verdict, the
 * batch never fails for a retry, and a shallow spend admitted next still gets
 * its verdict. Async native worker threads and the main thread compute the
 * exact same verdict for the same deep request.
 */
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { withdrawalReservations } from "@al-ft/midgard-sdk/core";
import {
  evaluateMidgardCekVerdict,
  evaluateMidgardCekVerdictAsync,
  type MidgardCekVerdictRequest,
} from "@al-ft/midgard-validation/phase-b";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  deepCanonicalData,
  deepestRedeemerDepth,
  deepRows,
  type DeepShape,
  deepSpend,
  shallowSpend,
  walkingProgram,
} from "../../midgard-validation/tests/phase-b.deep-data.fixture.js";
import { type ProgramSpend } from "../../midgard-validation/tests/phase-b.indeterminate.fixture.js";
import { decideAdmissionBatch } from "../src/fibers/tx-queue-processor.classify-plutus-evaluation-failure.js";

/** Verdicts computed by the native async evaluator. */
let asyncVerdicts = 0;
/** Every request admission evaluated. */
const requests: MidgardCekVerdictRequest[] = [];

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
          evaluateCekVerdict: (request) => {
            requests.push(request);
            return evaluateMidgardCekVerdictAsync(request).pipe(
              Effect.tap(() =>
                Effect.sync(() => {
                  asyncVerdicts += 1;
                }),
              ),
            );
          },
        },
      }),
    ),
  );

const txIdHex = (spend: ProgramSpend) =>
  Buffer.from(spend.candidate.ledgerTx.txId).toString("hex");

/** Admits `accepted` and rejects `rejected`. */
const expectAdmission = async (
  accepted: readonly ProgramSpend[],
  rejected: readonly ProgramSpend[],
) => {
  const before = asyncVerdicts;
  const decided = await admit([...accepted, ...rejected]);
  expect(
    decided._tag,
    decided._tag === "Left" ? String(decided.left) : "",
  ).toBe("Right");
  if (decided._tag === "Left") return;
  const { phaseB, allRejected } = decided.right;
  expect(
    phaseB.accepted.map((tx) => Buffer.from(tx.ledgerTx.txId).toString("hex")),
  ).toEqual(accepted.map(txIdHex));
  expect(
    allRejected.map((entry) => [entry.txId.toString("hex"), entry.code]),
  ).toEqual(
    rejected.map((spend) => [txIdHex(spend), RejectCodes.PlutusScriptInvalid]),
  );
  expect(asyncVerdicts - before).toBe(accepted.length + rejected.length);
};

describe("admission of deeply nested script Data", () => {
  it.each(deepRows())(
    "$label: admission accepts the script and rejects it failing on its own, then admits a shallow spend",
    async ({ accepting, failing }) => {
      await expectAdmission([accepting(0x61)], [failing(0x62)]);
      await expectAdmission([shallowSpend(0x63)], []);
    },
    120_000,
  );

  it.each([
    { shape: "list", depth: 3_000 },
    { shape: "map", depth: 3_000 },
    { shape: "list", depth: deepestRedeemerDepth("list") },
    { shape: "constr", depth: deepestRedeemerDepth("constr") },
    { shape: "map", depth: deepestRedeemerDepth("map") },
  ] as readonly { shape: DeepShape; depth: number }[])(
    "async native thread and main thread compute the same verdict for a $shape redeemer $depth deep",
    async ({ shape, depth }) => {
      const redeemer = deepCanonicalData(shape, depth);
      const spend = deepSpend(0x64, walkingProgram(), { redeemer });
      requests.length = 0;
      await expectAdmission([spend], []);
      expect(requests).toHaveLength(1);
      const request = requests[0]!;
      const asyncResult = await Effect.runPromise(
        evaluateMidgardCekVerdictAsync(request),
      );
      expect(asyncResult.kind).toBe("accepted");
      expect(evaluateMidgardCekVerdict(request)).toStrictEqual(asyncResult);
    },
    120_000,
  );
});
