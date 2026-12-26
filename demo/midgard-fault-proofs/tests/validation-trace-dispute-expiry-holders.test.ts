/** Thread expiry past `started_at + D_case` from non-game holders:
 * - mid-resolution (`prepare` validator, no `thread_expiry_script_hash`
 *   parameter — releases on `rTag == 0` (`Constr 0 []`) reading
 *   `expiry_header.thread_expiry_v1` from the 3-field `StepDatum`), and
 * - `award_v1` (`holder: "award"`, releasing a winning thread whose case
 *   expired before `CloseAwardedThread`). */
import { Constr, credentialToAddress, Data } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import {
  buildValidationTraceThreadExpiry,
  type ValidationTraceExpiryHolder,
  validationTraceThreadExpiresAfterMs,
  validationTraceThreadHeader,
} from "../src/validation-trace-dispute/expiry.js";
import { validationTraceMoveWindow } from "../src/validation-trace-dispute/move-builders.js";
import {
  completeValidationTraceMove,
  VALIDATION_TRACE_MOVE_FEE_CAP_LOVELACE,
} from "../src/validation-trace-dispute/move-fee.js";
import { network } from "./support/emulator/blueprints.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import {
  type ExpiryReferences,
  landWith,
  publishExpiryReferences,
} from "./support/validation-trace-dispute-defender-moves.js";
import {
  awaitLastSlotAtOrBefore,
  defendTwoThreads,
  type TwoThreadCase,
} from "./support/validation-trace-dispute-one-step-case.js";
import {
  playThreads,
  threadPlace,
} from "./support/validation-trace-dispute-one-step-play.js";

describe("validation-trace thread expiry from resolution and award holders", () => {
  let dispute: TwoThreadCase;
  let expiry: ExpiryReferences;

  const awaitPast = (time: number) => {
    const lucid = dispute.scene.h.proverLucid;
    let slot = lucid.unixTimeToSlot(time);
    while (lucid.slotToUnixTime(slot) <= time) slot += 1;
    if (slot > lucid.currentSlot())
      dispute.scene.h.emulator.awaitSlot(slot - lucid.currentSlot());
  };

  const expireAt = async (
    holder: ValidationTraceExpiryHolder,
    holderRef: TwoThreadCase["deployment"]["references"]["award"],
    side: TwoThreadCase["a"] | TwoThreadCase["b"],
    utxo: TwoThreadCase["deployment"]["references"]["award"],
  ) => {
    const { lucid } = side.defender;
    const window = validationTraceMoveWindow(lucid);
    return await completeValidationTraceMove({
      lucid,
      stage: "expiry",
      referenced: [
        holderRef,
        dispute.scene.references.case,
        expiry.threadExpiry,
      ],
      build: (fee) =>
        buildValidationTraceThreadExpiry({
          lucid,
          network,
          holder,
          thread: utxo,
          threadUnit: side.unit,
          caseConfig: dispute.scene.caseConfig,
          references: {
            holder: holderRef,
            case: dispute.scene.references.case,
            threadExpiry: expiry.threadExpiry,
          },
          threadExpiryScriptHash:
            dispute.scene.chain.threadExpiry.withdrawalScriptHash,
          fee,
          ...window,
        }),
    });
  };

  beforeAll(async () => {
    dispute = await defendTwoThreads({ withRemoval: false });
    expiry = await publishExpiryReferences(dispute.scene);
    // Drive both threads until one stands on a mid-resolution holder (3-field
    // ValidationResolutionDatum, rTag == 0 expiry path) and the other reaches
    // `award_v1` (3-field WinningValidationResolutionDatum).
    await playThreads({
      scene: dispute.scene,
      runner: dispute.runner,
      sides: [dispute.a, dispute.b],
      until: async () => {
        const placeA = await threadPlace(
          dispute.scene,
          dispute.deployment,
          dispute.a.unit,
        );
        const placeB = await threadPlace(
          dispute.scene,
          dispute.deployment,
          dispute.b.unit,
        );
        const midRes = (h: string | undefined) =>
          h === "prepare" ||
          h === "core" ||
          h === "compute" ||
          h === "machine" ||
          h === "settle";
        return (
          (midRes(placeA?.holder) && placeB?.holder === "award") ||
          (midRes(placeB?.holder) && placeA?.holder === "award")
        );
      },
    });
  }, 600_000);

  it("refuses expiry before D_case and expires both a mid-resolution thread (rTag == 0) and an awarded thread to their defenders", async () => {
    const oneStep = dispute.deployment.references.oneStep!;
    const refFor = (holder: string) => {
      switch (holder) {
        case "prepare":
          return oneStep.cekPrepare;
        case "core":
          return oneStep.cekCore;
        case "compute":
          return oneStep.arms.compute;
        case "machine":
          return oneStep.arms.machine;
        case "settle":
          return oneStep.settle;
        case "award":
          return dispute.scene.references.award;
        default:
          throw new Error(`unexpected holder ${holder}`);
      }
    };

    const placeA = (await threadPlace(
      dispute.scene,
      dispute.deployment,
      dispute.a.unit,
    ))!;
    const placeB = (await threadPlace(
      dispute.scene,
      dispute.deployment,
      dispute.b.unit,
    ))!;
    const [mid, awarded] =
      placeA.holder === "award"
        ? ([
            { side: dispute.b, place: placeB },
            { side: dispute.a, place: placeA },
          ] as const)
        : ([
            { side: dispute.a, place: placeA },
            { side: dispute.b, place: placeB },
          ] as const);

    // Before started_at + D_case, thread_expiry_v1 refuses even though the
    // resolution holder releases on rTag == 0.
    const expiresAfter = validationTraceThreadExpiresAfterMs(
      validationTraceThreadHeader(mid.place.utxo.datum!),
    );
    awaitLastSlotAtOrBefore(dispute.scene, expiresAfter);
    await expectOnchainRefusal(
      () =>
        expireAt(
          "resolution",
          refFor(mid.place.holder),
          mid.side,
          mid.place.utxo,
        ),
      {
        refusedBy: "fraud_proofs/validation_trace/thread_expiry_v1",
        check: /^Validator returned false$/u,
      },
    );

    // Past started_at + D_case, BOTH the mid-resolution holder (via rTag == 0
    // reading StepDatum field 2) and award_v1 expire cleanly to their defender.
    awaitPast(expiresAfter);
    for (const [entry, kind] of [
      [mid, "resolution"],
      [awarded, "award"],
    ] as const) {
      const pocket = credentialToAddress(network, {
        type: "Key",
        hash: entry.side.defender.vkey,
      });
      const landed = await landWith(
        entry.side.defender.lucid,
        await expireAt(
          kind,
          refFor(entry.place.holder),
          entry.side,
          entry.place.utxo,
        ),
      );
      const outputs = await entry.side.defender.lucid.utxosByOutRef([
        { txHash: landed.hash, outputIndex: 0 },
        { txHash: landed.hash, outputIndex: 1 },
      ]);
      expect(outputs.some((o) => entry.side.unit in o.assets)).toBe(false);
      const paid = outputs.find((o) => o.address === pocket);
      expect(paid?.datum).toBe(
        Data.to(
          new Constr(0, [
            entry.place.utxo.txHash,
            BigInt(entry.place.utxo.outputIndex),
          ]),
        ),
      );
      expect(paid!.assets.lovelace).toBeGreaterThanOrEqual(
        entry.place.utxo.assets.lovelace! -
          VALIDATION_TRACE_MOVE_FEE_CAP_LOVELACE,
      );
      expect(
        await threadPlace(dispute.scene, dispute.deployment, entry.side.unit),
      ).toBeUndefined();
    }
  }, 600_000);
});
