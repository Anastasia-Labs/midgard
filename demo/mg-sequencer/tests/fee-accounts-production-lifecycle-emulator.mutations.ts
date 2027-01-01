import {
  coreToTxOutput,
  type LucidEvolution,
  utxoToCore,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { CML, Data, SDK } from "./deposit-flow-emulator-shared.js";
import { findRedeemerDataCbor } from "./helpers/redeemer-inspection.js";
import {
  evaluationContext,
  withOutputs,
  withRedeemer,
} from "./reserve-payout-economic-acceptance-emulator.evaluation-context.js";

const assertPhaseTwoRejects = (
  evaluate: (cbor: string) => unknown,
  label: string,
  mutatedCbor: string,
) => {
  let failure: unknown;
  try {
    evaluate(mutatedCbor);
  } catch (error) {
    failure = error;
  }
  expect(
    failure,
    `${label} must fail real Phase-2 UPLC evaluation`,
  ).toBeDefined();
  expect(String(failure)).toMatch(
    /(?:Validator returned false|EvaluationFailure|failed script execution)/iu,
  );
};

/**
 * Runs real Phase-2 UPLC evaluation over an actual signed `ClaimL2Fees`
 * transaction and asserts that every economic/datum/redeemer tamper fails on
 * the compiled `reserve_observer` / `fee_accounts` validators.
 */
export const assertClaimL2FeesPhaseTwoMutationsRejected = async ({
  lucid,
  signedTxCbor,
  reserveAddress,
  feeAccountsAddress,
  operatorAddress,
  operatorKeyHash,
  nativeUnit,
}: {
  readonly lucid: LucidEvolution;
  readonly signedTxCbor: string;
  readonly reserveAddress: string;
  readonly feeAccountsAddress: string;
  readonly operatorAddress: string;
  readonly operatorKeyHash: string;
  readonly nativeUnit: string;
}): Promise<bigint> => {
  const claimTx = CML.Transaction.from_cbor_hex(signedTxCbor);
  const claimBody = claimTx.body();
  const claimOutputs = claimBody.outputs();
  const findOutputIndex = (address: string, label: string): number => {
    const idx = Array.from({ length: claimOutputs.len() }, (_, i) => i).find(
      (i) => coreToTxOutput(claimOutputs.get(i)).address === address,
    );
    if (idx === undefined) throw new Error(`Missing ${label} output`);
    return idx;
  };
  const reserveOutIdx = findOutputIndex(reserveAddress, "reserve change");
  const feeAccountOutIdx = findOutputIndex(
    feeAccountsAddress,
    "continuing fee_accounts",
  );
  const operatorChangeIdx = findOutputIndex(operatorAddress, "operator change");

  const replay = await evaluationContext(lucid, signedTxCbor);
  expect(() => replay.evaluate(signedTxCbor)).not.toThrow();

  const replaceOutputAssets = (index: number, assets: Record<string, bigint>) =>
    utxoToCore({
      ...coreToTxOutput(claimOutputs.get(index)),
      txHash: "00".repeat(32),
      outputIndex: 0,
      assets,
    }).output();

  // Mutant A: steal +1 lovelace from reserve change into operator change.
  {
    const rOut = coreToTxOutput(claimOutputs.get(reserveOutIdx));
    const oOut = coreToTxOutput(claimOutputs.get(operatorChangeIdx));
    assertPhaseTwoRejects(
      replay.evaluate,
      "reserve +1 lovelace theft",
      withOutputs(
        signedTxCbor,
        new Map([
          [
            reserveOutIdx,
            replaceOutputAssets(reserveOutIdx, {
              ...rOut.assets,
              lovelace: rOut.assets.lovelace! - 1n,
            }),
          ],
          [
            operatorChangeIdx,
            replaceOutputAssets(operatorChangeIdx, {
              ...oOut.assets,
              lovelace: oOut.assets.lovelace! + 1n,
            }),
          ],
        ]),
      ),
    );
  }

  // Mutant B: steal 1 native token from reserve change into operator change.
  {
    const rOut = coreToTxOutput(claimOutputs.get(reserveOutIdx));
    const oOut = coreToTxOutput(claimOutputs.get(operatorChangeIdx));
    assertPhaseTwoRejects(
      replay.evaluate,
      "reserve native-token theft",
      withOutputs(
        signedTxCbor,
        new Map([
          [
            reserveOutIdx,
            replaceOutputAssets(reserveOutIdx, {
              ...rOut.assets,
              [nativeUnit]: rOut.assets[nativeUnit]! - 1n,
            }),
          ],
          [
            operatorChangeIdx,
            replaceOutputAssets(operatorChangeIdx, {
              ...oOut.assets,
              [nativeUnit]: (oOut.assets[nativeUnit] ?? 0n) + 1n,
            }),
          ],
        ]),
      ),
    );
  }

  // Mutant C: leave accrued_lovelace = 1n on continuing fee_accounts output.
  {
    const fOut = coreToTxOutput(claimOutputs.get(feeAccountOutIdx));
    assertPhaseTwoRejects(
      replay.evaluate,
      "non-zero continuing accrued_lovelace",
      withOutputs(
        signedTxCbor,
        new Map([
          [
            feeAccountOutIdx,
            utxoToCore({
              ...fOut,
              txHash: "00".repeat(32),
              outputIndex: 0,
              datum: SDK.encodeFeeAccountNodeDatum(
                operatorKeyHash,
                "Empty",
                1n,
              ),
            }).output(),
          ],
        ]),
      ),
    );
  }

  // Mutant D: inflate authorized_fee_lovelace by +1 in reserve_observer redeemer.
  {
    const withdrawDataHex = findRedeemerDataCbor(claimTx, {
      tag: CML.RedeemerTag.Reward,
      index: 0n,
    });
    if (withdrawDataHex === undefined) {
      throw new Error("Missing ClaimL2Fees reward redeemer");
    }
    const decoded = Data.from(withdrawDataHex, SDK.ReserveObserverRedeemer);
    if (typeof decoded !== "object" || !("ClaimL2Fees" in decoded)) {
      throw new Error("Expected ClaimL2Fees reserve observer redeemer");
    }
    const inflated = Data.to(
      {
        ClaimL2Fees: {
          ...decoded.ClaimL2Fees,
          authorized_fee_lovelace:
            decoded.ClaimL2Fees.authorized_fee_lovelace + 1n,
        },
      },
      SDK.ReserveObserverRedeemer,
    );
    assertPhaseTwoRejects(
      replay.evaluate,
      "inflated authorized_fee_lovelace redeemer",
      withRedeemer(signedTxCbor, 0n, inflated, CML.RedeemerTag.Reward),
    );
  }

  return claimBody.fee();
};
