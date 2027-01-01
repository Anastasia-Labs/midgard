import { isDeepStrictEqual } from "node:util";

import { decodeMidgardNativeTxCanonicalFields } from "@al-ft/midgard-core/codec";
import {
  computeMidgardForcedTxProofCommitment,
  deriveMidgardForcedTxFaultEvidenceMaterial,
} from "@al-ft/midgard-core/codec/forced";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import type { NativeBlockEventVerdict } from "@al-ft/midgard-validation/native-validator";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { blockFault, ReplayLocalFault } from "../block-replay.faults.js";
import type { BlockReplayMaterial } from "../replayed-ledger.js";
import { transactionOutputTerminal } from "../transaction-output-non-canonical/transaction-output-non-canonical.js";
import type { DecodedForcedTransactionEntry } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import { forcedVerdictForRejection } from "./forced-rejection-reason.js";
/** A forced leaf is keyed by order. Bind the submitted bytes to the L1 order
 * before accepting execution or a rejection at the committed coordinate. */
export const openForcedOrder = (
  entry: DecodedForcedTransactionEntry,
  datum: string,
) => {
  const order = Data.from(datum, SDKUsers.TxOrderDatum).event.tx;
  const { transactionId, proofSource, canonical } =
    deriveMidgardForcedTxFaultEvidenceMaterial(entry.fullTransactionCbor);
  // Reconstruction already authenticated the DA preimage against the
  // source leaf, including the witness set and all field lengths.
  if (
    order.tx_id !== entry.value.tx_id ||
    !isDeepStrictEqual(order.submitted_source, entry.value.submitted_source) ||
    order.transaction_commitment !==
      computeMidgardForcedTxProofCommitment(proofSource).toString("hex")
  )
    throw blockFault("Forced transaction differs from its L1 order");

  const items = decodeMidgardNativeTxCanonicalFields(canonical);
  return {
    sourceKind: "forced" as const,
    forced: entry,
    expectedTxId: transactionId,
    txCbor: entry.fullTransactionCbor,
    fee: entry.fee,
    spends: items[0]!,
    references: items[1]!,
    created: items[2]!,
    redeemerCount: items[8]!.length,
  };
};

export const verifyForcedVerdict = async (
  entry: DecodedForcedTransactionEntry,
  created: readonly Buffer[],
  verdict: NativeBlockEventVerdict,
  material: BlockReplayMaterial,
) => {
  if (
    !verdict.ok &&
    (verdict.cekUnavailable ||
      verdict.rejection.code === RejectCodes.PlutusEvaluationUnavailable)
  ) {
    throw new ReplayLocalFault({
      held: true,
      message: "Forced order evaluation unavailable",
      cause: verdict.cekUnavailable ?? verdict.rejection,
    });
  }
  const claimed = entry.value.verdict;
  if (
    verdict.ok !== (claimed === "ForcedTxValid") ||
    (!verdict.ok &&
      !isDeepStrictEqual(claimed, forcedVerdictForRejection(verdict.rejection)))
  )
    throw blockFault("Forced verdict differs from native replay");

  // Forced submissions skip normal admission caps. Their creations must
  // still have a canonical output opening for the transition proof.
  if (
    verdict.ok &&
    created.some((item) => transactionOutputTerminal(item) === undefined)
  )
    throw blockFault("Accepted forced output failed the ledger output scan");
  await Effect.runPromise(
    material.verifyForcedSource({
      source: [
        entry.keyBytes.toString("hex"),
        entry.valueBytes.toString("hex"),
      ],
      canonicalTransactionCbor: entry.fullTransactionCbor,
      ...(!verdict.ok ? { rejection: verdict.rejection } : {}),
    }),
  );
};
