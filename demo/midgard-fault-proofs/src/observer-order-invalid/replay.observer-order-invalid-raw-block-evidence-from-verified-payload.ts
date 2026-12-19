import {
  decodeMidgardFieldPreimage,
  midgardFieldCommitment,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import {
  type AcceptedTransactionEvidence,
  acceptedTransactionEvidence,
  type AcceptedTransactionSource,
  type AuthenticatedRawTransaction,
} from "../evidence/accepted-transactions.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import {
  acceptedTransactionSubject,
  type DetectionSubject,
  forcedTransactionSubject,
} from "../workflow/detection-subject.js";
import {
  OBSERVER_ORDER_INVALID_FIELD_INDEX,
  type ObserverOrderInvalidEvidence,
  observerOrderInvalidEvidenceCloses,
  prepareObserverOrderInvalidEvidence,
} from "./family.js";

export const OBSERVER_ORDER_INVALID_VIOLATION_ID =
  "observer-order-invalid" as const;

export const OBSERVER_ORDER_INVALID_RAW_EVIDENCE =
  "midgard-observer-order-invalid-raw-evidence-v1" as const;

export type ObserverOrderInvalidReplayDetection = DetectionSubject &
  Readonly<{
    detectionId: string;
    headerHash: string;
    violationId: typeof OBSERVER_ORDER_INVALID_VIOLATION_ID;
    position: bigint;
    transactionId: string;
    /** Any integer the rejection codec admits, as the reason names it. */
    observerIndex: bigint;
    source: "accepted" | "forced";
    direction: "wrongfulAcceptance" | "wrongfulRejection";
    forcedIndex?: number;
  }>;

export type AuthenticatedObserverOrderInvalidRawTransaction =
  AuthenticatedRawTransaction;

export type ObserverOrderInvalidRawBlockEvidence = AcceptedTransactionEvidence &
  Readonly<{ schemaVersion: typeof OBSERVER_ORDER_INVALID_RAW_EVIDENCE }>;

export const observerOrderInvalidRawBlockEvidenceFromVerifiedPayload = async (
  input: AcceptedTransactionSource,
): Promise<ObserverOrderInvalidRawBlockEvidence> =>
  Object.freeze({
    schemaVersion: OBSERVER_ORDER_INVALID_RAW_EVIDENCE,
    ...(await acceptedTransactionEvidence(input)),
  });

const acceptedEvidence = (
  transaction: AuthenticatedObserverOrderInvalidRawTransaction,
  observerIndex: number,
): ObserverOrderInvalidEvidence | null => {
  if (transaction.material.canonical.validity !== "TxIsValid") return null;
  const field =
    transaction.material.fieldPreimages[OBSERVER_ORDER_INVALID_FIELD_INDEX];
  if (field === undefined) return null;
  try {
    const evidence = prepareObserverOrderInvalidEvidence({
      finding: {
        subject: SDKFraudProof.acceptedVerdictSubject(transaction.nodeTxId),
        observerIndex: BigInt(observerIndex),
      },
      fieldPreimage: field,
      committedFieldHashHex: midgardFieldCommitment(field).toString("hex"),
    });
    return observerOrderInvalidEvidenceCloses(evidence) ? evidence : null;
  } catch {
    return null;
  }
};

/** Complete accepted scan in machine order over every authenticated coordinate. */
export const detectObserverOrderInvalidAcceptedRawReplay = (
  block: ObserverOrderInvalidRawBlockEvidence,
): readonly ObserverOrderInvalidReplayDetection[] => {
  const detections: ObserverOrderInvalidReplayDetection[] = [];
  for (const transaction of block.transactions) {
    const field =
      transaction.material.fieldPreimages[OBSERVER_ORDER_INVALID_FIELD_INDEX];
    if (field === undefined) continue;
    let itemCount: number;
    try {
      itemCount = decodeMidgardFieldPreimage(field).length;
    } catch {
      // Field-envelope failures belong to the earlier decoding families.
      continue;
    }
    for (let observerIndex = 1; observerIndex < itemCount; observerIndex += 1) {
      const evidence = acceptedEvidence(transaction, observerIndex);
      if (evidence === null) continue;
      detections.push(
        Object.freeze({
          ...acceptedTransactionSubject(transaction.nodeTxId),
          detectionId: `${OBSERVER_ORDER_INVALID_VIOLATION_ID}:accepted:${transaction.index.toString()}:${transaction.nodeTxId}:${observerIndex.toString()}`,
          headerHash: block.headerHash,
          violationId: OBSERVER_ORDER_INVALID_VIOLATION_ID,
          position: BigInt(transaction.index),
          transactionId: transaction.nodeTxId,
          observerIndex: BigInt(observerIndex),
          source: "accepted",
          direction: "wrongfulAcceptance",
        }),
      );
    }
  }
  return Object.freeze(detections);
};

/** Complete canonical scan of exact wrongful-rejection contradictions. */
export const detectObserverOrderInvalidForcedReplay = (
  block: CanonicalBlockEvidence,
): readonly ObserverOrderInvalidReplayDetection[] => {
  const detections: ObserverOrderInvalidReplayDetection[] = [];
  block.reconstruction.forcedTransactions.forEach(
    (transaction, forcedIndex) => {
      const verdict = transaction.value.verdict;
      if (verdict === "ForcedTxValid") return;
      const reason = verdict.ForcedTxInvalid.reason;
      if (typeof reason === "string" || !("ObserverOrderInvalid" in reason))
        return;
      const observerIndex = reason.ObserverOrderInvalid.observer_index;
      const material = deriveMidgardForcedTxFaultEvidenceMaterial(
        transaction.fullTransactionCbor,
      );
      if (
        material.transactionId.toString("hex") !== transaction.value.tx_id ||
        material.proofSource.compactCbor.toString("hex") !==
          transaction.value.submitted_source.compact_cbor ||
        material.proofSource.witnessSetCompactCbor.toString("hex") !==
          transaction.value.submitted_source.witness_set_compact_cbor ||
        material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
          transaction.value.submitted_source.field_preimage_lengths_cbor
      )
        throw new Error(
          "observerOrderInvalid forced transaction differs from its authenticated leaf",
        );
      const field = material.fieldPreimages[OBSERVER_ORDER_INVALID_FIELD_INDEX];
      if (field === undefined) return;
      const evidence = prepareObserverOrderInvalidEvidence({
        finding: {
          subject: SDKFraudProof.forcedVerdictSubject({
            transactionId: transaction.value.tx_id,
            sourceKey: transaction.key,
            rejectionReason: reason,
          }),
          observerIndex,
        },
        fieldPreimage: field,
        committedFieldHashHex: midgardFieldCommitment(field).toString("hex"),
      });
      if (!observerOrderInvalidEvidenceCloses(evidence)) return;
      detections.push(
        Object.freeze({
          ...forcedTransactionSubject(transaction.key),
          detectionId: `${OBSERVER_ORDER_INVALID_VIOLATION_ID}:forced:${forcedIndex.toString()}:${transaction.value.tx_id}:${observerIndex.toString()}`,
          headerHash: block.headerHash,
          violationId: OBSERVER_ORDER_INVALID_VIOLATION_ID,
          position: BigInt(forcedIndex),
          transactionId: transaction.value.tx_id,
          observerIndex,
          source: "forced",
          direction: "wrongfulRejection",
          forcedIndex,
        }),
      );
    },
  );
  return Object.freeze(detections);
};
