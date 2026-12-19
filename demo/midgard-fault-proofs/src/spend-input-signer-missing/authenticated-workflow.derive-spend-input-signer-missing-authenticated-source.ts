import {
  computeMidgardNativeTxId,
  decodeMidgardInputFieldPreimage,
  decodeMidgardNativeTxWithProofSource,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  encodeL2TransactionSource,
  type EventKey,
  type FraudProofCatalogueCategoryName,
} from "@al-ft/midgard-sdk/core";
import {
  bindExactVerdictSubjectReason,
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
  verdictSubjectIsCanonical,
} from "@al-ft/midgard-sdk/fraud-proof";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import {
  nativeTxFromCoreCompact,
  parseSubmitStep01TxInclusion,
} from "../step-support.js";
import { keyValuePhasProofCbor } from "../transition-trace/phas.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  buildEventToStepMembershipProof,
  buildForcedTransactionLeafMembershipProof,
  buildIndexedTraceProof,
} from "../transition-trace/witnesses.build-source-membership-proof.js";
import type { CanonicalViolationDetection } from "../workflow/classification.js";
import { verdictDetectionSubject } from "../workflow/detection-subject.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import { createCanonicalFamilyArtifactPort } from "../workflow/manifest-bound-family-recovery.js";
import {
  type ManifestBoundSpendInputSignerMissingConfig,
  type SpendInputSignerMissingAuthenticatedSource,
} from "./authenticated-workflow.create-spend-input-signer-missing-bound-config.js";
import {
  detectSpendInputSignerMissingEvent,
  type SpendInputSignerMissingEvidence,
  spendInputSignerReplayEvent,
} from "./spend-input-signer-missing.js";
import { type SpendInputSignerPreStateSource } from "./submit-step-01-pre-state.js";
import { type SpendInputSignerStage } from "./workflow.js";

/** The subject event's event-to-step entry and the transition step that
 * applies it, opened under the challenged header. */
const subjectEventPreState = async (
  block: CanonicalBlockEvidence,
  eventKey: EventKey,
): Promise<SpendInputSignerPreStateSource> => {
  const eventMembership = await buildEventToStepMembershipProof({
    reconstruction: block.reconstruction,
    eventKey,
  });
  return {
    header: block.header,
    eventMembership,
    stepMembership: await buildIndexedTraceProof({
      reconstruction: block.reconstruction,
      stepIndex: eventMembership.value.step_index,
    }),
  };
};

/** Rebuilds all accepted/forced submitter material from the authenticated block. */
export const deriveSpendInputSignerMissingAuthenticatedSource = async ({
  block,
  evidence,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly evidence: SpendInputSignerMissingEvidence;
}): Promise<SpendInputSignerMissingAuthenticatedSource> => {
  const { subjectEventKeyCbors } = verdictDetectionSubject(evidence.subject);
  const event = block.reconstruction.sourceEventsByFingerprint.get(
    subjectEventKeyCbors[0]!,
  );
  if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_ACCEPTED) {
    const txId = evidence.subject.transaction_id;
    if (
      event?.phase !== "L2Transaction" ||
      event.entry.fullTransactionCbor.toString("hex") !==
        evidence.canonicalTransactionCborHex
    )
      throw new Error(
        "spendInputSignerMissing accepted subject changed in retained DA",
      );
    const { tx, proofSource } = decodeMidgardNativeTxWithProofSource(
      event.entry.fullTransactionCbor,
    );
    decodeMidgardInputFieldPreimage(tx.body.referenceInputsPreimageCbor);
    const key = computeMidgardNativeTxId(tx);
    const value = encodeL2TransactionSource(key, proofSource);
    const { phasRoot, count, entries } =
      block.reconstruction.rootData.transactions;
    if (
      key.toString("hex") !== txId ||
      phasRoot !== block.inclusionRootAuthentication.sourceValuePhasRoot
    )
      throw new Error(
        "spendInputSignerMissing accepted source differs from authenticated reconstruction",
      );
    const proof = await keyValuePhasProofCbor(
      { root: phasRoot, count, entries },
      key,
      value,
    );
    const nativeTxCompactCbor = proofSource.compactCbor.toString("hex");
    return Object.freeze({
      nativeTxCompactCbor,
      witnessSetCompactCbor: proofSource.witnessSetCompactCbor.toString("hex"),
      acceptedInclusion: parseSubmitStep01TxInclusion({
        nativeTxId: txId,
        nativeTx: nativeTxFromCoreCompact(tx.compact),
        nativeTxCompactCbor,
        l2TransactionSourceCbor: value.toString("hex"),
        transactionsPhasRoot: phasRoot,
        txMembershipProofCbor: proof.toString("hex"),
      }),
      preState: await subjectEventPreState(block, event.eventKey),
    });
  }
  if (
    event?.phase !== "ForcedTransaction" ||
    event.entry.keyBytes.toString("hex") !== evidence.subject.source_key ||
    event.entry.value.tx_id !== evidence.subject.transaction_id
  )
    throw new Error(
      "spendInputSignerMissing forced subject disappeared from retained DA",
    );
  const { entry: forced, eventKey } = event;
  if (forced.value.verdict === "ForcedTxValid") {
    if (
      !verdictSubjectIsCanonical(evidence.subject) ||
      evidence.subject.rejection_reason !== null
    )
      throw new Error(
        "spendInputSignerMissing forced verdict differs from authenticated source",
      );
  } else {
    bindExactVerdictSubjectReason(
      evidence.subject,
      forced.value.verdict.ForcedTxInvalid.reason,
    );
  }
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(
    forced.fullTransactionCbor,
  );
  if (
    material.proofSource.compactCbor.toString("hex") !==
      forced.value.submitted_source.compact_cbor ||
    material.proofSource.witnessSetCompactCbor.toString("hex") !==
      forced.value.submitted_source.witness_set_compact_cbor ||
    material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
      forced.value.submitted_source.field_preimage_lengths_cbor
  ) {
    throw new Error(
      "spendInputSignerMissing forced source material differs from authenticated leaf",
    );
  }
  return Object.freeze({
    nativeTxCompactCbor: material.proofSource.compactCbor.toString("hex"),
    witnessSetCompactCbor:
      material.proofSource.witnessSetCompactCbor.toString("hex"),
    forcedHeader: block.header,
    forcedMembership: await buildForcedTransactionLeafMembershipProof({
      reconstruction: block.reconstruction,
      eventKey,
    }),
    preState: await subjectEventPreState(block, eventKey),
  });
};

export const spendInputSignerStageFromL1 = (
  stage: Awaited<
    ReturnType<
      FraudProofFamilyL1ObservationPort<FraudProofCatalogueCategoryName>["observe"]
    >
  >["stage"],
): SpendInputSignerStage => {
  switch (stage.kind) {
    case "not_started":
      return "none";
    case "step":
      if (stage.step === 1) return "step01";
      if (stage.step === 2) return "step01PreState";
      if (stage.step === 3) return "step02";
      if (stage.step === 4) return "scanning";
      if (stage.step === 5) return "terminal";
      throw new Error(
        "spendInputSignerMissing L1 stage exceeds five-step topology",
      );
    case "pending":
      throw new Error(
        `spendInputSignerMissing L1 stage requires no action: ${stage.reason}`,
      );
    case "proof_token":
      return "proven";
    case "removed":
      return "removed";
  }
};

/** Material re-derived from admitted canonical evidence before durable encoding. */
export const prepareSpendInputSignerMissingRecoveryMaterial = async (
  canonical: CanonicalBlockEvidence,
  selected: CanonicalViolationDetection,
  predecessor: Ledger | undefined,
) => {
  const { position, frontier, detectionId } = selected;
  const entry =
    frontier === "accepted"
      ? canonical.reconstruction.transactions[Number(position)]
      : frontier === "forced"
        ? canonical.reconstruction.forcedTransactions[Number(position)]
        : undefined;
  const event = entry && spendInputSignerReplayEvent(entry);
  if (
    !event ||
    selected.violationId !== "spend-input-signer-missing" ||
    selected.headerHash !== canonical.headerHash ||
    selected.subjectEventKeyCbors.length !== 1 ||
    selected.subjectEventKeyCbors[0] !== eventKeyFingerprint(event.eventKey)
  )
    throw new Error(
      "spendInputSignerMissing classification changed source event",
    );
  const matches = await detectSpendInputSignerMissingEvent({
    block: canonical,
    predecessor,
    event,
    detectionId,
  });
  if (matches.length !== 1)
    throw new Error("spendInputSignerMissing classification changed detection");
  const evidence = matches[0]!;
  const source = await deriveSpendInputSignerMissingAuthenticatedSource({
    block: canonical,
    evidence,
  });
  return {
    category: "spendInputSignerMissing" as const,
    headerHash: canonical.headerHash,
    detectionId,
    evidence,
    source,
  };
};

export type SpendInputSignerMissingAssemblyRuntime = Readonly<{
  config: ManifestBoundSpendInputSignerMissingConfig;
  material: ReturnType<
    typeof createCanonicalFamilyArtifactPort<
      Awaited<ReturnType<typeof prepareSpendInputSignerMissingRecoveryMaterial>>
    >
  >;
}>;
