import { deriveMidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type EventKey,
  type FraudProofCatalogueCategoryName,
  RejectionReasonSchema,
} from "@al-ft/midgard-sdk/core";
import {
  encodeProofThreadForcedSourceKey,
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import {
  buildTrieView,
  decodeTransactionMaterial,
  requireProof,
  transactionSourceTrieItem,
} from "../prepare-double-spend.resolve-double-spend-pair.js";
import { parseSubmitStep01TxInclusion } from "../step-support.js";
import {
  buildEventToStepMembershipProof,
  buildForcedTransactionLeafMembershipProof,
  buildIndexedTraceProof,
} from "../transition-trace/witnesses.build-source-membership-proof.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import { createCanonicalFamilyArtifactPort } from "../workflow/manifest-bound-family-recovery.js";
import {
  type ManifestBoundSpendInputSignerMissingConfig,
  type SpendInputSignerMissingAuthenticatedSource,
} from "./authenticated-workflow.create-spend-input-signer-missing-bound-config.js";
import {
  deriveSpendInputSignerMissingEvidenceFromCompleteReplay,
  type SpendInputSignerMissingEvidence,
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
  if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_ACCEPTED) {
    const decoded = await Promise.all(
      block.transactions.map(decodeTransactionMaterial),
    );
    const selected = decoded.find(
      ({ nodeTxId }) => nodeTxId === evidence.subject.transaction_id,
    );
    if (selected === undefined) {
      throw new Error(
        "spendInputSignerMissing accepted subject disappeared from retained DA",
      );
    }
    const trie = await buildTrieView(decoded.map(transactionSourceTrieItem));
    if (
      trie.root !== block.reconstruction.rootData.transactions.phasRoot ||
      trie.root !== block.inclusionRootAuthentication.sourceValuePhasRoot
    ) {
      throw new Error(
        "spendInputSignerMissing accepted source trie differs from authenticated reconstruction",
      );
    }
    const material = deriveMidgardNativeTxFaultEvidenceMaterial(
      Buffer.from(selected.txCbor, "hex"),
    );
    return Object.freeze({
      nativeTxCompactCbor: material.proofSource.compactCbor.toString("hex"),
      witnessSetCompactCbor:
        material.proofSource.witnessSetCompactCbor.toString("hex"),
      acceptedInclusion: parseSubmitStep01TxInclusion({
        nativeTxId: selected.nodeTxId,
        nativeTx: selected.nativeTxCompact,
        nativeTxCompactCbor: selected.nativeCompactCbor,
        l2TransactionSourceCbor: selected.l2TransactionSourceCbor,
        transactionsPhasRoot: trie.root,
        txMembershipProofCbor: await requireProof(
          trie,
          Buffer.from(selected.nodeTxId, "hex"),
          "spendInputSignerMissing accepted transaction",
        ),
      }),
      preState: await subjectEventPreState(block, {
        L2TransactionEventKey: { tx_id: selected.nodeTxId },
      }),
    });
  }
  const forced = block.reconstruction.forcedTransactions.find(
    ({ key, value }) =>
      value.tx_id === evidence.subject.transaction_id &&
      encodeProofThreadForcedSourceKey(key).toString("hex") ===
        evidence.subject.source_key,
  );
  if (forced === undefined || forced.value.verdict === "ForcedTxValid") {
    throw new Error(
      "spendInputSignerMissing forced subject disappeared from retained DA",
    );
  }
  const reason = forced.value.verdict.ForcedTxInvalid.reason;
  if (
    evidence.subject.rejection_reason === null ||
    Data.to(reason as never, RejectionReasonSchema as never) !==
      Data.to(
        evidence.subject.rejection_reason as never,
        RejectionReasonSchema as never,
      )
  ) {
    throw new Error(
      "spendInputSignerMissing forced reason differs from authenticated source",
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
  const eventKey = {
    ForcedTransactionEventKey: { tx_order_id: forced.key },
  } as const;
  return Object.freeze({
    nativeTxCompactCbor: material.proofSource.compactCbor.toString("hex"),
    witnessSetCompactCbor:
      material.proofSource.witnessSetCompactCbor.toString("hex"),
    forcedHeader: block.header,
    forcedMembership: await buildForcedTransactionLeafMembershipProof({
      reconstruction: block.reconstruction,
      eventKey,
    }),
    forcedDirection: 1n,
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
  detectionId: string,
  predecessor: Ledger | undefined,
) => {
  const evidence =
    await deriveSpendInputSignerMissingEvidenceFromCompleteReplay({
      block: canonical,
      predecessor,
    });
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
