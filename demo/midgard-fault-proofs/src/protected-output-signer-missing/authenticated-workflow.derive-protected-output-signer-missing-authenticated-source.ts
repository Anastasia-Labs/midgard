import { deriveMidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type FraudProofCatalogueCategoryName,
  RejectionReasonSchema,
} from "@al-ft/midgard-sdk/core";
import {
  encodeProofThreadForcedSourceKey,
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
  verdictSubjectIsCanonical,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import {
  buildTrieView,
  decodeTransactionMaterial,
  requireProof,
  transactionSourceTrieItem,
} from "../prepare-double-spend.resolve-double-spend-pair.js";
import { parseSubmitStep01TxInclusion } from "../step-support.js";
import { buildForcedTransactionLeafMembershipProof } from "../transition-trace/witnesses.build-source-membership-proof.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import { createCanonicalFamilyArtifactPort } from "../workflow/manifest-bound-family-recovery.js";
import {
  type ManifestBoundProtectedOutputSignerMissingConfig,
  type ProtectedOutputSignerMissingAuthenticatedSource,
} from "./authenticated-workflow.create-protected-output-signer-missing-bound-config.js";
import {
  detectProtectedOutputSignerMissingCompleteReplay,
  type ProtectedOutputSignerMissingEvidence,
} from "./protected-output-signer-missing.js";
import {
  protectedOutputSignerEvidenceIdentity,
  type ProtectedOutputSignerStage,
} from "./workflow.js";

/** Rebuilds all accepted/forced submitter material from the authenticated block. */
export const deriveProtectedOutputSignerMissingAuthenticatedSource = async ({
  block,
  evidence,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly evidence: ProtectedOutputSignerMissingEvidence;
}): Promise<ProtectedOutputSignerMissingAuthenticatedSource> => {
  if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_ACCEPTED) {
    const decoded = await Promise.all(
      block.transactions.map(decodeTransactionMaterial),
    );
    const selected = decoded.find(
      ({ nodeTxId }) => nodeTxId === evidence.subject.transaction_id,
    );
    if (selected === undefined) {
      throw new Error(
        "protectedOutputSignerMissing accepted subject disappeared from retained DA",
      );
    }
    const trie = await buildTrieView(decoded.map(transactionSourceTrieItem));
    if (
      trie.root !== block.reconstruction.rootData.transactions.phasRoot ||
      trie.root !== block.inclusionRootAuthentication.sourceValuePhasRoot
    ) {
      throw new Error(
        "protectedOutputSignerMissing accepted source trie differs from authenticated reconstruction",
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
          "protectedOutputSignerMissing accepted transaction",
        ),
      }),
    });
  }
  const forced = block.reconstruction.forcedTransactions.find(
    ({ key, value }) =>
      value.tx_id === evidence.subject.transaction_id &&
      encodeProofThreadForcedSourceKey(key).toString("hex") ===
        evidence.subject.source_key,
  );
  if (forced === undefined) {
    throw new Error(
      "protectedOutputSignerMissing forced subject disappeared from retained DA",
    );
  }
  let forcedDirection: bigint;
  if (forced.value.verdict === "ForcedTxValid") {
    if (
      !verdictSubjectIsCanonical(evidence.subject) ||
      evidence.subject.direction !==
        PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE ||
      evidence.subject.rejection_reason !== null
    ) {
      throw new Error(
        "protectedOutputSignerMissing forced verdict differs from authenticated source",
      );
    }
    forcedDirection = PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE;
  } else {
    const reason = forced.value.verdict.ForcedTxInvalid.reason;
    if (
      evidence.subject.direction !==
        PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION ||
      evidence.subject.rejection_reason === null ||
      Data.to(reason as never, RejectionReasonSchema as never) !==
        Data.to(
          evidence.subject.rejection_reason as never,
          RejectionReasonSchema as never,
        )
    ) {
      throw new Error(
        "protectedOutputSignerMissing forced reason differs from authenticated source",
      );
    }
    forcedDirection = PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION;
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
      "protectedOutputSignerMissing forced source material differs from authenticated leaf",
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
    forcedDirection,
  });
};

export const protectedOutputSignerStageFromL1 = (
  stage: Awaited<
    ReturnType<
      FraudProofFamilyL1ObservationPort<FraudProofCatalogueCategoryName>["observe"]
    >
  >["stage"],
): ProtectedOutputSignerStage => {
  switch (stage.kind) {
    case "not_started":
      return "none";
    case "step":
      if (stage.step === 1) return "step01";
      if (stage.step === 2) return "step02";
      if (stage.step === 3) return "scanning";
      if (stage.step === 4) return "terminal";
      throw new Error(
        "protectedOutputSignerMissing L1 stage exceeds four-step topology",
      );
    case "pending":
      throw new Error(
        `protectedOutputSignerMissing L1 stage requires no action: ${stage.reason}`,
      );
    case "proof_token":
      return "proven";
    case "removed":
      return "removed";
  }
};

/** Material re-derived from admitted canonical evidence before durable encoding. */
export const prepareProtectedOutputSignerMissingRecoveryMaterial = async (
  canonical: CanonicalBlockEvidence,
  detectionId: string,
) => {
  const findings = detectProtectedOutputSignerMissingCompleteReplay(canonical);
  const matching = findings.filter(
    (finding) =>
      `protected-output-signer-missing:${protectedOutputSignerEvidenceIdentity(finding)}` ===
      detectionId,
  );
  const evidence =
    matching.length === 1
      ? matching[0]!
      : findings.length === 1
        ? findings[0]!
        : (() => {
            throw new Error(
              "protectedOutputSignerMissing public replay requires one exact finding",
            );
          })();
  const source = await deriveProtectedOutputSignerMissingAuthenticatedSource({
    block: canonical,
    evidence,
  });
  return {
    category: "protectedOutputSignerMissing" as const,
    headerHash: canonical.headerHash,
    detectionId,
    evidence,
    source,
  };
};

export type ProtectedOutputSignerMissingAssemblyRuntime = Readonly<{
  config: ManifestBoundProtectedOutputSignerMissingConfig;
  material: ReturnType<
    typeof createCanonicalFamilyArtifactPort<
      Awaited<
        ReturnType<typeof prepareProtectedOutputSignerMissingRecoveryMaterial>
      >
    >
  >;
}>;
