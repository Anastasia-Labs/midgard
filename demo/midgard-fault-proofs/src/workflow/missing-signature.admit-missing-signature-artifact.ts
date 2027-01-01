import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  decodeAddressWitnessPreimage,
  MISSING_SIGNATURE_VIOLATION_ID,
  missingSignatureRequiredSignerIsPresent,
} from "@al-ft/midgard-sdk/fraud-proof";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";

import {
  admitCanonicalEvidenceForProofBuild,
  type CanonicalEvidenceBuilderInput,
} from "../evidence/prepare-from-evidence.js";
import type { MissingSignatureContracts } from "../missing-signature/contracts.js";
import {
  admitMissingSignatureForcedArtifact,
  missingSignatureForcedArtifact,
} from "../missing-signature/forced-artifact.js";
import { buildMissingSignatureInit } from "../missing-signature/submit-missing-signature-init.js";
import { buildMissingSignatureStep01 } from "../missing-signature/submit-missing-signature-step-01.js";
import { buildMissingSignatureStep02 } from "../missing-signature/submit-missing-signature-step-02.js";
import { buildMissingSignatureStep04 } from "../missing-signature/submit-missing-signature-step-04.submit-missing-signature-step04.js";
import {
  MISSING_SIGNATURE_WRONGFUL_REJECTION_VIOLATION_ID,
  prepareMissingSignatureWrongfulRejection,
} from "../missing-signature/wrongful-rejection.js";
import type { PreparedTxInclusionJson } from "../prepare-double-spend.encode-l2-transaction-source-value.js";
import { requireTransactionsRootMatch } from "../prepare-double-spend.prepare-double-spend-from-transactions.js";
import {
  buildTrieView,
  decodeTransactionMaterial,
  requireProof,
  transactionSourceTrieItem,
} from "../prepare-double-spend.resolve-double-spend-pair.js";
import { buildRemoveFraudulentBlock } from "../remove-fraudulent-block.build-remove-fraudulent-block.js";
import type { StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.remove-fraudulent-block-explicit-category.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { parseSubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { CanonicalBlockClassification } from "./classification.js";
import { type FraudProofWorkflowDeploymentBinding } from "./deployment-manifest-binding.js";
import { normalizeWorkflowJson, type WorkflowJsonObject } from "./identity.js";
import {
  type AdmittedMissingSignatureArtifact,
  MISSING_SIGNATURE_ARTIFACT,
  type MissingSignatureArtifact,
  parseArtifact,
  signerHashes,
  witnessSetCompact,
} from "./missing-signature.parse-artifact.js";
import { HEX_28, HEX_32 } from "./native-index-artifact.js";
import { type FraudProofWorkflowAction } from "./orchestrator.js";
import { plainRecord } from "./plain-record.js";

/**
 * Re-authenticates every durable byte, rebuilds the counted transaction root
 * and MPF proof, and confirms the accused signer has no valid witness.
 */
export const admitMissingSignatureArtifact = async (
  value: unknown,
): Promise<AdmittedMissingSignatureArtifact> => {
  const artifact = parseArtifact(value);
  const decoded = await Promise.all(
    artifact.transactions.map(decodeTransactionMaterial),
  );
  const selected = decoded[artifact.selectedTransactionIndex];
  if (selected === undefined) {
    throw new Error("missing-signature artifact selected no transaction");
  }
  const requiredSignerHashes = signerHashes(
    selected.nativeTx.body.requiredSignersPreimageCbor,
    `transaction ${selected.nodeTxId} required_signers`,
  );
  const accused = requiredSignerHashes[artifact.accusedRequiredSignerIndex];
  if (accused !== artifact.accusedRequiredSignerHash) {
    throw new Error(
      "missing-signature artifact accused ordinal differs from the committed required-signer list",
    );
  }
  const addrTxWits = decodeAddressWitnessPreimage(
    selected.nativeTx.witnessSet.addrTxWitsPreimageCbor,
  );
  await ledgerEd25519SignatureReady();
  if (
    missingSignatureRequiredSignerIsPresent({
      signerHash: accused,
      txId: selected.nodeTxId,
      addrTxWits,
    })
  ) {
    throw new Error(
      "missing-signature artifact accused key has a valid witness in the committed witness field",
    );
  }
  const trie = await buildTrieView(decoded.map(transactionSourceTrieItem));
  await requireTransactionsRootMatch({
    sourceRoot: trie.root,
    expectedTransactionsRoot: artifact.committedTransactionsRoot,
    count: BigInt(decoded.length),
  });
  const txInclusion: PreparedTxInclusionJson = Object.freeze({
    nativeTxId: selected.nodeTxId,
    nativeTx: selected.nativeTxCompact,
    nativeTxCompactCbor: selected.nativeCompactCbor,
    l2TransactionSourceCbor: selected.l2TransactionSourceCbor,
    transactionsPhasRoot: trie.root,
    txMembershipProofCbor: await requireProof(
      trie,
      transactionSourceTrieItem(selected).key,
      "missing-signature transaction",
    ),
  });
  return Object.freeze({
    artifact,
    txInclusion: parseSubmitStep01TxInclusion(txInclusion),
    nativeTxCompactCbor: selected.nativeCompactCbor,
    requiredSignerHashes: Object.freeze([...requiredSignerHashes]),
    addrTxWits: Object.freeze([...addrTxWits]),
    witnessSetCompact: Object.freeze(
      witnessSetCompact(selected.nativeTx.witnessSet),
    ),
    accusedRequiredSignerIndex: BigInt(artifact.accusedRequiredSignerIndex),
  });
};

const selectedDetection = (
  classification: Extract<
    CanonicalBlockClassification,
    { readonly decision: "fault_detected" }
  > & { readonly category: "missingSignature" },
): Readonly<{
  transactionIndex: number;
  signerIndex: number;
  txId: string;
  signerHash: string;
}> => {
  const [violationId, transaction, signer, txId, signerHash, ...surplus] =
    classification.selected.detectionId.split(":");
  if (
    violationId !== MISSING_SIGNATURE_VIOLATION_ID ||
    surplus.length !== 0 ||
    !/^(?:0|[1-9][0-9]*)$/u.test(transaction ?? "") ||
    !/^(?:0|[1-9][0-9]*)$/u.test(signer ?? "") ||
    !HEX_32.test(txId ?? "") ||
    !HEX_28.test(signerHash ?? "")
  ) {
    throw new Error(
      "missing-signature classification has a malformed identity",
    );
  }
  const transactionIndex = Number(transaction);
  const signerIndex = Number(signer);
  if (
    !Number.isSafeInteger(transactionIndex) ||
    !Number.isSafeInteger(signerIndex) ||
    classification.selected.position !== BigInt(transactionIndex)
  ) {
    throw new Error("missing-signature classification has invalid ordinals");
  }
  return {
    transactionIndex,
    signerIndex,
    txId: txId!,
    signerHash: signerHash!,
  };
};

export const prepareMissingSignatureArtifact = async ({
  evidence,
  classification,
}: CanonicalEvidenceBuilderInput & {
  readonly classification: Extract<
    CanonicalBlockClassification,
    { readonly decision: "fault_detected" }
  > & { readonly category: "missingSignature" };
}): Promise<MissingSignatureArtifact> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  if (
    classification.headerHash !== admitted.headerHash ||
    classification.selected.violationId !== MISSING_SIGNATURE_VIOLATION_ID
  ) {
    throw new Error(
      "missing-signature classification differs from canonical evidence",
    );
  }
  const selected = selectedDetection(classification);
  const transactions = admitted.transactions.map((transaction) => ({
    nodeTxId: transaction.nodeTxId,
    txCbor: transaction.txCbor,
    l2TransactionSourceCbor: transaction.l2TransactionSourceCbor,
  }));
  if (transactions[selected.transactionIndex]?.nodeTxId !== selected.txId) {
    throw new Error(
      "missing-signature classification transaction differs from committed evidence",
    );
  }
  const artifact = normalizeWorkflowJson({
    schemaVersion: MISSING_SIGNATURE_ARTIFACT,
    headerHash: admitted.headerHash,
    committedTransactionsRoot: admitted.expectedTransactionsRoot,
    selectedTransactionIndex: selected.transactionIndex,
    accusedRequiredSignerIndex: selected.signerIndex,
    accusedRequiredSignerHash: selected.signerHash,
    transactions,
  }) as MissingSignatureArtifact;
  await admitMissingSignatureArtifact(artifact);
  return Object.freeze(artifact);
};

export type MissingSignatureWorkflowReferenceScripts = Readonly<{
  steps: readonly [UTxO, UTxO, UTxO];
  fieldPreimageCertificateMint?: UTxO;
  forced?: Readonly<{ bind: UTxO; signer: UTxO; witness: UTxO }>;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
  };
  fieldCertificates?: Readonly<{
    step02?: UTxO;
    step04?: UTxO;
    forcedSigner?: UTxO;
    forcedWitness?: UTxO;
  }>;
}>;

export type BoundMissingSignatureTransactionsConfig = Readonly<{
  lucid: LucidEvolution;
  blueprint: unknown;
  network: FraudProofWorkflowDeploymentBinding<"missingSignature">["network"];
  signer: ResolvedProverSigner;
  headerHash: string;
  contracts: MissingSignatureContracts;
  category: FraudProofWorkflowDeploymentBinding<"missingSignature">["resolvedContracts"]["category"];
  catalogue: FraudProofWorkflowDeploymentBinding<"missingSignature">["catalogue"];
  referenceScripts: MissingSignatureWorkflowReferenceScripts;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  fraudProverRewardLovelace: bigint;
  deploymentInfo: unknown;
}>;

export type MissingSignatureBuilderSet = Readonly<{
  init: typeof buildMissingSignatureInit;
  step01: typeof buildMissingSignatureStep01;
  step02: typeof buildMissingSignatureStep02;
  step04: typeof buildMissingSignatureStep04;
  remove: typeof buildRemoveFraudulentBlock;
}>;

export const productionBuilders: MissingSignatureBuilderSet = Object.freeze({
  init: buildMissingSignatureInit,
  step01: buildMissingSignatureStep01,
  step02: buildMissingSignatureStep02,
  step04: buildMissingSignatureStep04,
  remove: buildRemoveFraudulentBlock,
});

export const requiredAction = (
  action: FraudProofWorkflowAction,
): Readonly<Record<string, unknown>> => {
  const input = plainRecord(action.input, "missing-signature workflow action");
  if (
    input.schemaVersion !== "midgard-production-missing-signature-action-v1" ||
    input.category !== "missingSignature" ||
    typeof input.stage !== "string"
  ) {
    throw new Error("missing-signature workflow action changed identity");
  }
  return input;
};

export const stringField = (
  input: Readonly<Record<string, unknown>>,
  name: string,
): string => {
  const value = input[name];
  if (typeof value !== "string") {
    throw new Error(`missing-signature workflow action omitted ${name}`);
  }
  return value;
};

export const prepareMissingSignatureWorkflowArtifact = async (
  input: Parameters<typeof prepareMissingSignatureArtifact>[0],
): Promise<WorkflowJsonObject> => {
  if (
    input.classification.selected.violationId !==
    MISSING_SIGNATURE_WRONGFUL_REJECTION_VIOLATION_ID
  )
    return prepareMissingSignatureArtifact(input);
  admitCanonicalEvidenceForProofBuild(input.evidence);
  const prepared = await prepareMissingSignatureWrongfulRejection({
    block: input.evidence,
  });
  if (
    prepared.headerHash !== input.classification.headerHash ||
    prepared.detectionId !== input.classification.selected.detectionId
  )
    throw new Error(
      "missingSignature: forced classification differs from authenticated evidence",
    );
  const artifact = missingSignatureForcedArtifact(
    prepared,
    input.evidence.reconstruction.forcedTransactions[
      prepared.forcedIndex
    ]!.fullTransactionCbor.toString("hex"),
  );
  await admitMissingSignatureForcedArtifact(artifact);
  return artifact;
};
