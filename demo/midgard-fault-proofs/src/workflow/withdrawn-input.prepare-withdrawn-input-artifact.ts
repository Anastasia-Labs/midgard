import { WithdrawalSourceMembershipProof } from "@al-ft/midgard-sdk/core";
import { committedWithdrawalKeyBytes } from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type LucidEvolution } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { prepareWithdrawnInputFromCanonicalEvidence } from "../prepare-withdrawn-input.js";
import { type StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { WithdrawnInputContracts } from "../withdrawn-input/contracts.js";
import type { CanonicalBlockClassification } from "./classification.js";
import type { FraudProofWorkflowDeploymentBinding } from "./deployment-manifest-binding.js";
import {
  CHUNKED_VERIFY_WITNESS_ROLES,
  type FieldPreimageCertificateBinding,
  type LinearFamilyAssemblyContext,
  type LinearFamilyReferenceScripts,
} from "./family-definition.family-adapter-arm.js";
import { normalizeWorkflowJson } from "./identity.js";
import { exactArtifactRecord } from "./native-index-artifact.js";
import { type FraudProofWorkflowAction } from "./orchestrator.js";
import {
  admitWithdrawnInputArtifact,
  selectedIdentity,
  WITHDRAWN_INPUT_ARTIFACT,
  type WithdrawnInputArtifact,
} from "./withdrawn-input.admit-withdrawn-input-artifact.js";

export const prepareWithdrawnInputArtifact = async ({
  evidence,
  classification,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly classification: Extract<
    CanonicalBlockClassification,
    { readonly decision: "fault_detected" }
  >;
}): Promise<WithdrawnInputArtifact> => {
  if (classification.headerHash !== evidence.headerHash) {
    throw new Error("withdrawn-input classification changed header");
  }
  const selected = selectedIdentity(classification);
  const prepared = await prepareWithdrawnInputFromCanonicalEvidence({
    evidence,
    badTxId: selected.txId,
    badInputIndex: selected.badInputIndex,
  });
  const selectedKey = committedWithdrawalKeyBytes(prepared.withdrawalId);
  const selectedWithdrawal =
    evidence.reconstruction.withdrawals[selected.withdrawalIndex];
  if (
    selectedWithdrawal === undefined ||
    committedWithdrawalKeyBytes(selectedWithdrawal.key) !==
      selected.withdrawalKey ||
    selectedKey !== selected.withdrawalKey ||
    prepared.badTxInclusion.nativeTxId !== selected.txId
  ) {
    throw new Error("withdrawn-input selected public evidence changed");
  }
  const artifact = normalizeWorkflowJson({
    schemaVersion: WITHDRAWN_INPUT_ARTIFACT,
    headerHash: evidence.headerHash,
    detectionId: classification.selected.detectionId,
    position: selected.position,
    tx: {
      nativeTxId: prepared.badTxInclusion.nativeTxId,
      nativeTxCompactCbor: prepared.badTxInclusion.nativeTxCompactCbor,
      l2TransactionSourceCbor: prepared.badTxInclusion.l2TransactionSourceCbor,
      transactionsPhasRoot: prepared.badTxInclusion.transactionsPhasRoot,
      txMembershipProofCbor: prepared.badTxInclusion.txMembershipProofCbor,
    },
    spendInputs: prepared.spendInputs.map((input) => ({
      tx_id: input.tx_id,
      output_index: input.output_index.toString(),
    })),
    badInputIndex: prepared.badInputIndex,
    withdrawalIndex: selected.withdrawalIndex,
    withdrawalMembershipCbor: Data.to(
      prepared.withdrawalMembership,
      WithdrawalSourceMembershipProof,
    ),
  }) as WithdrawnInputArtifact;
  await admitWithdrawnInputArtifact(artifact);
  return Object.freeze(artifact);
};

export const WITNESS_ROLES = CHUNKED_VERIFY_WITNESS_ROLES;

export type WithdrawnInputWorkflowReferenceScripts =
  LinearFamilyReferenceScripts<
    "withdrawnInput",
    (typeof WITNESS_ROLES)[number],
    true
  >;

export type AssemblyContext = LinearFamilyAssemblyContext<
  "withdrawnInput",
  (typeof WITNESS_ROLES)[number],
  true
>;

export type BoundConfig = Readonly<{
  lucid: LucidEvolution;
  blueprint: unknown;
  deploymentInfo: unknown;
  network: FraudProofWorkflowDeploymentBinding<"withdrawnInput">["network"];
  signer: ResolvedProverSigner;
  headerHash: string;
  contracts: WithdrawnInputContracts;
  category: FraudProofWorkflowDeploymentBinding<"withdrawnInput">["resolvedContracts"]["category"];
  catalogue: FraudProofWorkflowDeploymentBinding<"withdrawnInput">["catalogue"];
  referenceScripts: WithdrawnInputWorkflowReferenceScripts;
  certificate: FieldPreimageCertificateBinding;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  fraudProverRewardLovelace: bigint;
}>;

export const actionInput = (action: FraudProofWorkflowAction) => {
  const input = exactArtifactRecord(
    action.input,
    Object.keys(action.input),
    "withdrawn-input action",
  );
  if (
    input.schemaVersion !== "midgard-production-linear-family-action-v1" ||
    input.category !== "withdrawnInput" ||
    typeof input.stage !== "string"
  ) {
    throw new Error("withdrawn-input action identity changed");
  }
  return input;
};
