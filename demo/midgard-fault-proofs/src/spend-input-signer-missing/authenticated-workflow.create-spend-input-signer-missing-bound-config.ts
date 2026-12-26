import {
  type ForcedInclusionTxV1,
  type FraudProofCatalogueCategoryName,
  type Header,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { type SpendInputSignerMissingContracts } from "./contracts.js";
import { type SpendInputSignerMissingEvidence } from "./spend-input-signer-missing.js";
import { type SpendInputSignerPreStateSource } from "./submit-step-01-pre-state.js";
import { type SpendInputSignerStage } from "./workflow.js";

export const SPEND_INPUT_SIGNER_MISSING_WORKFLOW =
  "midgard-spend-input-signer-missing-production-workflow-v1" as const;

export const SPEND_INPUT_SIGNER_MISSING_MANIFEST_CONTRACTS = Object.freeze({
  step01: "fraudProofSpendInputSignerMissing",
  step01PreState: "fraudProofSpendInputSignerMissingStep01PreState",
  step02: "fraudProofSpendInputSignerMissingStep02",
  step03: "fraudProofSpendInputSignerMissingStep03",
  step04: "fraudProofSpendInputSignerMissingStep04",
  computationThreadMint: "computationThreadMint",
  fraudProofMint: "fraudProofMint",
  phasMembershipWithdraw: "phasMembershipWithdraw",
  chunkedVerifyWithdraw: "chunkedVerifyWithdraw",
  fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
} as const);

export type SpendInputSignerMissingReferenceScripts = Readonly<{
  step01: UTxO;
  step01PreState: UTxO;
  step02: UTxO;
  step03: UTxO;
  step04: UTxO;
  fieldPreimageCertificateMint: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
    readonly chunkedVerifyWithdraw: UTxO;
  };
}>;

export type ManifestBoundSpendInputSignerMissingConfig = Readonly<{
  schemaVersion: typeof SPEND_INPUT_SIGNER_MISSING_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: SpendInputSignerMissingDeploymentBinding;
  contracts: SpendInputSignerMissingContracts;
  referenceScripts: SpendInputSignerMissingReferenceScripts;
}>;

export type SpendInputSignerMissingDeploymentBinding = Omit<
  FraudProofWorkflowDeploymentBinding<FraudProofCatalogueCategoryName>,
  "definition"
> &
  Readonly<{
    definition: Omit<
      FraudProofWorkflowDeploymentBinding<FraudProofCatalogueCategoryName>["definition"],
      "category"
    > &
      Readonly<{ category: "spendInputSignerMissing" }>;
  }>;

export type LoadManifestBoundSpendInputSignerMissingConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: SpendInputSignerMissingReferenceScripts;
}>;

export const createSpendInputSignerMissingBoundConfig = (
  input: LoadManifestBoundSpendInputSignerMissingConfig,
  binding: FraudProofWorkflowDeploymentBinding<"spendInputSignerMissing">,
): ManifestBoundSpendInputSignerMissingConfig => {
  const localContracts = binding.resolvedContracts.contracts as unknown as {
    readonly spendInputSignerMissing?: SpendInputSignerMissingContracts;
  };
  // bindManifestBoundFamilyWorkflow refused a missing chain, step-count drift and a missing certificate.
  const chain = localContracts.spendInputSignerMissing!;
  const certificate = binding.fieldPreimageCertificate!;
  return Object.freeze({
    schemaVersion: SPEND_INPUT_SIGNER_MISSING_WORKFLOW,
    lucid: input.lucid,
    signer: input.signer,
    binding: binding as unknown as SpendInputSignerMissingDeploymentBinding,
    contracts: {
      steps: chain.steps,
      computationThread: binding.resolvedContracts.contracts.computationThread,
      fraudProof: binding.resolvedContracts.contracts.fraudProof,
      hubOraclePolicyId: binding.contractEntries.hubOracleMint!.scriptHash,
      stateQueuePolicyId: binding.definition.stateQueue.policyId,
      fieldPreimageCertificatePolicyId: certificate.policyId,
      fieldPreimageCertificateMintingScript: certificate.mintingScript,
    },
    referenceScripts: input.referenceScripts,
  });
};

export type SpendInputSignerMissingStage = Readonly<{
  fraudulentBlockOutRef: string;
  threadOutRef?: string;
  threadUtxo?: UTxO;
  threadToken?: Readonly<{ unit: string; fraudulentHeaderHash: string }>;
  stateQueueBlockOutRef?: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  preState?: SpendInputSignerPreStateSource;
  nativeTxCompactCbor?: string;
  witnessSetCompactCbor?: string;
  publishedCarriageUtxos?: readonly UTxO[];
  publishedProofChunks?: readonly PublishedProofChunk[];
  stagedPreState?: boolean;
  certificateUtxo?: UTxO;
  validFrom?: bigint;
  validTo?: bigint;
}>;

/** Derives the only admissible family evidence from L1-bound public retained DA. */
export type SpendInputSignerMissingAuthenticatedSource = Readonly<{
  nativeTxCompactCbor: string;
  witnessSetCompactCbor: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  /** The subject event's openings under the challenged header. */
  preState: SpendInputSignerPreStateSource;
}>;

/** Complete replay member: scans accepted spends and the exact forced rejection. */
export type SpendInputSignerMissingRuntimeLoader = Readonly<{
  config: LoadManifestBoundSpendInputSignerMissingConfig;
  observe: (identity: string) => Promise<SpendInputSignerStage>;
  resolveStage: (input: {
    readonly action:
      | "submitInit"
      | "submitStep01"
      | "submitStep01PreState"
      | "submitStep02"
      | "submitScan"
      | "submitTerminal"
      | "removeDescendants"
      | "cancel";
    readonly evidence: SpendInputSignerMissingEvidence;
  }) => Promise<SpendInputSignerMissingStage>;
}>;

export const required = <T>(value: T | undefined, label: string): T => {
  if (value === undefined)
    throw new Error(`spendInputSignerMissing missing ${label}`);
  return value;
};
