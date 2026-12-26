import {
  type ForcedInclusionTxV1,
  type FraudProofCatalogueCategoryName,
  type Header,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type { FaultProofFieldGrammarDeployment } from "../field-grammar-certificate.route-fault-proof-field-grammar.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { type ProtectedOutputSignerMissingContracts } from "./contracts.js";
import { type ProtectedOutputSignerMissingEvidence } from "./protected-output-signer-missing.js";
import { type ProtectedOutputSignerStage } from "./workflow.js";

export const PROTECTED_OUTPUT_SIGNER_MISSING_WORKFLOW =
  "midgard-protected-output-signer-missing-production-workflow-v1" as const;

export const PROTECTED_OUTPUT_SIGNER_MISSING_MANIFEST_CONTRACTS = Object.freeze(
  {
    step01: "fraudProofProtectedOutputSignerMissing",
    step02: "fraudProofProtectedOutputSignerMissingStep02",
    step03: "fraudProofProtectedOutputSignerMissingStep03",
    step04: "fraudProofProtectedOutputSignerMissingStep04",
    computationThreadMint: "computationThreadMint",
    fraudProofMint: "fraudProofMint",
    phasMembershipWithdraw: "phasMembershipWithdraw",
    chunkedVerifyWithdraw: "chunkedVerifyWithdraw",
    fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
    fieldGrammarCertificateSpend: "fieldGrammarCertificateSpend",
  } as const,
);

export type ProtectedOutputSignerMissingReferenceScripts = Readonly<{
  step01: UTxO;
  step02: UTxO;
  step03: UTxO;
  step04: UTxO;
  fieldPreimageCertificateMint: UTxO;
  fieldGrammarCertificateSpend: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
    readonly chunkedVerifyWithdraw: UTxO;
  };
}>;

export type ManifestBoundProtectedOutputSignerMissingConfig = Readonly<{
  schemaVersion: typeof PROTECTED_OUTPUT_SIGNER_MISSING_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: ProtectedOutputSignerMissingDeploymentBinding;
  contracts: ProtectedOutputSignerMissingContracts;
  referenceScripts: ProtectedOutputSignerMissingReferenceScripts;
  /** Step 02 reads the accused output through it past the walked limit. */
  fieldGrammar: FaultProofFieldGrammarDeployment;
}>;

export type ProtectedOutputSignerMissingDeploymentBinding = Omit<
  FraudProofWorkflowDeploymentBinding<FraudProofCatalogueCategoryName>,
  "definition"
> &
  Readonly<{
    definition: Omit<
      FraudProofWorkflowDeploymentBinding<FraudProofCatalogueCategoryName>["definition"],
      "category"
    > &
      Readonly<{ category: "protectedOutputSignerMissing" }>;
  }>;

export type LoadManifestBoundProtectedOutputSignerMissingConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: ProtectedOutputSignerMissingReferenceScripts;
}>;

export const createProtectedOutputSignerMissingBoundConfig = (
  input: LoadManifestBoundProtectedOutputSignerMissingConfig,
  binding: FraudProofWorkflowDeploymentBinding<"protectedOutputSignerMissing">,
  fieldGrammar: FaultProofFieldGrammarDeployment,
): ManifestBoundProtectedOutputSignerMissingConfig => {
  const localContracts = binding.resolvedContracts.contracts as unknown as {
    readonly protectedOutputSignerMissing?: ProtectedOutputSignerMissingContracts;
  };
  // bindManifestBoundFamilyWorkflow refused a missing chain, step-count drift and a missing certificate.
  const chain = localContracts.protectedOutputSignerMissing!;
  const certificate = binding.fieldPreimageCertificate!;
  return Object.freeze({
    schemaVersion: PROTECTED_OUTPUT_SIGNER_MISSING_WORKFLOW,
    lucid: input.lucid,
    signer: input.signer,
    binding:
      binding as unknown as ProtectedOutputSignerMissingDeploymentBinding,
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
    fieldGrammar,
  });
};

export type ProtectedOutputSignerMissingStage = Readonly<{
  fraudulentBlockOutRef: string;
  threadOutRef?: string;
  threadUtxo?: UTxO;
  threadToken?: Readonly<{ unit: string; fraudulentHeaderHash: string }>;
  stateQueueBlockOutRef?: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
  nativeTxCompactCbor?: string;
  witnessSetCompactCbor?: string;
  publishedCarriageUtxos?: readonly UTxO[];
  publishedProofChunks?: readonly PublishedProofChunk[];
  certificateUtxo?: UTxO;
  validFrom?: bigint;
  validTo?: bigint;
}>;

/** Derives the only admissible family evidence from L1-bound public retained DA. */
export type ProtectedOutputSignerMissingAuthenticatedSource = Readonly<{
  nativeTxCompactCbor: string;
  witnessSetCompactCbor: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
}>;

/** Complete replay member: scans every accepted field-2 output and exact forced reason. */
export type ProtectedOutputSignerMissingRuntimeLoader = Readonly<{
  config: LoadManifestBoundProtectedOutputSignerMissingConfig;
  observe: (identity: string) => Promise<ProtectedOutputSignerStage>;
  resolveStage: (input: {
    readonly action:
      | "submitInit"
      | "submitStep01"
      | "submitStep02"
      | "submitScan"
      | "submitTerminal"
      | "removeDescendants"
      | "cancel";
    readonly evidence: ProtectedOutputSignerMissingEvidence;
  }) => Promise<ProtectedOutputSignerMissingStage>;
}>;

export const required = <T>(value: T | undefined, label: string): T => {
  if (value === undefined)
    throw new Error(`protectedOutputSignerMissing missing ${label}`);
  return value;
};
