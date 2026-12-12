import {
  type ForcedInclusionTxV1,
  type Header,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import type { MintItemNonCanonicalContracts } from "./contracts.js";
import { type MintItemEvidence } from "./mint-item-non-canonical.js";
import {
  findMintItemNonCanonicalBlockEvidence,
  mintItemNonCanonicalDetectionId,
} from "./replay.js";

export const MINT_ITEM_NON_CANONICAL_WORKFLOW =
  "midgard-mint-item-non-canonical-production-workflow-v1" as const;

export const MINT_ITEM_NON_CANONICAL_VIOLATION_ID =
  "mint-item-non-canonical" as const;

export const MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS = Object.freeze({
  step01: "fraudProofMintItemNonCanonical",
  step02: "fraudProofMintItemNonCanonicalStep02",
  step03: "fraudProofMintItemNonCanonicalStep03",
  step04: "fraudProofMintItemNonCanonicalStep04",
  computationThreadMint: "computationThreadMint",
  fraudProofMint: "fraudProofMint",
  phasMembershipWithdraw: "phasMembershipWithdraw",
  fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
} as const);

export type MintItemNonCanonicalReferenceScripts = Readonly<{
  step01: UTxO;
  step02: UTxO;
  step03: UTxO;
  step04: UTxO;
  fieldPreimageCertificateMint: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
  };
}>;

export type ManifestBoundMintItemNonCanonicalConfig = Readonly<{
  schemaVersion: typeof MINT_ITEM_NON_CANONICAL_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: FraudProofWorkflowDeploymentBinding<"mintItemNonCanonical">;
  contracts: MintItemNonCanonicalContracts;
  referenceScripts: MintItemNonCanonicalReferenceScripts;
}>;

export type LoadManifestBoundMintItemNonCanonicalConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: MintItemNonCanonicalReferenceScripts;
}>;

/** The family configuration over a deployment binding already admitted. */
export const createMintItemNonCanonicalBoundConfig = (
  input: Pick<
    LoadManifestBoundMintItemNonCanonicalConfig,
    "lucid" | "signer" | "referenceScripts"
  >,
  binding: FraudProofWorkflowDeploymentBinding<"mintItemNonCanonical">,
): ManifestBoundMintItemNonCanonicalConfig => {
  const localContracts = binding.resolvedContracts.contracts as unknown as {
    readonly mintItemNonCanonical?: MintItemNonCanonicalContracts;
  };
  // bindManifestBoundFamilyWorkflow refused a missing chain, step-count drift and a missing certificate.
  const chain = localContracts.mintItemNonCanonical!;
  const certificate = binding.fieldPreimageCertificate!;
  return Object.freeze({
    schemaVersion: MINT_ITEM_NON_CANONICAL_WORKFLOW,
    lucid: input.lucid,
    signer: input.signer,
    binding,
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

export type MintItemNonCanonicalStage = Readonly<{
  fraudulentBlockOutRef: string;
  fraudProofOutRef?: string;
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
  certificateUtxo?: UTxO;
  validFrom?: bigint;
  validTo?: bigint;
}>;

/**
 * Derives family evidence from L1-bound public retained DA: the finding the
 * classifier selected when its detection id is given, else the first.
 */
export const deriveMintItemNonCanonicalEvidenceFromCanonicalBlock = (
  block: CanonicalBlockEvidence,
  detectionId?: string,
): MintItemEvidence => {
  const findings = findMintItemNonCanonicalBlockEvidence(block);
  if (findings.length === 0)
    throw new Error("mintItemNonCanonical retained DA contains no finding");
  if (detectionId === undefined) return findings[0]!.evidence;
  const selected = findings.filter(
    (finding) => mintItemNonCanonicalDetectionId(finding) === detectionId,
  );
  if (selected.length !== 1)
    throw new Error(
      "mintItemNonCanonical retained DA lacks the selected detection",
    );
  return selected[0]!.evidence;
};

export type MintItemNonCanonicalAuthenticatedSource = Readonly<{
  nativeTxCompactCbor: string;
  witnessSetCompactCbor: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
}>;
