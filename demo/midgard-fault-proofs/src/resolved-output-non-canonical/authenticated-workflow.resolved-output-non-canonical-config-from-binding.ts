import {
  type EventToStepMembershipProof,
  type ForcedInclusionTxV1,
  type Header,
  type IndexedTraceProof,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import type { ResolvedOutputNonCanonicalContracts } from "./contracts.js";

export const RESOLVED_OUTPUT_NON_CANONICAL_WORKFLOW =
  "midgard-resolved-output-non-canonical-production-workflow-v1" as const;

export const RESOLVED_OUTPUT_NON_CANONICAL_MANIFEST_CONTRACTS = Object.freeze({
  step01: "fraudProofResolvedOutputNonCanonical",
  step01PreState: "fraudProofResolvedOutputNonCanonicalStep01PreState",
  step02: "fraudProofResolvedOutputNonCanonicalStep02",
  step03: "fraudProofResolvedOutputNonCanonicalStep03",
  step04: "fraudProofResolvedOutputNonCanonicalStep04",
  step04Datum: "fraudProofResolvedOutputNonCanonicalStep04Datum",
  step05: "fraudProofResolvedOutputNonCanonicalStep05",
  computationThreadMint: "computationThreadMint",
  fraudProofMint: "fraudProofMint",
  phasMembershipWithdraw: "phasMembershipWithdraw",
  fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
} as const);

export type ResolvedOutputNonCanonicalReferenceScripts = Readonly<{
  step01: UTxO;
  step01PreState: UTxO;
  step02: UTxO;
  step03: UTxO;
  step04: UTxO;
  step04Datum: UTxO;
  step05: UTxO;
  fieldPreimageCertificateMint: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
  };
}>;

export type ManifestBoundResolvedOutputNonCanonicalConfig = Readonly<{
  schemaVersion: typeof RESOLVED_OUTPUT_NON_CANONICAL_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: FraudProofWorkflowDeploymentBinding<"resolvedOutputNonCanonical">;
  contracts: ResolvedOutputNonCanonicalContracts;
  referenceScripts: ResolvedOutputNonCanonicalReferenceScripts;
}>;

export type LoadManifestBoundResolvedOutputNonCanonicalConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: ResolvedOutputNonCanonicalReferenceScripts;
}>;

export const resolvedOutputNonCanonicalConfigFromBinding = (input: {
  binding: FraudProofWorkflowDeploymentBinding<"resolvedOutputNonCanonical">;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  referenceScripts: ResolvedOutputNonCanonicalReferenceScripts;
}): ManifestBoundResolvedOutputNonCanonicalConfig => {
  const { binding, referenceScripts } = input;
  const localContracts = binding.resolvedContracts.contracts as unknown as {
    readonly resolvedOutputNonCanonical?: ResolvedOutputNonCanonicalContracts;
  };
  const chain = localContracts.resolvedOutputNonCanonical;
  const certificate = binding.fieldPreimageCertificate;
  if (chain === undefined || chain.steps.length !== 7) {
    throw new Error(
      "resolvedOutputNonCanonical deployment changed its seven-step topology",
    );
  }
  if (certificate === null) {
    throw new Error(
      "resolvedOutputNonCanonical deployment omitted field-preimage certificate",
    );
  }
  return Object.freeze({
    schemaVersion: RESOLVED_OUTPUT_NON_CANONICAL_WORKFLOW,
    lucid: input.lucid,
    signer: input.signer,
    binding,
    contracts: {
      steps: chain.steps.map((step, index) => ({
        ...step,
        blueprintTitle: [
          "fraud_proofs/resolved_output_non_canonical/step_01.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_02.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_03.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_04.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_04_datum.main.spend",
          "fraud_proofs/resolved_output_non_canonical/step_05.main.spend",
        ][index]!,
        referenceOutRef: [
          referenceScripts.step01,
          referenceScripts.step01PreState,
          referenceScripts.step02,
          referenceScripts.step03,
          referenceScripts.step04,
          referenceScripts.step04Datum,
          referenceScripts.step05,
        ][index]!.txHash.concat(
          "#",
          [
            referenceScripts.step01,
            referenceScripts.step01PreState,
            referenceScripts.step02,
            referenceScripts.step03,
            referenceScripts.step04,
            referenceScripts.step04Datum,
            referenceScripts.step05,
          ][index]!.outputIndex.toString(),
        ),
      })) as unknown as ResolvedOutputNonCanonicalContracts["steps"],
      computationThread: binding.resolvedContracts.contracts.computationThread,
      fraudProof: binding.resolvedContracts.contracts.fraudProof,
      hubOraclePolicyId: binding.contractEntries.hubOracleMint!.scriptHash,
      stateQueuePolicyId: binding.definition.stateQueue.policyId,
      fieldPreimageCertificatePolicyId: certificate.policyId,
      fieldPreimageCertificateMintingScript: certificate.mintingScript,
    },
    referenceScripts,
  });
};

export type ResolvedOutputNonCanonicalStage = Readonly<{
  fraudulentBlockOutRef: string;
  threadOutRef?: string;
  threadUtxo?: UTxO;
  threadToken?: Readonly<{ unit: string; fraudulentHeaderHash: string }>;
  stateQueueBlockOutRef?: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
  preState?: ResolvedOutputPreStateMaterial;
  nativeTxCompactCbor?: string;
  witnessSetCompactCbor?: string;
  publishedCarriageUtxos?: readonly UTxO[];
  certificateUtxo?: UTxO;
  validFrom?: bigint;
  validTo?: bigint;
}>;

/** The challenged header and the openings of the subject's own event and its
 * transition step under that header's roots: the step's pre-state root is
 * the ledger the selected input resolves against. */
export type ResolvedOutputPreStateMaterial = Readonly<{
  header: Header;
  eventMembership: EventToStepMembershipProof;
  stepMembership: IndexedTraceProof;
}>;

/** Derives the only admissible family evidence from L1-bound public retained DA. */
export type ResolvedOutputNonCanonicalAuthenticatedSource = Readonly<{
  nativeTxCompactCbor: string;
  witnessSetCompactCbor: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
  preState?: ResolvedOutputPreStateMaterial;
}>;
