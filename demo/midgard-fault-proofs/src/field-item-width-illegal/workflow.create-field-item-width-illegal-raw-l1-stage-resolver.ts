import {
  type ForcedInclusionTxV1,
  type Header,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { PROOF_THREAD_SOURCE_KIND_FORCED } from "@al-ft/midgard-sdk/fraud-proof";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type { FaultProofFieldGrammarDeployment } from "../field-grammar-certificate.route-fault-proof-field-grammar.js";
import { requireLinearFaultThreadUtxo } from "../linear-fault-family.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import type { FieldItemWidthIllegalContracts } from "./contracts.js";
import {
  type FieldItemWidthEvidence,
  type FieldItemWidthStage,
} from "./field-item-width-illegal.js";

export const FIELD_ITEM_WIDTH_ILLEGAL_WORKFLOW =
  "midgard-field-item-width-illegal-production-workflow-v1" as const;

export const FIELD_ITEM_WIDTH_ILLEGAL_MANIFEST_CONTRACTS = Object.freeze({
  step01: "fraudProofFieldItemWidthIllegal",
  step02: "fraudProofFieldItemWidthIllegalStep02",
  step03: "fraudProofFieldItemWidthIllegalStep03",
  computationThreadMint: "computationThreadMint",
  fraudProofMint: "fraudProofMint",
  phasMembershipWithdraw: "phasMembershipWithdraw",
  fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
  fieldGrammarCertificateSpend: "fieldGrammarCertificateSpend",
} as const);

export type FieldItemWidthIllegalReferenceScripts = Readonly<{
  step01: UTxO;
  step02: UTxO;
  step03: UTxO;
  fieldPreimageCertificateMint: UTxO;
  fieldGrammarCertificateSpend: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
  };
}>;

export type ManifestBoundFieldItemWidthIllegalConfig = Readonly<{
  schemaVersion: typeof FIELD_ITEM_WIDTH_ILLEGAL_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: FraudProofWorkflowDeploymentBinding<"fieldItemWidthIllegal">;
  contracts: FieldItemWidthIllegalContracts;
  referenceScripts: FieldItemWidthIllegalReferenceScripts;
  /** Step 02 reads the accused item through it past the walked limit. */
  fieldGrammar: FaultProofFieldGrammarDeployment;
}>;

export type LoadManifestBoundFieldItemWidthIllegalConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: FieldItemWidthIllegalReferenceScripts;
}>;

export const createFieldItemWidthIllegalBoundConfig = (
  input: LoadManifestBoundFieldItemWidthIllegalConfig,
  binding: FraudProofWorkflowDeploymentBinding<"fieldItemWidthIllegal">,
  fieldGrammar: FaultProofFieldGrammarDeployment,
): ManifestBoundFieldItemWidthIllegalConfig => {
  // bindManifestBoundFamilyWorkflow refused a missing chain, step-count drift and a missing certificate.
  const chain = binding.resolvedContracts.contracts.fieldItemWidthIllegal!;
  const certificate = binding.fieldPreimageCertificate!;
  return Object.freeze({
    schemaVersion: FIELD_ITEM_WIDTH_ILLEGAL_WORKFLOW,
    lucid: input.lucid,
    signer: input.signer,
    binding,
    contracts: {
      steps: chain.steps as unknown as FieldItemWidthIllegalContracts["steps"],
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

export type FieldItemWidthIllegalStage = Readonly<{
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
  certificateUtxo?: UTxO;
  validFrom?: bigint;
  validTo?: bigint;
}>;

export type FieldItemWidthIllegalAuthenticatedSource = Readonly<{
  nativeTxCompactCbor: string;
  witnessSetCompactCbor: string;
  acceptedInclusion?: SubmitStep01TxInclusion;
  forcedHeader?: Header;
  forcedMembership?: RootMembershipProof<OutputReference, ForcedInclusionTxV1>;
  forcedDirection?: bigint;
}>;

export type FieldItemWidthIllegalRuntimeLoader = Readonly<{
  config: LoadManifestBoundFieldItemWidthIllegalConfig;
  observe: (identity: string) => Promise<FieldItemWidthStage>;
  resolveStage: (input: {
    readonly action:
      | "submitInit"
      | "submitStep01"
      | "submitStep02"
      | "submitStep03"
      | "removeDescendants"
      | "cancel";
    readonly evidence: FieldItemWidthEvidence;
  }) => Promise<FieldItemWidthIllegalStage>;
}>;

export const createFieldItemWidthIllegalRawL1StageResolver =
  ({
    config,
    l1,
    source,
  }: {
    readonly config: ManifestBoundFieldItemWidthIllegalConfig;
    readonly l1: FraudProofFamilyL1ObservationPort<"fieldItemWidthIllegal">;
    readonly source: FieldItemWidthIllegalAuthenticatedSource;
  }): FieldItemWidthIllegalRuntimeLoader["resolveStage"] =>
  async ({ action, evidence }) => {
    const observed = await l1.observe({
      headerHash: config.binding.definition.headerHash,
    });
    const stage = observed.stage;
    if (action === "submitInit") {
      if (stage.kind !== "not_started") {
        throw new Error(
          "fieldItemWidthIllegal init requires raw-L1 not_started",
        );
      }
      return { fraudulentBlockOutRef: stage.stateQueueBlockOutRef };
    }
    if (action === "removeDescendants") {
      if (stage.kind !== "proof_token") {
        throw new Error(
          "fieldItemWidthIllegal removal requires raw-L1 proof token",
        );
      }
      return { fraudulentBlockOutRef: stage.stateQueueBlockOutRef };
    }
    const expectedStep =
      action === "submitStep01" ? 1 : action === "submitStep02" ? 2 : 3;
    if (stage.kind !== "step" || stage.step !== expectedStep) {
      throw new Error(
        `fieldItemWidthIllegal ${action} differs from authenticated raw-L1 stage`,
      );
    }
    const common = {
      fraudulentBlockOutRef: stage.stateQueueBlockOutRef,
      threadOutRef: stage.threadOutRef,
      nativeTxCompactCbor: source.nativeTxCompactCbor,
      witnessSetCompactCbor: source.witnessSetCompactCbor,
    };
    if (action !== "submitStep01") return common;
    if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_FORCED) {
      return {
        ...common,
        forcedHeader: required(
          source.forcedHeader,
          "authenticated forced header",
        ),
        forcedMembership: required(
          source.forcedMembership,
          "authenticated forced membership",
        ),
        forcedDirection: required(
          source.forcedDirection,
          "authenticated forced direction",
        ),
      };
    }
    const thread = await requireLinearFaultThreadUtxo({
      lucid: config.lucid,
      contracts: config.contracts,
      categoryId: config.binding.resolvedContracts.category.categoryId,
      family: "field-item-width-illegal",
      stepIndex: 0,
      threadOutRef: stage.threadOutRef,
    });
    return {
      ...common,
      threadUtxo: thread.threadUtxo,
      threadToken: thread.threadToken,
      stateQueueBlockOutRef: stage.stateQueueBlockOutRef,
      acceptedInclusion: required(
        source.acceptedInclusion,
        "authenticated accepted inclusion",
      ),
    };
  };

export const required = <T>(value: T | undefined, label: string): T => {
  if (value === undefined)
    throw new Error(`fieldItemWidthIllegal missing ${label}`);
  return value;
};
