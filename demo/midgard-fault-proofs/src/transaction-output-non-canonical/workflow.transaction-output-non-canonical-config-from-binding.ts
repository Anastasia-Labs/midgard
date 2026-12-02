import {
  type ForcedInclusionTxV1,
  type Header,
  type OutputReference,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";

import type { FaultProofFieldGrammarDeployment } from "../field-grammar-certificate.route-fault-proof-field-grammar.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { type SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.assert-deployment-info-matches-manifest.js";
import { type TransactionOutputNonCanonicalContracts } from "./contracts.js";

export const TRANSACTION_OUTPUT_NON_CANONICAL_WORKFLOW =
  "midgard-transaction-output-non-canonical-production-workflow-v1" as const;

export const TRANSACTION_OUTPUT_NON_CANONICAL_VIOLATION_ID =
  "transaction-output-non-canonical" as const;

export const TRANSACTION_OUTPUT_NON_CANONICAL_MANIFEST_CONTRACTS =
  Object.freeze({
    step01: "fraudProofTransactionOutputNonCanonical",
    step02: "fraudProofTransactionOutputNonCanonicalStep02",
    step03: "fraudProofTransactionOutputNonCanonicalStep03",
    step03Datum: "fraudProofTransactionOutputNonCanonicalStep03Datum",
    step04: "fraudProofTransactionOutputNonCanonicalStep04",
    computationThreadMint: "computationThreadMint",
    fraudProofMint: "fraudProofMint",
    phasMembershipWithdraw: "phasMembershipWithdraw",
    fieldPreimageCertificateMint: "fieldPreimageCertificateMint",
    fieldGrammarCertificateSpend: "fieldGrammarCertificateSpend",
  } as const);

export type TransactionOutputNonCanonicalReferenceScripts = Readonly<{
  step01: UTxO;
  step02: UTxO;
  step03: UTxO;
  step03Datum: UTxO;
  step04: UTxO;
  fieldPreimageCertificateMint: UTxO;
  fieldGrammarCertificateSpend: UTxO;
  witnesses: FaultProofWitnessReferenceScripts & {
    readonly computationThreadMint: UTxO;
    readonly fraudProofMint: UTxO;
    readonly phasMembershipWithdraw: UTxO;
  };
}>;

export type ManifestBoundTransactionOutputNonCanonicalConfig = Readonly<{
  schemaVersion: typeof TRANSACTION_OUTPUT_NON_CANONICAL_WORKFLOW;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  binding: FraudProofWorkflowDeploymentBinding<"transactionOutputNonCanonical">;
  contracts: TransactionOutputNonCanonicalContracts;
  referenceScripts: TransactionOutputNonCanonicalReferenceScripts;
  /** Step 02 reads the accused output through it past the walked limit. */
  fieldGrammar: FaultProofFieldGrammarDeployment;
}>;

export type LoadManifestBoundTransactionOutputNonCanonicalConfig = Readonly<{
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  manifest: unknown;
  blueprintJson: string;
  deploymentInfo: unknown;
  headerHash: string;
  referenceScripts: TransactionOutputNonCanonicalReferenceScripts;
}>;

export const transactionOutputNonCanonicalConfigFromBinding = (input: {
  binding: FraudProofWorkflowDeploymentBinding<"transactionOutputNonCanonical">;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  referenceScripts: TransactionOutputNonCanonicalReferenceScripts;
  fieldGrammar: FaultProofFieldGrammarDeployment;
}): ManifestBoundTransactionOutputNonCanonicalConfig => {
  const { binding } = input;
  const localContracts = binding.resolvedContracts.contracts as unknown as {
    readonly transactionOutputNonCanonical?: TransactionOutputNonCanonicalContracts;
  };
  // bindManifestBoundFamilyWorkflow refused a missing chain, step-count drift and a missing certificate.
  const chain = localContracts.transactionOutputNonCanonical!;
  const certificate = binding.fieldPreimageCertificate!;
  return Object.freeze({
    schemaVersion: TRANSACTION_OUTPUT_NON_CANONICAL_WORKFLOW,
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
    fieldGrammar: input.fieldGrammar,
  });
};

export type TransactionOutputNonCanonicalStage = Readonly<{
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
