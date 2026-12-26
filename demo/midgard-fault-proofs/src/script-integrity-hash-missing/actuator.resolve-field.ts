import { decodeMidgardNativeTxCompact } from "@al-ft/midgard-core";
import { decodeMidgardForcedTxCompact } from "@al-ft/midgard-core/codec/forced";
import type { NativeTxWitnessSetCompact } from "@al-ft/midgard-sdk/core";
import type { FieldOpening } from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  type LucidEvolution,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";

import { type FaultProofTurn } from "../fault-proof-turn.js";
import { resolveFaultProofFieldPreimageCertificate } from "../field-opening.certify-fault-proof-field-carriage.js";
import type { FaultProofFieldOpeningPlan } from "../field-opening.plan-fault-proof-field-opening.js";
import {
  faultProofFieldOpening,
  resolveFaultProofFieldCarriagePublications,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import type { StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { FraudProofWorkflowDeploymentBinding } from "../workflow/deployment-manifest-binding.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import { workflowStepTransaction } from "../workflow/step-transaction.js";
import { type LocallyEvaluatedTransaction } from "../workflow/transaction-boundary.js";
import { type AdmittedScriptIntegrityHashMissingArtifact } from "./artifact.js";
import type { ScriptIntegrityHashMissingContracts } from "./contracts.js";
import { scriptIntegrityHashMissingUsesDirectNonEmptyHash } from "./family.js";
import { ScriptIntegrityStepDatums } from "./schemas.js";
import { scriptIntegrityHashMissingUsesDirectRoute } from "./staged-plan.js";
import {
  buildScriptIntegrityHashMissingStep03Direct,
  buildScriptIntegrityHashMissingStep03DirectNonEmptyHash,
} from "./submit-direct.js";

export type ScriptIntegrityHashMissingWorkflowReferenceScripts = Readonly<{
  steps: readonly [UTxO, UTxO, UTxO, UTxO, UTxO, UTxO, UTxO];
  witnesses: Required<FaultProofWitnessReferenceScripts>;
  fieldPreimageCertificateMint: UTxO;
}>;

export type BoundScriptIntegrityHashMissingActuatorConfig = Readonly<{
  binding: FraudProofWorkflowDeploymentBinding<"scriptIntegrityHashMissing">;
  lucid: LucidEvolution;
  signer: ResolvedProverSigner;
  contracts: ScriptIntegrityHashMissingContracts;
  references: ScriptIntegrityHashMissingWorkflowReferenceScripts;
  lease: StateQueueMutationLeaseCoordinator;
}>;

export const txWitnessSetHash = (
  compactCbor: string,
  source: "normal" | "forced",
): string =>
  Buffer.from(
    (source === "forced"
      ? decodeMidgardForcedTxCompact
      : decodeMidgardNativeTxCompact)(Buffer.from(compactCbor, "hex"))
      .transactionWitnessSetHash,
  ).toString("hex");

export const resolveField = async (
  config: BoundScriptIntegrityHashMissingActuatorConfig,
  planned: FaultProofFieldOpeningPlan,
  materials: ProofMaterialsAccess,
) => {
  const publications = await resolveFaultProofFieldCarriagePublications({
    materials,
    lucid: config.lucid,
    publisherAddress: config.signer.proofMaterialsAddress,
    planned,
  });
  if (publications === undefined)
    throw new Error(
      "scriptIntegrityHashMissing field publications disappeared",
    );
  const certificate = await resolveFaultProofFieldPreimageCertificate({
    lucid: config.lucid,
    network: config.binding.network,
    planned,
    certificatePolicyId: config.contracts.fieldPreimageCertificatePolicyId,
  });
  if (planned.plan.tier === "Certified" && certificate === undefined)
    throw new Error("scriptIntegrityHashMissing certificate disappeared");
  return Object.freeze({
    carriage: Object.freeze([
      ...publications,
      ...(certificate === undefined ? [] : [certificate]),
    ]),
    /** The opening, resolved against the builder's final reference inputs. */
    opening: (ctx: RedeemerContext): FieldOpening =>
      faultProofFieldOpening({
        planned,
        referenceInputs: ctx.referenceInputs,
        certificatePolicyId: config.contracts.fieldPreimageCertificatePolicyId,
        label: `scriptIntegrityHashMissing field ${planned.fieldIndex.toString()} opening`,
      }),
  });
};

export const threadDatum = async (
  config: BoundScriptIntegrityHashMissingActuatorConfig,
  outRef: string,
  ordinal: 4 | 5 | 6,
) => {
  const [txHash, output] = outRef.split("#");
  const [utxo] = await config.lucid.utxosByOutRef([
    { txHash: txHash!, outputIndex: Number(output) },
  ]);
  if (utxo?.datum === undefined || utxo.datum === null)
    throw new Error("scriptIntegrityHashMissing cursor datum disappeared");
  return Data.from(
    utxo.datum,
    ScriptIntegrityStepDatums[ordinal - 1] as never,
  ) as unknown as {
    fraud_prover: string;
    data: Record<string, unknown>;
  };
};

export const phaseHash = (
  state: { data: Record<string, unknown> },
  phase: "ScriptGrammar" | "ScriptScan" | "RedeemerGrammar",
): string => {
  const selected = (state.data.phase as Record<string, unknown> | undefined)?.[
    phase
  ] as Record<string, unknown> | undefined;
  if (typeof selected?.checkpoint_hash !== "string")
    throw new Error(`scriptIntegrityHashMissing expected ${phase} cursor`);
  return selected.checkpoint_hash;
};

export const captured = async (
  built: FaultProofTurn<{ readonly transaction: LocallyEvaluatedTransaction }>,
  label: string,
) =>
  Object.freeze({
    transaction: (await workflowStepTransaction(built, label)).transaction,
  });

export const directNonEmptyHash = (
  admitted: Pick<AdmittedScriptIntegrityHashMissingArtifact, "evidence">,
): boolean =>
  scriptIntegrityHashMissingUsesDirectNonEmptyHash(admitted.evidence);

export const direct = (
  admitted: Pick<
    AdmittedScriptIntegrityHashMissingArtifact,
    "evidence" | "staged"
  >,
): boolean =>
  admitted.staged !== null &&
  scriptIntegrityHashMissingUsesDirectRoute({
    scriptItemCount: admitted.staged.scriptItems.length,
    redeemerItemCount: admitted.staged.redeemerItems.length,
    fieldBytes:
      Buffer.from(admitted.evidence.scriptWitnessesPreimageCbor, "hex").length +
      Buffer.from(admitted.evidence.redeemersPreimageCbor, "hex").length,
  });

export const requireStaged = (
  admitted: AdmittedScriptIntegrityHashMissingArtifact,
) => {
  if (
    admitted.staged === null ||
    admitted.scriptPlan === null ||
    admitted.redeemerPlan === null
  )
    throw new Error(
      "scriptIntegrityHashMissing DirectNonEmptyHash does not use staged plans",
    );
  return {
    staged: admitted.staged,
    scriptPlan: admitted.scriptPlan,
    redeemerPlan: admitted.redeemerPlan,
  };
};

export const buildDirectStep03 = async ({
  config,
  admitted,
  categoryId,
  threadOutRef,
  witnessSet,
}: {
  readonly config: BoundScriptIntegrityHashMissingActuatorConfig;
  readonly admitted: AdmittedScriptIntegrityHashMissingArtifact;
  readonly categoryId: string;
  readonly threadOutRef: string;
  readonly witnessSet: NativeTxWitnessSetCompact;
}) =>
  directNonEmptyHash(admitted)
    ? await buildScriptIntegrityHashMissingStep03DirectNonEmptyHash({
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId,
        signer: config.signer,
        threadOutRef,
        evidence: admitted.evidence,
        nativeTxCompactCbor: admitted.evidence.nativeTxCompactCbor,
        referenceScriptUtxo: config.references.steps[2],
      })
    : await buildScriptIntegrityHashMissingStep03Direct({
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId,
        signer: config.signer,
        threadOutRef,
        evidence: admitted.evidence,
        nativeTxCompactCbor: admitted.evidence.nativeTxCompactCbor,
        witnessSet,
        referenceScriptUtxo: config.references.steps[2],
      });
