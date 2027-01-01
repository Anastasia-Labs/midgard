import type { LucidEvolution } from "@lucid-evolution/lucid";

import type { FaultProofFieldGrammarDeployment } from "../field-grammar-certificate.js";
import { witnessSetCompactCborOfL2Source } from "../field-opening.certify-fault-proof-field-carriage.js";
import { REFERENCE_INPUT_NO_IDX_SUBJECT } from "../input-no-idx-subject.js";
import type { StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { buildInit } from "../submit-init.submit-init.js";
import { buildNoIdxStep01 } from "../submit-input-no-idx-step-01.js";
import { buildNoIdxStep03 } from "../submit-input-no-idx-step-03.js";
import { buildReferenceInputNoIdxStep02 } from "../submit-reference-input-no-idx-step-02.submit-reference-input-no-idx-step02.js";
import { buildReferenceInputNoIdxStep04 } from "../submit-reference-input-no-idx-step-04.submit-reference-input-no-idx-step04.js";
import type { FraudProofWorkflowDeploymentBinding } from "./deployment-manifest-binding.js";
import type { FieldPreimageCertificateBinding } from "./family-definition.js";
import { fieldFamilyPort } from "./field-family-port.js";
import { type LinearFamilyTransactionPort } from "./linear-family-adapter.js";
import { exactArtifactRecord } from "./native-index-artifact.js";
import type { FraudProofWorkflowAction } from "./orchestrator.js";
import { resolveDirectFirstProofChunks } from "./proof-chunk-prerequisite.route-action-identity.js";
import { proofMaterialsAccess } from "./proof-materials-view.js";
import {
  admitReferenceInputNoIdxArtifact,
  type AssemblyContext,
  prepareReferenceInputNoIdxArtifact,
  type ReferenceInputNoIdxWorkflowReferenceScripts,
} from "./reference-input-no-idx.admit-reference-input-no-idx-artifact.js";
import { workflowStepTransaction } from "./step-transaction.js";

type BoundConfig = Readonly<{
  lucid: LucidEvolution;
  blueprint: unknown;
  deploymentInfo: unknown;
  network: FraudProofWorkflowDeploymentBinding<"referenceInputNoIdx">["network"];
  signer: ResolvedProverSigner;
  headerHash: string;
  referenceScripts: ReferenceInputNoIdxWorkflowReferenceScripts;
  certificate: FieldPreimageCertificateBinding;
  /** Step 04 counts the producer's outputs through it past the walked limit. */
  fieldGrammar: FaultProofFieldGrammarDeployment;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  fraudProverRewardLovelace: bigint;
}>;

export const actionInput = (
  action: FraudProofWorkflowAction,
): Readonly<Record<string, unknown>> => {
  const input = exactArtifactRecord(
    action.input,
    Object.keys(action.input),
    "reference-input-no-idx workflow action",
  );
  if (
    input.schemaVersion !== "midgard-production-linear-family-action-v1" ||
    input.category !== "referenceInputNoIdx" ||
    typeof input.stage !== "string"
  ) {
    throw new Error("reference-input-no-idx workflow action changed identity");
  }
  return input;
};

const { stringField, resolveField, captureRemoval } = fieldFamilyPort({
  category: "referenceInputNoIdx",
  name: "reference-input-no-idx",
});

export const createTransactionPort = (
  config: BoundConfig,
): LinearFamilyTransactionPort<"referenceInputNoIdx"> => ({
  category: "referenceInputNoIdx",
  prepare: async ({ evidence, classification }) =>
    await prepareReferenceInputNoIdxArtifact({
      evidence,
      classification,
    }),
  capture: async ({ action, artifact, holder }) => {
    const materials = proofMaterialsAccess({
      signer: config.signer,
      lucid: config.lucid,
      holder,
    });
    const admitted = admitReferenceInputNoIdxArtifact(
      artifact,
      config.signer.paymentKeyHash,
    );
    if (admitted.artifact.headerHash !== config.headerHash) {
      throw new Error(
        "reference-input-no-idx artifact changed manifest-bound header",
      );
    }
    const input = actionInput(action);
    if (input.stage === "init") {
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await buildInit({
              lucid: config.lucid,
              blueprint: config.blueprint,
              deploymentInfo: config.deploymentInfo,
              network: config.network,
              signer: config.signer,
              fraudCategory: "referenceInputNoIdx",
              fraudulentBlockOutRef: stringField(
                input,
                "stateQueueBlockOutRef",
              ),
              fraudulentHeaderHash: config.headerHash,
              witnessReferenceScripts: config.referenceScripts.witnesses,
            }),
            "reference-input-no-idx buildInit",
          )
        ).transaction,
      });
    }
    if (input.stage === "step_01" || input.stage === "step_03") {
      const stepIndex = input.stage === "step_01" ? 0 : 2;
      const inclusion =
        input.stage === "step_01"
          ? admitted.badInclusion
          : admitted.producingInclusion;
      const proofCbor =
        input.stage === "step_01"
          ? admitted.artifact.badTx.txMembershipProofCbor
          : admitted.artifact.producingTx.txMembershipProofCbor;
      const chunks = await resolveDirectFirstProofChunks({
        action,
        address: config.signer.proofMaterialsAddress,
        proofCbor,
      });
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await (async () => {
              const common = {
                lucid: config.lucid,
                blueprint: config.blueprint,
                deploymentInfo: config.deploymentInfo,
                network: config.network,
                signer: config.signer,
                threadOutRef: stringField(input, "threadOutRef"),
                stateQueueBlockOutRef: stringField(
                  input,
                  "stateQueueBlockOutRef",
                ),
                txInclusion: inclusion,
                publishedProofChunks: chunks,
                referenceScriptUtxo: config.referenceScripts.steps[stepIndex],
                witnessReferenceScripts: config.referenceScripts.witnesses,
              } as const;
              if (input.stage === "step_01") {
                return await buildNoIdxStep01({
                  subject: REFERENCE_INPUT_NO_IDX_SUBJECT,
                  ...common,
                });
              } else {
                return await buildNoIdxStep03({
                  subject: REFERENCE_INPUT_NO_IDX_SUBJECT,
                  ...common,
                });
              }
            })(),
            `reference-input-no-idx ${input.stage}`,
          )
        ).transaction,
      });
    }
    if (input.stage === "step_02" || input.stage === "step_04") {
      const stepIndex = input.stage === "step_02" ? 1 : 3;
      const plan =
        input.stage === "step_02"
          ? admitted.referenceInputFieldPlan
          : admitted.outputFieldPlan;
      const carriage = await resolveField(config, plan, materials);
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await (async () => {
              const common = {
                lucid: config.lucid,
                blueprint: config.blueprint,
                deploymentInfo: config.deploymentInfo,
                network: config.network,
                signer: config.signer,
                threadOutRef: stringField(input, "threadOutRef"),
                publishedCarriageUtxos: carriage.publications,
                ...(carriage.certificate === undefined
                  ? {}
                  : { certificateUtxo: carriage.certificate }),
                referenceScriptUtxo: config.referenceScripts.steps[stepIndex],
              } as const;
              if (input.stage === "step_02") {
                return await buildReferenceInputNoIdxStep02({
                  materials,
                  ...common,
                  referenceInputsPreimage: admitted.referenceInputs,
                  nativeTxCompactCbor:
                    admitted.artifact.badTx.nativeTxCompactCbor,
                });
              } else {
                return await buildReferenceInputNoIdxStep04({
                  materials,
                  ...common,
                  outputsPreimage: admitted.outputs,
                  nativeTxCompactCbor:
                    admitted.artifact.producingTx.nativeTxCompactCbor,
                  witnessSetCompactCbor: witnessSetCompactCborOfL2Source(
                    admitted.artifact.producingTx.l2TransactionSourceCbor,
                  ),
                  witnessReferenceScripts: config.referenceScripts.witnesses,
                  fieldGrammar: config.fieldGrammar,
                });
              }
            })(),
            `reference-input-no-idx ${input.stage}`,
          )
        ).transaction,
      });
    }
    if (input.stage === "remove") {
      return await captureRemoval(config, input);
    }
    throw new Error(
      `reference-input-no-idx action has unsupported stage ${String(input.stage)}`,
    );
  },
});

export const fieldPreimageCertificate = (context: AssemblyContext) => ({
  policyId: context.certificate.policyId,
  mintingScript: context.certificate.mintingScript,
  referenceScriptUtxo: context.references.fieldPreimageCertificateMint,
});
