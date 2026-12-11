import {
  DaHashPreimageStep02Datum,
  FraudProofComputationThreadStepDatum,
} from "@al-ft/midgard-sdk/fraud-proof";

import { parseSubmitDaHashPreimageTxInclusion } from "../submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
import { DA_HASH_PREIMAGE_COMPLETE_CANONICAL_REPLAY } from "./complete-replay.detect-double-withdraws.js";
import {
  admitDaHashPreimageArtifact,
  type BoundDaHashPreimageTransactionsConfig,
  type DaHashPreimageBuilderSet,
  productionBuilders,
  requiredAction,
  stringField,
  WITNESS_ROLES,
} from "./da-hash-preimage.artifact-input.js";
import { defineLinearFamily } from "./family-definition.family-definition.js";
import { type WorkflowJsonObject } from "./identity.js";
import {
  type LinearFamilyCapturedAction,
  type LinearFamilyTransactionPort,
} from "./linear-family-adapter.js";
import type { FraudProofWorkflowAction } from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import { admitRemovalTransaction } from "./removal-admission.js";
import { workflowStepTransaction } from "./step-transaction.js";
import {
  workflowTransactionInputOutRefs,
  workflowTransactionReferenceInputOutRefs,
} from "./transaction-boundary.js";

const createBoundDaHashPreimageTransactionPort = ({
  config,
  builders,
}: {
  readonly config: BoundDaHashPreimageTransactionsConfig;
  readonly builders: DaHashPreimageBuilderSet;
}): LinearFamilyTransactionPort<"daHashPreimage"> => {
  const capture = async ({
    action,
    artifact,
  }: {
    readonly action: FraudProofWorkflowAction;
    readonly artifact: WorkflowJsonObject;
  }): Promise<LinearFamilyCapturedAction> => {
    const plan = await admitDaHashPreimageArtifact(artifact);
    if (plan.headerHash !== config.headerHash) {
      throw new Error(
        "da-hash-preimage artifact targets a different manifest-bound header",
      );
    }
    const input = requiredAction(action);
    if (input.stage === "init") {
      const transaction = (
        await workflowStepTransaction(
          await builders.init({
            lucid: config.lucid,
            blueprint: config.blueprint,
            deploymentInfo: config.deploymentInfo,
            network: config.network,
            signer: config.signer,
            fraudCategory: "daHashPreimage",
            fraudulentBlockOutRef: stringField(input, "stateQueueBlockOutRef"),
            fraudulentHeaderHash: config.headerHash,
            witnessReferenceScripts: config.referenceScripts.witnesses,
          }),
          "da-hash-preimage init",
        )
      ).transaction;
      return Object.freeze({ transaction });
    }
    if (input.stage === "step_01") {
      const { transaction } = await builders.step01({
        lucid: config.lucid,
        blueprint: config.blueprint,
        deploymentInfo: config.deploymentInfo,
        network: config.network,
        signer: config.signer,
        threadOutRef: stringField(input, "threadOutRef"),
        stateQueueBlockOutRef: stringField(input, "stateQueueBlockOutRef"),
        txInclusion: parseSubmitDaHashPreimageTxInclusion(plan.txInclusion),
        referenceScriptUtxo: config.referenceScripts.steps[0],
        witnessReferenceScripts: config.referenceScripts.witnesses,
      });
      return Object.freeze({ transaction });
    }
    if (input.stage === "step_02") {
      const { transaction } = await builders.step02({
        lucid: config.lucid,
        blueprint: config.blueprint,
        deploymentInfo: config.deploymentInfo,
        network: config.network,
        signer: config.signer,
        threadOutRef: stringField(input, "threadOutRef"),
        referenceScriptUtxo: config.referenceScripts.steps[1],
        witnessReferenceScripts: config.referenceScripts.witnesses,
      });
      return Object.freeze({ transaction });
    }
    if (input.stage === "remove") {
      const nextRemovalOutRef = stringField(input, "nextRemovalOutRef");
      const fraudProofOutRef = stringField(input, "fraudProofOutRef");
      return await admitRemovalTransaction(
        await builders.remove({
          fraudProofOutRef,
          lucid: config.lucid,
          blueprint: config.blueprint,
          deploymentInfo: config.deploymentInfo,
          network: config.network,
          signer: config.signer,
          fraudCategory: "daHashPreimage",
          fraudulentHeaderHash: config.headerHash,
          requireReferenceScripts: true,
          stateQueueMutationLeaseCoordinator:
            config.stateQueueMutationLeaseCoordinator,
          fraudProverRewardLovelace: config.fraudProverRewardLovelace,
        }),
        async (transaction) => {
          if (
            !workflowTransactionInputOutRefs(transaction.signed).includes(
              nextRemovalOutRef,
            )
          ) {
            throw new Error(
              "da-hash-preimage removal does not consume the authenticated next queue input",
            );
          }
          if (
            !workflowTransactionReferenceInputOutRefs(
              transaction.signed,
            ).includes(fraudProofOutRef)
          ) {
            throw new Error(
              "da-hash-preimage removal does not reference the authenticated retained proof token",
            );
          }
        },
      );
    }
    throw new Error(
      `da-hash-preimage workflow action has unsupported stage ${String(input.stage)}`,
    );
  };
  return Object.freeze({
    category: "daHashPreimage",
    prepare: async () => {
      throw new Error(
        "da-hash-preimage requires the authenticated raw-source-leaf evidence route",
      );
    },
    capture,
  });
};

/** Normal DA entries derive their keys. An explicit committed-leaf proof
 * can still use these steps and the transaction port. */
export const DA_HASH_PREIMAGE_FAMILY_DEFINITION = defineLinearFamily({
  category: "daHashPreimage",
  stepDatumSchemas: [
    FraudProofComputationThreadStepDatum,
    DaHashPreimageStep02Datum,
  ],
  witnessRoles: WITNESS_ROLES,
  fieldPreimageCertificate: false,
  replayer: () => DA_HASH_PREIMAGE_COMPLETE_CANONICAL_REPLAY,
  adapter: {
    kind: "linear",
    transactionPort: (context) =>
      createBoundDaHashPreimageTransactionPort({
        config: {
          lucid: context.lucid,
          blueprint: context.binding.blueprint,
          deploymentInfo: context.binding.deploymentInfo,
          network: context.binding.network,
          signer: context.signer,
          headerHash: context.binding.definition.headerHash,
          referenceScripts: context.references,
          stateQueueMutationLeaseCoordinator:
            context.stateQueueMutationLeaseCoordinator,
          fraudProverRewardLovelace: BigInt(
            context.binding.releaseEconomics.policy.fraudProverRewardLovelace,
          ),
        },
        builders: productionBuilders,
      }),
  },
});

/** Narrow builder-injection seam for focused tests; never admit this as ready. */
export const unsafeCreateDaHashPreimageTransactionPortForTest = (input: {
  readonly config: BoundDaHashPreimageTransactionsConfig;
  readonly builders: DaHashPreimageBuilderSet;
}): LinearFamilyTransactionPort<"daHashPreimage"> =>
  createBoundDaHashPreimageTransactionPort(input);
