import {
  FraudProofComputationThreadStepDatum,
  WithdrawnInputStep02Datum,
  WithdrawnInputStep03Datum,
} from "@al-ft/midgard-sdk/fraud-proof";

import { witnessSetCompactCborOfL2Source } from "../field-opening.certify-fault-proof-field-carriage.js";
import type { WithdrawnInputContracts } from "../withdrawn-input/contracts.js";
import { buildWithdrawnInputInit } from "../withdrawn-input/submit-withdrawn-input-init.js";
import { buildWithdrawnInputStep01 } from "../withdrawn-input/submit-withdrawn-input-step-01.js";
import { buildWithdrawnInputStep02 } from "../withdrawn-input/submit-withdrawn-input-step-02.js";
import { buildWithdrawnInputStep03 } from "../withdrawn-input/submit-withdrawn-input-step-03.js";
import { WITHDRAWN_INPUT_COMPLETE_CANONICAL_REPLAY } from "./complete-replay.create-complete-canonical-replay-union.js";
import { defineLinearFamily } from "./family-definition.family-definition.js";
import type { FieldCarriageRequirement } from "./field-carriage-prerequisite.js";
import { fieldFamilyPort } from "./field-family-port.js";
import { type LinearFamilyTransactionPort } from "./linear-family-adapter.js";
import {
  admitNativeInclusionArtifact,
  exactArtifactRecord,
} from "./native-index-artifact.js";
import { resolveDirectFirstProofChunks } from "./proof-chunk-prerequisite.route-action-identity.js";
import { proofMaterialsAccess } from "./proof-materials-view.js";
import { workflowStepTransaction } from "./step-transaction.js";
import { admitWithdrawnInputArtifact } from "./withdrawn-input.admit-withdrawn-input-artifact.js";
import {
  actionInput,
  type AssemblyContext,
  type BoundConfig,
  prepareWithdrawnInputArtifact,
  WITNESS_ROLES,
} from "./withdrawn-input.prepare-withdrawn-input-artifact.js";

const { stringField, resolveField, captureRemoval } = fieldFamilyPort({
  category: "withdrawnInput",
  name: "withdrawn-input",
});

const createTransactionPort = (
  config: BoundConfig,
): LinearFamilyTransactionPort<"withdrawnInput"> => ({
  category: "withdrawnInput",
  prepare: async ({ evidence, classification }) =>
    await prepareWithdrawnInputArtifact({
      evidence,
      classification,
    }),
  capture: async ({ action, artifact, holder }) => {
    const materials = proofMaterialsAccess({
      signer: config.signer,
      lucid: config.lucid,
      holder,
    });
    const admitted = await admitWithdrawnInputArtifact(
      artifact,
      config.signer.paymentKeyHash,
    );
    if (admitted.artifact.headerHash !== config.headerHash) {
      throw new Error("withdrawn-input artifact changed header");
    }
    const input = actionInput(action);
    if (input.stage === "init") {
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await buildWithdrawnInputInit({
              lucid: config.lucid,
              blueprint: config.blueprint,
              network: config.network,
              contracts: config.contracts,
              category: config.category,
              catalogue: config.catalogue,
              signer: config.signer,
              fraudulentBlockOutRef: stringField(
                input,
                "stateQueueBlockOutRef",
              ),
              fraudulentHeaderHash: config.headerHash,
              witnessReferenceScripts: config.referenceScripts.witnesses,
            }),
            "withdrawn-input buildWithdrawnInputInit",
          )
        ).transaction,
      });
    }
    if (input.stage === "step_01") {
      const chunks = await resolveDirectFirstProofChunks({
        action,
        address: config.signer.proofMaterialsAddress,
        proofCbor: admitted.artifact.tx.txMembershipProofCbor,
      });
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await buildWithdrawnInputStep01({
              lucid: config.lucid,
              blueprint: config.blueprint,
              contracts: config.contracts,
              categoryId: config.category.categoryId,
              network: config.network,
              signer: config.signer,
              threadOutRef: stringField(input, "threadOutRef"),
              stateQueueBlockOutRef: stringField(
                input,
                "stateQueueBlockOutRef",
              ),
              txInclusion: admitted.inclusion,
              publishedProofChunks: chunks,
              referenceScriptUtxo: config.referenceScripts.steps[0],
              witnessReferenceScripts: config.referenceScripts.witnesses,
            }),
            "withdrawn-input buildWithdrawnInputStep01",
          )
        ).transaction,
      });
    }
    if (input.stage === "step_02") {
      const field = await resolveField(config, admitted.spendPlan, materials);
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await buildWithdrawnInputStep02({
              materials,
              lucid: config.lucid,
              contracts: config.contracts,
              categoryId: config.category.categoryId,
              signer: config.signer,
              threadOutRef: stringField(input, "threadOutRef"),
              evidence: {
                inputs: admitted.spendInputs,
                badInputIndex: admitted.artifact.badInputIndex,
                nativeTxCompactCbor: admitted.artifact.tx.nativeTxCompactCbor,
              },
              referenceScriptUtxo: config.referenceScripts.steps[1],
              publishedCarriageUtxos: field.publications,
              ...(field.certificate === undefined
                ? {}
                : { certificateUtxo: field.certificate }),
              publishMissingCarriage: false,
              publishCarriage: false,
            }),
            "withdrawn-input buildWithdrawnInputStep02",
          )
        ).transaction,
      });
    }
    if (input.stage === "step_03") {
      return Object.freeze({
        transaction: (
          await workflowStepTransaction(
            await buildWithdrawnInputStep03({
              lucid: config.lucid,
              contracts: config.contracts,
              categoryId: config.category.categoryId,
              signer: config.signer,
              threadOutRef: stringField(input, "threadOutRef"),
              withdrawalMembership: admitted.withdrawalMembership,
              referenceScriptUtxo: config.referenceScripts.steps[2],
              witnessReferenceScripts: config.referenceScripts.witnesses,
            }),
            "withdrawn-input buildWithdrawnInputStep03",
          )
        ).transaction,
      });
    }
    if (input.stage === "remove") return await captureRemoval(config, input);
    throw new Error(`unsupported withdrawn-input stage ${String(input.stage)}`);
  },
});

const contracts = (context: AssemblyContext): WithdrawnInputContracts => {
  const { binding, certificate } = context;
  const chain = binding.resolvedContracts.contracts.withdrawnInput;
  const stateQueuePolicyId = binding.resolvedContracts.stateQueuePolicyId;
  if (
    chain === undefined ||
    chain.steps.length !== 3 ||
    stateQueuePolicyId === undefined
  ) {
    throw new Error("withdrawn-input deployment chain is incomplete");
  }
  return Object.freeze({
    steps: [chain.steps[0]!, chain.steps[1]!, chain.steps[2]!] as const,
    computationThread: binding.resolvedContracts.contracts.computationThread,
    fraudProof: {
      policyId: binding.resolvedContracts.contracts.fraudProof.policyId,
      mintingScript:
        binding.resolvedContracts.contracts.fraudProof.mintingScript,
      spendingScriptHash:
        binding.resolvedContracts.contracts.fraudProof.spendingScriptHash,
      spendingScriptAddress:
        binding.resolvedContracts.contracts.fraudProof.spendingScriptAddress,
    },
    hubOraclePolicyId: binding.resolvedContracts.hubOraclePolicyId,
    stateQueuePolicyId,
    fieldPreimageCertificatePolicyId: certificate.policyId,
  });
};

export const WITHDRAWN_INPUT_FAMILY_DEFINITION = defineLinearFamily({
  category: "withdrawnInput",
  stepDatumSchemas: [
    FraudProofComputationThreadStepDatum,
    WithdrawnInputStep02Datum,
    WithdrawnInputStep03Datum,
  ],
  witnessRoles: WITNESS_ROLES,
  fieldPreimageCertificate: true,
  replayer: () => WITHDRAWN_INPUT_COMPLETE_CANONICAL_REPLAY,
  adapter: {
    kind: "linear",
    transactionPort: (context) =>
      createTransactionPort({
        lucid: context.lucid,
        blueprint: context.binding.blueprint,
        deploymentInfo: context.binding.deploymentInfo,
        network: context.binding.network,
        signer: context.signer,
        headerHash: context.binding.definition.headerHash,
        contracts: contracts(context),
        category: context.binding.resolvedContracts.category,
        catalogue: context.binding.catalogue,
        referenceScripts: context.references,
        certificate: context.certificate,
        stateQueueMutationLeaseCoordinator:
          context.stateQueueMutationLeaseCoordinator,
        fraudProverRewardLovelace: BigInt(
          context.binding.releaseEconomics.policy.fraudProverRewardLovelace,
        ),
      }),
  },
  // Step-02 opens the accepted transaction's spend inputs.
  fieldCarriage: [
    {
      requirementForAction: async (context, { action, artifact }) => {
        if (actionInput(action).stage !== "step_02") return null;
        const admitted = await admitWithdrawnInputArtifact(
          artifact,
          context.signer.paymentKeyHash,
        );
        return {
          planned: admitted.spendPlan,
          compactCbor: admitted.spendPlan.nativeTxCompactCbor,
          witnessSetCompactCbor: witnessSetCompactCborOfL2Source(
            admitted.inclusion.l2TransactionSourceCbor,
          ),
          certificate: {
            policyId: context.certificate.policyId,
            mintingScript: context.certificate.mintingScript,
            referenceScriptUtxo:
              context.references.fieldPreimageCertificateMint,
          },
        } satisfies FieldCarriageRequirement;
      },
    },
  ],
  proofChunk: (_context, { action, artifact }) => {
    if (actionInput(action).stage !== "step_01") return null;
    const record = exactArtifactRecord(
      artifact,
      [
        "schemaVersion",
        "headerHash",
        "detectionId",
        "position",
        "tx",
        "spendInputs",
        "badInputIndex",
        "withdrawalIndex",
        "withdrawalMembershipCbor",
      ],
      "withdrawn-input proof-chunk artifact",
    );
    return admitNativeInclusionArtifact(
      record.tx,
      "withdrawn-input proof-chunk transaction",
    ).artifact.txMembershipProofCbor;
  },
});
