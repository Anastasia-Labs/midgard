import { type FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";
import { FraudProofComputationThreadStepDatum } from "@al-ft/midgard-sdk/fraud-proof";

import type { StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import { planSignerWitnessOpening } from "../signer-witness-scan/field-plans.js";
import {
  SignerWitnessScanDatumSchema,
  SignerWitnessTerminalDatumSchema,
} from "../signer-witness-scan/schemas.js";
import { createCompleteCanonicalReplayUnion } from "../workflow/complete-replay.create-complete-canonical-replay-union.js";
import type { CompleteCanonicalReplayContext } from "../workflow/complete-replay.replay-context-identity.js";
import { SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY } from "../workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  captureCursorRemoval,
  cursorFamilyActionInput,
  cursorStringField,
} from "../workflow/cursor-family-runtime.js";
import {
  CORE_WITNESS_ROLES,
  type FamilyDeploymentContext,
} from "../workflow/family-definition.family-adapter-arm.js";
import {
  cursorStepContractNames,
  defineFamily,
} from "../workflow/family-definition.family-definition.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import type { FraudProofL1Source } from "../workflow/l1-source.js";
import { proofMaterialsAccess } from "../workflow/proof-materials-view.js";
import { workflowStepTransaction } from "../workflow/step-transaction.js";
import { workflowTransactionInputOutRefs } from "../workflow/transaction-boundary.js";
import { createManifestBoundSpendInputSignerMissingSubmission } from "./authenticated-workflow.create-manifest-bound-spend-input-signer-missing-submission.js";
import {
  type LoadManifestBoundSpendInputSignerMissingConfig,
  type ManifestBoundSpendInputSignerMissingConfig,
  SPEND_INPUT_SIGNER_MISSING_WORKFLOW,
  type SpendInputSignerMissingDeploymentBinding,
} from "./authenticated-workflow.create-spend-input-signer-missing-bound-config.js";
import { createSpendInputSignerMissingRawL1StageResolver } from "./authenticated-workflow.create-spend-input-signer-missing-raw-l1-stage-resolver.js";
import {
  type SpendInputSignerMissingAssemblyRuntime,
  spendInputSignerStageFromL1,
} from "./authenticated-workflow.derive-spend-input-signer-missing-authenticated-source.js";
import { planSpendInputSignerInputOpening } from "./field-plans.js";
import {
  SpendInputSignerStep01PreStateDatumSchema,
  SpendInputSignerStep02DatumSchema,
} from "./schemas.js";
import { SPEND_INPUT_SIGNER_MISSING_CURSOR_SPEC } from "./workflow-spec.js";

export type ManifestBoundSpendInputSignerMissingWorkflowConfig =
  LoadManifestBoundSpendInputSignerMissingConfig &
    Readonly<{
      l1Source: FraudProofL1Source;
      decisionDigest: string;
      stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
      /** The classifier-admitted context carrying the authenticated predecessor. */
      replayContext?: CompleteCanonicalReplayContext;
    }>;

/** The bound deployment a workflow's recovery surface is assembled over. */
export type ManifestBoundSpendInputSignerMissingInstallation = Readonly<{
  deployment: FamilyDeploymentContext<
    "spendInputSignerMissing",
    "computationThreadMint" | "fraudProofMint" | "phasMembershipWithdraw",
    true,
    5
  >;
  workflowVersion: typeof SPEND_INPUT_SIGNER_MISSING_WORKFLOW;
  config: ManifestBoundSpendInputSignerMissingConfig;
  binding: SpendInputSignerMissingDeploymentBinding;
  l1: FraudProofFamilyL1ObservationPort<FraudProofCatalogueCategoryName>;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  decisionDigest: string;
  replayContext?: CompleteCanonicalReplayContext;
}>;

export const SPEND_INPUT_SIGNER_MISSING_FAMILY_DEFINITION = defineFamily<
  "spendInputSignerMissing",
  "computationThreadMint" | "fraudProofMint" | "phasMembershipWithdraw",
  true,
  5,
  SpendInputSignerMissingAssemblyRuntime
>({
  category: "spendInputSignerMissing",
  stepDatumSchemas: [
    FraudProofComputationThreadStepDatum,
    SpendInputSignerStep01PreStateDatumSchema,
    SpendInputSignerStep02DatumSchema,
    SignerWitnessScanDatumSchema,
    SignerWitnessTerminalDatumSchema,
  ],
  witnessRoles: CORE_WITNESS_ROLES,
  fieldPreimageCertificate: true,
  // Recovery has only this family. Apply the catalogue's rule that an
  // earlier provable fault can discharge a later ledger prerequisite.
  replayer: () =>
    createCompleteCanonicalReplayUnion([
      SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    ]),
  adapter: {
    kind: "cursor",
    spec: SPEND_INPUT_SIGNER_MISSING_CURSOR_SPEC,
    stepContractNames: cursorStepContractNames(
      SPEND_INPUT_SIGNER_MISSING_CURSOR_SPEC,
    ),
    transactionPort: (context) => {
      const category = "spendInputSignerMissing";
      const { config, material } = context.runtime;
      const { binding, l1, stateQueueMutationLeaseCoordinator } = context;
      return {
        category,
        prepare: material.prepare,
        capture: async ({ action, artifact, holder }) => {
          const input = cursorFamilyActionInput({ category, action });
          if (input.stage === "remove")
            return await captureCursorRemoval({
              category,
              lucid: config.lucid,
              blueprint: binding.blueprint,
              deploymentInfo: binding.deploymentInfo,
              network: binding.network,
              signer: config.signer,
              headerHash: binding.definition.headerHash,
              input,
              stateQueueMutationLeaseCoordinator,
              fraudProverRewardLovelace: BigInt(
                binding.releaseEconomics.policy.fraudProverRewardLovelace,
              ),
            });
          const admitted = material.require(artifact);
          const actions = {
            init: "submitInit",
            step_01: "submitStep01",
            step_02: "submitStep01PreState",
            step_03: "submitStep02",
            step_04: "submitScan",
            step_05: "submitTerminal",
          } as const;
          const familyAction = actions[input.stage as keyof typeof actions];
          if (familyAction === undefined)
            throw new Error(
              `${category} cursor action is outside its exact topology`,
            );
          const submission =
            createManifestBoundSpendInputSignerMissingSubmission({
              materials: proofMaterialsAccess({
                signer: config.signer,
                lucid: config.lucid,
                holder,
              }),
              config,
              observe: async () =>
                spendInputSignerStageFromL1(
                  (
                    await l1.observe({
                      headerHash: binding.definition.headerHash,
                    })
                  ).stage,
                ),
              resolveStage: createSpendInputSignerMissingRawL1StageResolver({
                config,
                l1,
                source: admitted.source,
              }),
            });
          const { transaction } = await workflowStepTransaction(
            await submission.submit(familyAction, admitted.evidence),
            `${category} ${familyAction}`,
          );
          if (
            input.stage !== "init" &&
            !workflowTransactionInputOutRefs(transaction.signed).includes(
              cursorStringField(input, "threadOutRef"),
            )
          )
            throw new Error(
              `${category} captured transaction changed its authenticated thread input`,
            );
          return { transaction };
        },
      };
    },
  },
  fieldCarriage: [
    {
      requirementForAction: (context, { action, artifact }) => {
        const category = "spendInputSignerMissing";
        const { config, material } = context.runtime;
        const { binding } = context;
        if (
          action.input.stage !== "step_03" &&
          action.input.stage !== "step_04"
        )
          return null;
        const { evidence, source } = material.require(artifact);
        const certificate = binding.fieldPreimageCertificate;
        if (certificate === null)
          throw new Error(`${category} omitted field certificate authority`);
        return {
          planned:
            action.input.stage === "step_03"
              ? planSpendInputSignerInputOpening({
                  evidence,
                  nativeTxCompactCbor: source.nativeTxCompactCbor,
                  owner: config.signer.paymentKeyHash,
                  publish: true,
                })
              : planSignerWitnessOpening({
                  evidence,
                  nativeTxCompactCbor: source.nativeTxCompactCbor,
                  witnessSetCompactCbor: source.witnessSetCompactCbor,
                  owner: config.signer.paymentKeyHash,
                  publish: true,
                  label: "spend-input-signer-missing address witnesses",
                }),
          compactCbor: source.nativeTxCompactCbor,
          witnessSetCompactCbor: source.witnessSetCompactCbor,
          certificate: {
            policyId: certificate.policyId,
            mintingScript: certificate.mintingScript,
            referenceScriptUtxo:
              config.referenceScripts.fieldPreimageCertificateMint,
          },
        };
      },
    },
  ],
});
