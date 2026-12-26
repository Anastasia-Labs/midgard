import {
  FraudProofComputationThreadStepDatum,
  NativeScriptDecodingStep02DatumSchema,
  NativeScriptDecodingStep03AdvanceOrCloseDatumSchema,
  NativeScriptDecodingStep03BindDescriptorDatumSchema,
  NativeScriptDecodingStep03OpenSubjectDatumSchema,
  NativeScriptDecodingStep04DatumSchema,
} from "@al-ft/midgard-sdk/fraud-proof";

import { NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY } from "../workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import { cursorFamilyActionInput } from "../workflow/cursor-family-runtime.js";
import { NATIVE_SCRIPT_DECODING_CURSOR_SPEC } from "../workflow/cursor-family-spec.js";
import { MEMBERSHIP_WITNESS_ROLES } from "../workflow/family-definition.family-adapter-arm.js";
import {
  cursorStepContractNames,
  defineFamily,
  type ManifestBoundFamilyWorkflow,
} from "../workflow/family-definition.family-definition.js";
import { type FieldCarriageRequirement } from "../workflow/field-carriage-prerequisite.js";
import { assembleManifestBoundFamilyWorkflow } from "../workflow/manifest-bound-family-assembly.assemble-bound-manifest-bound-family-workflow.js";
import { runOrResumeManifestBoundFamilyWorkflow } from "../workflow/manifest-bound-family-assembly.run-or-resume-manifest-bound-family-workflow.js";
import { admitNativeScriptDecodingWorkflowArtifact } from "./artifact.js";
import type { NativeScriptDecodingContracts } from "./contracts.js";
import {
  createNativeScriptDecodingTransactionPort,
  type ManifestBoundNativeScriptDecodingWorkflowConfig,
  namesField,
  sourceInclusion,
  step02ProofCbor,
  subjectPlan,
} from "./workflow.create-native-script-decoding-transaction-port.js";

export type ManifestBoundNativeScriptDecodingWorkflow =
  ManifestBoundFamilyWorkflow<"nativeScriptDecoding", true, 6>;

export const NATIVE_SCRIPT_DECODING_FAMILY_DEFINITION = defineFamily({
  category: "nativeScriptDecoding",
  stepDatumSchemas: [
    FraudProofComputationThreadStepDatum,
    NativeScriptDecodingStep02DatumSchema,
    NativeScriptDecodingStep03OpenSubjectDatumSchema,
    NativeScriptDecodingStep03BindDescriptorDatumSchema,
    NativeScriptDecodingStep03AdvanceOrCloseDatumSchema,
    NativeScriptDecodingStep04DatumSchema,
  ],
  witnessRoles: MEMBERSHIP_WITNESS_ROLES,
  fieldPreimageCertificate: true,
  replayer: () => NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY,
  adapter: {
    kind: "cursor",
    spec: NATIVE_SCRIPT_DECODING_CURSOR_SPEC,
    stepContractNames: cursorStepContractNames(
      NATIVE_SCRIPT_DECODING_CURSOR_SPEC,
    ),
    transactionPort: (context) => {
      const { binding, certificate } = context;
      const chain = binding.resolvedContracts.contracts.nativeScriptDecoding;
      const stateQueuePolicyId = binding.resolvedContracts.stateQueuePolicyId;
      if (
        chain === undefined ||
        stateQueuePolicyId === undefined ||
        certificate === null
      ) {
        throw new Error(
          "native-script-decoding manifest omitted required contracts",
        );
      }

      const contracts: NativeScriptDecodingContracts = Object.freeze({
        steps: chain.steps,
        computationThread:
          binding.resolvedContracts.contracts.computationThread,
        fraudProof: {
          policyId: binding.resolvedContracts.contracts.fraudProof.policyId,
          mintingScript:
            binding.resolvedContracts.contracts.fraudProof.mintingScript,
          spendingScriptAddress:
            binding.resolvedContracts.contracts.fraudProof
              .spendingScriptAddress,
        },
        hubOraclePolicyId: binding.resolvedContracts.hubOraclePolicyId,
        stateQueuePolicyId,
        fieldPreimageCertificatePolicyId: certificate.policyId,
      });

      return createNativeScriptDecodingTransactionPort({
        ...context,
        contracts,
      });
    },
  },
  fieldCarriage: [
    {
      requirementForAction: async (context, { action, artifact }) => {
        const { certificate, references } = context;

        const input = cursorFamilyActionInput({
          category: "nativeScriptDecoding",
          action,
        });
        const admitted =
          await admitNativeScriptDecodingWorkflowArtifact(artifact);
        const planned =
          input.stage === "step_03" && namesField(admitted)
            ? subjectPlan(admitted, context.signer.paymentKeyHash)
            : null;
        if (planned === null) return null;
        return {
          planned,
          compactCbor:
            admitted.material.proofSource.compactCbor.toString("hex"),
          witnessSetCompactCbor:
            admitted.material.proofSource.witnessSetCompactCbor.toString("hex"),
          certificate: {
            policyId: certificate.policyId,
            mintingScript: certificate.mintingScript,
            referenceScriptUtxo: references.fieldPreimageCertificateMint,
          },
        } satisfies FieldCarriageRequirement;
      },
    },
  ],
  proofChunk: async (context, { action, artifact }) => {
    if (action.input.stage === "step_01") {
      const admitted =
        await admitNativeScriptDecodingWorkflowArtifact(artifact);
      return admitted.coordinate.sourceKind === 0
        ? (await sourceInclusion(admitted)).txMembershipProofCbor
        : null;
    }
    if (
      action.input.stage === "step_02" &&
      typeof action.input.threadOutRef === "string"
    ) {
      const admitted =
        await admitNativeScriptDecodingWorkflowArtifact(artifact);
      return await step02ProofCbor({
        lucid: context.lucid,
        threadOutRef: action.input.threadOutRef,
        prepared: admitted,
      });
    }
    return null;
  },
});

export const createManifestBoundNativeScriptDecodingWorkflow = (
  config: ManifestBoundNativeScriptDecodingWorkflowConfig,
): Promise<ManifestBoundNativeScriptDecodingWorkflow> =>
  assembleManifestBoundFamilyWorkflow(
    NATIVE_SCRIPT_DECODING_FAMILY_DEFINITION,
    config,
  );

export const runOrResumeManifestBoundNativeScriptDecodingWorkflow =
  runOrResumeManifestBoundFamilyWorkflow;
