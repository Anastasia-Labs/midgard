import { type NativeInclusionTwoStepCategory } from "./native-inclusion-two-step.parse-artifact.js";
import { type BoundConfig } from "./native-inclusion-two-step.prepare-native-inclusion-two-step-artifact.js";
import { type FraudProofWorkflowAction } from "./orchestrator.js";
import { stringKeyedRecord } from "./plain-record.js";
import { captureFamilyRemoval } from "./removal-admission.js";

export const actionInput = ({
  category,
  action,
}: {
  readonly category: NativeInclusionTwoStepCategory;
  readonly action: FraudProofWorkflowAction;
}): Readonly<Record<string, unknown>> => {
  const input = stringKeyedRecord(action.input, `${category} workflow action`);
  if (
    input.schemaVersion !== "midgard-production-linear-family-action-v1" ||
    input.category !== category ||
    typeof input.stage !== "string"
  ) {
    throw new Error(`${category} workflow action changed identity`);
  }
  return input;
};

export const stringField = (
  input: Readonly<Record<string, unknown>>,
  field: string,
): string => {
  const value = input[field];
  if (typeof value !== "string")
    throw new Error(`workflow action omitted ${field}`);
  return value;
};

export const captureRemoval = async <
  Category extends NativeInclusionTwoStepCategory,
>({
  config,
  input,
}: {
  readonly config: BoundConfig<Category>;
  readonly input: Readonly<Record<string, unknown>>;
}) => {
  const nextRemovalOutRef = stringField(input, "nextRemovalOutRef");
  const fraudProofOutRef = stringField(input, "fraudProofOutRef");
  return await captureFamilyRemoval({
    name: config.category,
    build: {
      lucid: config.lucid,
      blueprint: config.blueprint,
      deploymentInfo: config.deploymentInfo,
      network: config.network,
      signer: config.signer,
      fraudCategory: config.category,
      fraudulentHeaderHash: config.headerHash,
      stateQueueMutationLeaseCoordinator:
        config.stateQueueMutationLeaseCoordinator,
      fraudProverRewardLovelace: config.fraudProverRewardLovelace,
    },
    nextRemovalOutRef,
    fraudProofOutRef,
  });
};
