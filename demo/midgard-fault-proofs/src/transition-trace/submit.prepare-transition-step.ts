import {
  type ResolvedTransitionTraceDeploymentContracts,
  resolveTransitionTraceDeploymentContracts,
} from "../runtime.js";
import type { SubmitTransitionTraceProofConfig } from "./submit.make-transition-trace-route-spend-redeemer.js";

export type DeploymentInput = Pick<
  SubmitTransitionTraceProofConfig,
  "blueprint" | "deploymentInfo" | "network"
>;
export type TransitionStep = Omit<
  SubmitTransitionTraceProofConfig,
  keyof DeploymentInput
>;
export type TransitionDeployment = ResolvedTransitionTraceDeploymentContracts &
  Pick<DeploymentInput, "network">;

/** Bind one submission loop to its verified deployment. No ledger reads or
 * proof inputs survive a turn here, and no deployment travels in a checkpoint. */
export const prepareTransitionStep = async <Step, Result>(
  { blueprint, deploymentInfo, network }: DeploymentInput,
  build: (deployment: TransitionDeployment, step: Step) => Promise<Result>,
) => {
  const resolved = await resolveTransitionTraceDeploymentContracts({
    blueprint,
    deploymentInfo,
    network,
    requireFraudProofSpend: true,
  });
  return build.bind(undefined, { ...resolved, network });
};
