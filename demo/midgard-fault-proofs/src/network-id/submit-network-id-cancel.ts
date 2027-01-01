/** Explicit network-id prover cancellation from any physical step of the family. */
import type { UTxO } from "@lucid-evolution/lucid";

import { buildLinearFaultCancel } from "../linear-fault-cancel.js";
import type { LinearFaultStepContract } from "../linear-fault-family.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import {
  NETWORK_ID_CATEGORY_LABEL,
  type NetworkIdContracts,
} from "./contracts.js";

/**
 * The family's physical thread positions in chain order. The forced door and
 * the forced outputs scan sit between the two linear steps; both are present
 * only on deployments that carry the wrongful-rejection direction, and the
 * scan self-loops, so a cancellation may land on it from any batch.
 */
export type NetworkIdPhysicalStep =
  | "step01"
  | "forcedStep"
  | "forcedScan"
  | "step02";

export const networkIdPhysicalSteps = (
  contracts: Pick<NetworkIdContracts, "steps" | "forcedStep" | "forcedScan">,
): readonly (readonly [NetworkIdPhysicalStep, LinearFaultStepContract])[] => {
  const forced: (readonly [NetworkIdPhysicalStep, LinearFaultStepContract])[] =
    [];
  if (contracts.forcedStep !== undefined)
    forced.push(["forcedStep", contracts.forcedStep]);
  if (contracts.forcedScan !== undefined)
    forced.push(["forcedScan", contracts.forcedScan]);
  return [
    ["step01", contracts.steps[0]],
    ...forced,
    ["step02", contracts.steps[1]],
  ];
};

export type SubmitNetworkIdCancelParams = {
  readonly lucid: Parameters<typeof buildLinearFaultCancel>[0]["lucid"];
  readonly contracts: NetworkIdContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  /** Published reference script for the step the thread is locked at. */
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts: FaultProofWitnessReferenceScripts;
};

export type SubmitNetworkIdCancelResult = Awaited<
  ReturnType<typeof buildLinearFaultCancel>
> & {
  readonly cancelledStep: NetworkIdPhysicalStep;
};

export const buildNetworkIdCancel = async (
  params: SubmitNetworkIdCancelParams,
): Promise<SubmitNetworkIdCancelResult> => {
  if (params.witnessReferenceScripts == null) {
    throw new Error(
      "network-id cancellation requires published step and computation-thread reference scripts",
    );
  }
  const physical = networkIdPhysicalSteps(params.contracts);
  const result = await buildLinearFaultCancel({
    lucid: params.lucid,
    family: NETWORK_ID_CATEGORY_LABEL,
    steps: physical.map(([, step]) => step),
    computationThread: params.contracts.computationThread,
    categoryId: params.categoryId,
    signer: params.signer,
    threadOutRef: params.threadOutRef,
    referenceScriptUtxo: params.referenceScriptUtxo,
    witnessReferenceScripts: params.witnessReferenceScripts,
  });
  const cancelled = physical[result.cancelledStepIndex];
  if (cancelled === undefined)
    throw new Error("network-id: cancelled an unknown physical step");
  return { ...result, cancelledStep: cancelled[0] };
};
