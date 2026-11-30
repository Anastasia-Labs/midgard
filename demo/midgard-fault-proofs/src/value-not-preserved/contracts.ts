import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

/** Human-readable family label used in every local failure message. */
export const VALUE_NOT_PRESERVED_CATEGORY_LABEL = "value-not-preserved";

/** One deployed step of the `value-not-preserved` chain. */
/**
 * The already-resolved contracts a `value-not-preserved` submission needs.
 *
 * There is deliberately no `categoryId` field: the id is assigned at
 * catalogue registration (`00000019` reserved but not promised), so callers
 * that need one — thread-token asset names, catalogue lookups — take it
 * separately from the deployment they are actually talking to.
 */
export type ValueNotPreservedContracts = {
  readonly unionAcceptedSource: LinearFaultStepContract;
  readonly unionForcedSource: LinearFaultStepContract;
  readonly unionEvent: LinearFaultStepContract;
  readonly unionPreState: LinearFaultStepContract;
  readonly unionInputs: LinearFaultStepContract;
  readonly unionInputValue: LinearFaultStepContract;
  readonly unionAssets: LinearFaultStepContract;
  readonly unionFieldGrammar: LinearFaultStepContract;
  readonly unionOutputs: LinearFaultStepContract;
  readonly unionOutputScan: LinearFaultStepContract;
  readonly unionMint: LinearFaultStepContract;
  readonly unionUpdate: LinearFaultStepContract;
  readonly unionTerminal: LinearFaultStepContract;
  /** Steps 01..04, in order. */
  readonly steps: readonly [
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
  ];
  readonly computationThread: {
    readonly policyId: string;
    readonly mintingScript: Script;
  };
  readonly fraudProof: {
    readonly policyId: string;
    readonly mintingScript: Script;
    readonly spendingScriptAddress: string;
  };
  readonly hubOraclePolicyId: string;
  readonly stateQueuePolicyId: string;
  /**
   * Policy id steps 02/03 were parameterized with for §8.6 field-preimage
   * certificates. The installed workflow binds the published certificate
   * policy to its deployment manifest. The step-03
   * submitter selects §8.4 tiers purely from preimage size, so a field over
   * the tier-2 window would name its §8.6 manifest by this policy id.
   */
  readonly fieldPreimageCertificatePolicyId: string;
};

export const CONSERVATION_POSITIONS = [
  "unionAcceptedSource",
  "unionForcedSource",
  "unionEvent",
  "unionPreState",
  "unionInputs",
  "unionInputValue",
  "unionAssets",
  "unionFieldGrammar",
  "unionOutputs",
  "unionOutputScan",
  "unionMint",
  "unionUpdate",
  "unionTerminal",
] as const;
export const conservationManifestName = (
  position: (typeof CONSERVATION_POSITIONS)[number],
): string =>
  `fraudProofValueNotPreserved${position[0]!.toUpperCase()}${position.slice(1)}`;
