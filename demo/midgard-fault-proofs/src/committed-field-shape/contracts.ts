import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

/** Human-readable family label used in fail-closed submission errors. */
export const COMMITTED_FIELD_SHAPE_CATEGORY_LABEL = "committed-field-shape";

/**
 * Explicit pre-registration deployment record. There is deliberately no
 * category id here: the test reservation is supplied by the emulator sidecar,
 * while production allocation remains a registration-wave decision.
 */
export type CommittedFieldShapeContracts = {
  readonly steps: readonly [LinearFaultStepContract, LinearFaultStepContract];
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
  readonly fieldPreimageCertificatePolicyId: string;
};
