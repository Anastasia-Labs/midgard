/** Deployed accepted and wrongful-forced-rejection missing-signature paths. */
import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

/** Human-readable family label used in every local failure message. */
export const MISSING_SIGNATURE_CATEGORY_LABEL = "missing-signature";

/** One deployed step of the `missing-signature` chain. */
/** Already-resolved contracts for both proof directions. */
export type MissingSignatureContracts = {
  readonly forcedStep: LinearFaultStepContract;
  readonly forcedSigner: LinearFaultStepContract;
  readonly forcedWitness: LinearFaultStepContract;
  /** Accepted steps (`step_01`, `step_02`, `step_04`), in order. */
  readonly steps: readonly [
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
  /** Real certificate policy used by all body and witness field openings. */
  readonly fieldPreimageCertificatePolicyId: string;
};
