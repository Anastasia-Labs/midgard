/**
 * `input-set-uniqueness` deployed-contract record.
 *
 * Blueprint-declared parameter order per step (the arity guard checks
 * count, not order, so the order is pinned here):
 *
 * - step_01: `[step_02_validator_script_hash, step_03_validator_script_hash, computation_thread_token_policy_id, hub_oracle]`
 * - step_02: `[fraud_proof_token_policy_id, fraud_proof_token_address, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 * - step_03: `[step_04_hash, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 * - step_04: `[fraud_proof_token_policy_id, fraud_proof_token_address, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 *
 * Step-02 both concludes an accepted proof (opens fields 0/1 through the §8.8
 * door) and finalizes it (burns the thread, mints the permanent fraud-proof
 * token).
 */
import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

/** Human-readable family label used in every local failure message. */
export const INPUT_SET_UNIQUENESS_CATEGORY_LABEL = "input-set-uniqueness";

/**
 * The already-resolved contracts an `input-set-uniqueness` submission needs.
 */
export type InputSetUniquenessContracts = {
  /** Steps 01..04, in order. Accepted proofs use 01→02; forced use 01→03→04*. */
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
   * Policy id the step-02 chain was parameterized with for §8.6 field-preimage
   * certificates. In the emulator harness this is the always-succeeds stand-in;
   * in production it is the real certificate policy. The
   * family's openings are tiny (§5.3 fixed-stride out-ref lists), so tier-1
   * inline carriage is always used and the certificate door stays closed.
   */
  readonly fieldPreimageCertificatePolicyId: string;
};
