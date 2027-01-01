/**
 * `mint-authorization` deployed-contract record.
 *
 * Blueprint-declared parameter order per step (the arity guard checks
 * count, not order, so the order is pinned here):
 *
 * - step_01: `[step_02_validator_script_hash, computation_thread_token_policy_id, hub_oracle]`
 * - step_02: `[step_03_validator_script_hash, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 * - step_03: `[step_04_validator_script_hash, step_05_validator_script_hash, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 * - step_04: `[step_05_validator_script_hash, computation_thread_token_policy_id, field_preimage_certificate_policy_id]`
 * - step_05: `[fraud_proof_token_policy_id, fraud_proof_token_address, computation_thread_token_policy_id]`
 *
 * Step-03 is the only step in the deployed families so far that takes TWO
 * downstream step hashes: its direction-A arm continues into step-04's
 * reference-input scan while its direction-B arm closes straight to step-05.
 */
import type { Script } from "@lucid-evolution/lucid";

import type { LinearFaultStepContract } from "../linear-fault-family.js";

/** Human-readable family label used in every local failure message. */
export const MINT_AUTHORIZATION_CATEGORY_LABEL = "mint-authorization";

/**
 * The already-resolved contracts a `mint-authorization` submission needs.
 *
 * There is deliberately no `categoryId` field: the id is assigned at
 * catalogue registration, so callers that need one — thread-token asset
 * names, catalogue lookups — take it separately from the deployment they are
 * actually talking to.
 */
export type MintAuthorizationContracts = {
  readonly steps: readonly [
    LinearFaultStepContract,
    LinearFaultStepContract,
    LinearFaultStepContract,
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
   * Policy id steps 02–04 were parameterized with for §8.6 field-preimage
   * certificates. In the emulator harness this is the always-succeeds
   * stand-in; in production it is the real certificate
   * policy.
   */
  readonly fieldPreimageCertificatePolicyId: string;
};
