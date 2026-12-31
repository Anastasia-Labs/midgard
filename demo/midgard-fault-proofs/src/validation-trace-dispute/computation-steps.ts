import * as SDK from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import type { FraudProofRawL1FamilyDefinition } from "../workflow/raw-l1-family-derivation.js";
import type { ValidationTraceDisputeDeployment } from "./transactions.js";

/**
 * The case datum read as a thread datum: its bounty claimant, the challenger
 * VerifySource copied from the pending claim, is the thread's fraud prover.
 * Field order is the case datum's; only that field's name differs.
 */
const CaseAsThreadDatumSchema: typeof SDK.CaseSchema = (() => {
  const [constructor] = SDK.CaseSchema.anyOf;
  return {
    ...SDK.CaseSchema,
    anyOf: [
      {
        ...constructor,
        fields: constructor.fields.map((field: { readonly title?: string }) =>
          field.title === "bounty_claimant"
            ? { ...field, title: "fraud_prover" }
            : field,
        ),
      },
    ],
  } as typeof SDK.CaseSchema;
})();

/**
 * The three scripts the thread token visits, as raw-L1 reads of the family
 * take them. The published chain also lists every script a case may run, far
 * more than one computation thread has steps.
 */
export const validationTraceComputationSteps = (
  chain: ValidationTraceDisputeDeployment["chain"],
): FraudProofRawL1FamilyDefinition["computationThread"]["steps"] =>
  Object.freeze([
    {
      role: "computation_thread_step_01",
      address: chain.opener.spendingScriptAddress,
      datumSchema: SDKFraudProof.FraudProofComputationThreadStepDatumSchema,
    },
    {
      role: "computation_thread_step_02",
      address: chain.source.spendingScriptAddress,
      datumSchema: SDK.PendingValidationClaimDatumSchema,
    },
    {
      role: "computation_thread_step_03",
      address: chain.case.spendingScriptAddress,
      datumSchema: CaseAsThreadDatumSchema,
    },
  ]);
