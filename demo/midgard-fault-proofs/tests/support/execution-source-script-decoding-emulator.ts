/** The `executionSourceScriptDecoding` family's emulator prover: its plan
 * with the kit's field plans, as the walk-keyed driver takes it. */
import { directPurposeFieldPlans } from "../../src/direct-purpose-family/custody.js";
import {
  type ExecutionSourceScriptDecodingProofPlan,
  prepareExecutionSourceScriptDecodingProof,
} from "../../src/execution-source-script-decoding/index.js";

/** The family's plan with the kit's field plans, for the kit driver. */
export const prepareExecutionSourceScriptDecodingPlan = async ({
  material,
  prover,
}: Parameters<typeof prepareExecutionSourceScriptDecodingProof>[0]): Promise<
  ExecutionSourceScriptDecodingProofPlan & {
    readonly plan: ReturnType<typeof directPurposeFieldPlans>;
  }
> => ({
  ...(await prepareExecutionSourceScriptDecodingProof({ material, prover })),
  plan: directPurposeFieldPlans(material, prover),
});
