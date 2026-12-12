/** Plans a whole `executionSourceScriptDecoding` proof: step 01 binds the
 * leaf, the event selection hands its selected event to the terminal, and the
 * terminal convicts a forced rejection whose recorded reason is a native
 * script decoding arm. An honest leaf is refused before any transaction is
 * spent. */
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import type { DirectPurposeTransition } from "../direct-purpose-family/custody.js";
import { directPurposeBindTransitions } from "../direct-purpose-family/source-walk.js";
import { directBindingStates } from "../direct-script-derivation/binding-plan.js";
import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import { CanonicalReplayPrerequisiteError } from "../workflow/replay-prerequisite.js";
import { EXECUTION_SOURCE_SCRIPT_DECODING_CATEGORY_LABEL } from "./contracts.js";

export class ExecutionSourceScriptDecodingHonestLeaf extends Error {
  constructor(message: string) {
    super(`${EXECUTION_SOURCE_SCRIPT_DECODING_CATEGORY_LABEL}: ${message}`);
    this.name = "ExecutionSourceScriptDecodingHonestLeaf";
  }
}

export type ExecutionSourceScriptDecodingProofPlan = {
  /** The one custody transition between step 01 and the terminal. */
  readonly transitions: readonly DirectPurposeTransition[];
  readonly final: SDK.ExecutionSourceScriptDecodingFinalState;
  readonly convicts: boolean;
};

export const prepareExecutionSourceScriptDecodingProof = async ({
  material,
  prover,
}: {
  readonly material: DirectScriptMaterial;
  readonly prover: string;
}): Promise<ExecutionSourceScriptDecodingProofPlan> => {
  const [bindEvent] = await directPurposeBindTransitions(material, prover);
  const final = directBindingStates(material).selected;
  return {
    transitions: [{ ...bindEvent!, next: "terminal" }],
    final,
    convicts: SDK.executionSourceScriptDecodingConvicts(final),
  };
};

/** The plan, refused before spending when the terminal cannot convict. */
export const requireConvictingExecutionSourceScriptDecodingProof = async (
  params: Parameters<typeof prepareExecutionSourceScriptDecodingProof>[0],
): Promise<ExecutionSourceScriptDecodingProofPlan> => {
  const prepared = await prepareExecutionSourceScriptDecodingProof(params);
  if (!prepared.convicts)
    throw new ExecutionSourceScriptDecodingHonestLeaf(
      "the leaf records no native script decoding reason",
    );
  return prepared;
};

/**
 * Whether the bound leaf convicts: `null` when it does not, or when its
 * subject is not in the shape the terminal reads. The terminal reads the
 * recorded reason alone, so no input descriptor is consulted.
 */
export const executionSourceScriptDecodingDetection = (
  material: DirectScriptMaterial,
): { readonly reason: SDKCore.RejectionReason } | null => {
  try {
    const { subject } = directBindingStates(material).selected;
    return subject.rejection_reason !== null &&
      SDK.executionSourceScriptDecodingSubjectConvicts(subject)
      ? { reason: subject.rejection_reason }
      : null;
  } catch (error) {
    if (error instanceof CanonicalReplayPrerequisiteError) throw error;
    return null;
  }
};
