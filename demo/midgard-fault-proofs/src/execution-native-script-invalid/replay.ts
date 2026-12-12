/** Complete `executionNativeScriptInvalid` replay of one block: every
 * accepted or forced-valid transaction that can carry a script purpose,
 * every forced `ExecutionNativeScriptFalse` rejection, and every forced
 * rejection whose reason some network context places at or after the
 * execution phase, is planned through the prover's verdict. A leaf whose
 * bytes the replay cannot open yields no finding. */
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import { directPurposeRule } from "../direct-purpose-family/replay.js";
import {
  DIRECT_PURPOSE_NAMES,
  type DirectPurposeSourceCoordinate,
} from "../direct-purpose-family/replay-support.js";
import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import {
  executionNativeScriptInvalidDetection,
  executionNativeScriptInvalidPaging,
  requireConvictingExecutionNativeScriptInvalidProof,
} from "./prover.js";

export const EXECUTION_NATIVE_SCRIPT_INVALID_VIOLATION_ID =
  "execution-native-script-invalid";

/** The execution phase's rank in the first-fault order. */
const EXECUTION_PHASE = 9;

export type ExecutionNativeScriptInvalidCoordinate =
  DirectPurposeSourceCoordinate;

/** `<violation>:<source kind>:<source index>:<purpose kind>:<purpose index>`. */
export const executionNativeScriptInvalidDetectionId = (
  coordinate: ExecutionNativeScriptInvalidCoordinate,
  purpose: SDK.DirectPurposeCoordinate,
): string =>
  `${EXECUTION_NATIVE_SCRIPT_INVALID_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${purpose.kind.toString()}:${purpose.index.toString()}`;

/** A rejection whose reason some network context places at or after the
 * execution phase; the prover decides admission under the bound context. */
const executionPhaseRejection = (verdict: SDKCore.OperatorVerdict): boolean =>
  verdict !== "ForcedTxValid" &&
  [true, false].some((body_network_mismatch) =>
    claimedReasonReachesPhase(
      verdict.ForcedTxInvalid.reason,
      { body_network_mismatch },
      EXECUTION_PHASE,
    ),
  );

export const executionNativeScriptInvalidReplay = directPurposeRule({
  violationId: EXECUTION_NATIVE_SCRIPT_INVALID_VIOLATION_ID,
  candidate: (fields, verdict) => {
    if (verdict !== undefined && verdict !== "ForcedTxValid")
      return executionPhaseRejection(verdict);
    try {
      return fields.hasPurpose();
    } catch {
      return false;
    }
  },
  allowUnopened: () => true,
  inspect: async (material, coordinate) => {
    const detection = await executionNativeScriptInvalidDetection(material);
    if (detection === null) return null;
    const purpose = SDK.executionNativeScriptInvalidFactCoordinate(
      detection.final.fact,
    );
    return {
      entry: detection.entry,
      final: detection.final,
      detectionId: executionNativeScriptInvalidDetectionId(coordinate, purpose),
    };
  },
  diagnostic: (prepared) => {
    const purpose = SDK.executionNativeScriptInvalidFactCoordinate(
      prepared.final.fact,
    );
    const name =
      DIRECT_PURPOSE_NAMES[Number(purpose.kind)] ?? "invalid coordinate";
    return "Evaluated" in prepared.final.fact &&
      !prepared.final.fact.Evaluated.satisfied
      ? `the native script of ${name} purpose ${purpose.index.toString()} evaluates false`
      : `the rejection claims the native script of ${name} purpose ${purpose.index.toString()} evaluates false, but it does not`;
  },
});
export const {
  prepare: prepareExecutionNativeScriptInvalidReplay,
  detect: detectExecutionNativeScriptInvalidReplay,
} = executionNativeScriptInvalidReplay;

/** The `executionNativeScriptInvalid` workflow artifact: the retained
 * payload, the predecessor ledger and the coordinate, re-planned on every
 * admission. */
export const EXECUTION_NATIVE_SCRIPT_INVALID_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "executionNativeScriptInvalid",
    artifactVersion:
      "midgard-execution-native-script-invalid-workflow-artifact-v2",
    prepare: prepareExecutionNativeScriptInvalidReplay,
    detect: detectExecutionNativeScriptInvalidReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingExecutionNativeScriptInvalidProof({
        material: admitted.material,
        contracts,
        prover,
        entry: admitted.entry,
      }),
    paging: executionNativeScriptInvalidPaging,
  });
