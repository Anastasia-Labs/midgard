/** Complete `unusedScriptWitness` replay of one block: every accepted or
 * forced-valid transaction that carries a script witness, every forced
 * `UnusedScriptWitness` rejection, and every forced rejection with a script
 * witness whose reason is recorded at or after the unused audit, is planned
 * through the prover's verdict. */
import type * as SDK from "@al-ft/midgard-sdk/core";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import {
  directPurposeRule,
  isRejection,
} from "../direct-purpose-family/replay.js";
import { type DirectPurposeSourceCoordinate } from "../direct-purpose-family/replay-support.js";
import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import {
  requireConvictingUnusedScriptWitnessProof,
  unusedScriptWitnessDetection,
  unusedScriptWitnessPaging,
} from "./prover.js";

export const UNUSED_SCRIPT_WITNESS_VIOLATION_ID = "unused-script-witness";

export type UnusedScriptWitnessCoordinate = DirectPurposeSourceCoordinate;

/** `<violation>:<source kind>:<source index>:<witness index>`. */
export const unusedScriptWitnessDetectionId = (
  coordinate: UnusedScriptWitnessCoordinate,
  scriptIndex: bigint,
): string =>
  `${UNUSED_SCRIPT_WITNESS_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${scriptIndex.toString()}`;

const isUnusedScriptWitnessRejection = (
  verdict: SDK.OperatorVerdict,
): boolean =>
  verdict !== "ForcedTxValid" &&
  typeof verdict.ForcedTxInvalid.reason === "object" &&
  "UnusedScriptWitness" in verdict.ForcedTxInvalid.reason;

/** A rejection whose reason some network context places at or after the
 * unused audit; the prover decides admission under the bound context. */
const auditPhaseRejection = (verdict: SDK.OperatorVerdict): boolean =>
  verdict !== "ForcedTxValid" &&
  [true, false].some((body_network_mismatch) =>
    claimedReasonReachesPhase(
      verdict.ForcedTxInvalid.reason,
      { body_network_mismatch },
      8,
    ),
  );

export const unusedScriptWitnessReplay = directPurposeRule({
  violationId: UNUSED_SCRIPT_WITNESS_VIOLATION_ID,
  candidate: (fields, verdict) =>
    verdict === undefined
      ? fields.hasWitness()
      : isUnusedScriptWitnessRejection(verdict) ||
        ((verdict === "ForcedTxValid" || auditPhaseRejection(verdict)) &&
          fields.hasWitness()),
  allowUnopened: isRejection,
  inspect: async (material, coordinate) => {
    const detection = await unusedScriptWitnessDetection(material);
    return detection === null
      ? null
      : {
          scriptIndex: detection.scriptIndex,
          unused: detection.unused,
          detectionId: unusedScriptWitnessDetectionId(
            coordinate,
            detection.scriptIndex,
          ),
        };
  },
  diagnostic: (prepared) =>
    prepared.unused
      ? `script witness ${prepared.scriptIndex.toString()} is unused`
      : `the rejection claims script witness ${prepared.scriptIndex.toString()} is unused, but it is used or absent`,
});
export const {
  prepare: prepareUnusedScriptWitnessReplay,
  detect: detectUnusedScriptWitnessReplay,
} = unusedScriptWitnessReplay;

/** The `unusedScriptWitness` workflow artifact: the retained payload,
 * the predecessor ledger and the coordinate, re-planned on every admission. */
export const UNUSED_SCRIPT_WITNESS_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "unusedScriptWitness",
    artifactVersion: "midgard-unused-script-witness-workflow-artifact-v2",
    prepare: prepareUnusedScriptWitnessReplay,
    detect: detectUnusedScriptWitnessReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingUnusedScriptWitnessProof({
        material: admitted.material,
        contracts,
        prover,
        scriptIndex: admitted.scriptIndex,
      }),
    paging: unusedScriptWitnessPaging,
  });
