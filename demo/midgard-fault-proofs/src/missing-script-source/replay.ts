/** Complete `missingScriptSource` replay of one block: every accepted or
 * forced-valid transaction that can carry a script purpose (a spend, an
 * output, a required observer or a mint), every forced `ScriptSourceMissing`
 * or `RedeemerMissing` rejection, and every forced rejection whose reason
 * names no purpose and is not recorded before the purpose phase, is planned
 * through the prover's verdict. */
import type * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import { directPurposeRule } from "../direct-purpose-family/replay.js";
import {
  DIRECT_PURPOSE_NAMES,
  type DirectPurposeSourceCoordinate,
  purposelessRejection,
  purposePhaseRejection,
  rejectionReasonIs,
} from "../direct-purpose-family/replay-support.js";
import {
  missingScriptSourceDetection,
  requireConvictingMissingScriptSourceProof,
} from "./prover.js";

export const MISSING_SCRIPT_SOURCE_VIOLATION_ID = "script-source-missing";

export type MissingScriptSourceCoordinate = DirectPurposeSourceCoordinate;

/** `<source kind>:<source index>:` then the observed purpose's
 * `<kind>:<index>`, or `claim` for a rejection's claim verdict. */
export const missingScriptSourceDetectionId = (
  coordinate: MissingScriptSourceCoordinate,
  observed: SDK.DirectPurposeCoordinate | null,
): string =>
  `${MISSING_SCRIPT_SOURCE_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${observed === null ? "claim" : `${observed.kind.toString()}:${observed.index.toString()}`}`;

export const missingScriptSourceReplay = directPurposeRule({
  violationId: MISSING_SCRIPT_SOURCE_VIOLATION_ID,
  candidate: (fields, verdict) =>
    verdict === undefined || verdict === "ForcedTxValid"
      ? fields.hasPurpose()
      : rejectionReasonIs(verdict, "ScriptSourceMissing") ||
        rejectionReasonIs(verdict, "RedeemerMissing") ||
        purposePhaseRejection(verdict),
  allowUnopened: purposelessRejection,
  inspect: async (material, coordinate) => {
    const detection = await missingScriptSourceDetection(material);
    return detection === null
      ? null
      : {
          observed: detection.observed,
          detectionId: missingScriptSourceDetectionId(
            coordinate,
            detection.observed,
          ),
        };
  },
  diagnostic: (prepared) =>
    prepared.observed === null
      ? "the forced rejection claims a missing script source the transaction does not lack"
      : `${DIRECT_PURPOSE_NAMES[Number(prepared.observed.kind)]!} purpose ${prepared.observed.index.toString()} has no script source`,
});
export const {
  prepare: prepareMissingScriptSourceReplay,
  detect: detectMissingScriptSourceReplay,
} = missingScriptSourceReplay;

/** The `missingScriptSource` workflow artifact: the retained payload,
 * the predecessor ledger and the coordinate, re-planned on every admission. */
export const MISSING_SCRIPT_SOURCE_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "missingScriptSource",
    artifactVersion: "midgard-missing-script-source-workflow-artifact-v2",
    prepare: prepareMissingScriptSourceReplay,
    detect: detectMissingScriptSourceReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingMissingScriptSourceProof({
        material: admitted.material,
        contracts,
        prover,
        ...(admitted.observed === null ? {} : { observed: admitted.observed }),
      }),
  });
