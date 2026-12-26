/** Complete `missingRedeemer` replay of one block: every accepted or
 * forced-valid transaction that can carry a script purpose (a spend, an
 * output, a required observer or a mint), every forced `RedeemerMissing`
 * rejection, and every forced rejection whose reason names no purpose and is
 * not recorded before the purpose phase, is planned through the prover's
 * verdict. */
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
  missingRedeemerDetection,
  requireConvictingMissingRedeemerProof,
} from "./prover.js";

export const MISSING_REDEEMER_VIOLATION_ID = "redeemer-missing";

export type MissingRedeemerCoordinate = DirectPurposeSourceCoordinate;

/** `<source kind>:<source index>:` then the observed purpose's
 * `<kind>:<index>`, or `claim` for a rejection's claim verdict. */
export const missingRedeemerDetectionId = (
  coordinate: MissingRedeemerCoordinate,
  observed: SDK.DirectPurposeCoordinate | null,
): string =>
  `${MISSING_REDEEMER_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${observed === null ? "claim" : `${observed.kind.toString()}:${observed.index.toString()}`}`;

export const missingRedeemerReplay = directPurposeRule({
  violationId: MISSING_REDEEMER_VIOLATION_ID,
  candidate: (fields, verdict) =>
    verdict === undefined || verdict === "ForcedTxValid"
      ? fields.hasPurpose()
      : rejectionReasonIs(verdict, "RedeemerMissing") ||
        purposePhaseRejection(verdict),
  allowUnopened: purposelessRejection,
  inspect: async (material, coordinate) => {
    const detection = await missingRedeemerDetection(material);
    return detection === null
      ? null
      : {
          observed: detection.observed,
          detectionId: missingRedeemerDetectionId(
            coordinate,
            detection.observed,
          ),
        };
  },
  diagnostic: (prepared) =>
    prepared.observed === null
      ? "the forced rejection claims a missing redeemer the transaction does not lack"
      : `${DIRECT_PURPOSE_NAMES[Number(prepared.observed.kind)]!} purpose ${prepared.observed.index.toString()} has a redeemer-bearing source and no redeemer`,
});
export const {
  prepare: prepareMissingRedeemerReplay,
  detect: detectMissingRedeemerReplay,
} = missingRedeemerReplay;

/** The `missingRedeemer` workflow artifact: the retained payload, the
 * predecessor ledger and the coordinate, re-planned on every admission. */
export const MISSING_REDEEMER_ARTIFACT_FAMILY = directPurposeArtifactFamily({
  label: "missingRedeemer",
  artifactVersion: "midgard-missing-redeemer-workflow-artifact-v2",
  prepare: prepareMissingRedeemerReplay,
  detect: detectMissingRedeemerReplay,
  prove: (admitted, contracts, prover) =>
    requireConvictingMissingRedeemerProof({
      material: admitted.material,
      contracts,
      prover,
      ...(admitted.observed === null ? {} : { observed: admitted.observed }),
    }),
});
