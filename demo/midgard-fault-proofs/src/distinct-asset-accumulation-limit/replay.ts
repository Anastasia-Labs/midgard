/** Complete `distinctAssetAccumulationLimit` replay of one block: every
 * accepted or forced-valid transaction, and every forced rejection whose
 * reason ranks in or after the value phase, is planned through the prover's
 * verdict. */
import type * as SDK from "@al-ft/midgard-sdk/core";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import {
  directPurposeRule,
  isRejection,
} from "../direct-purpose-family/replay.js";
import { type DirectPurposeSourceCoordinate } from "../direct-purpose-family/replay-support.js";
import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import {
  distinctAssetAccumulationLimitDetection,
  distinctAssetAccumulationLimitPaging,
  requireConvictingDistinctAssetAccumulationLimitProof,
} from "./prover.js";

export const DISTINCT_ASSET_ACCUMULATION_LIMIT_VIOLATION_ID =
  "distinct-asset-accumulation-limit";

/** The value phase of the first-fault order, which holds the three
 * accumulation-limit arms. */
const VALUE_PHASE = 12;

export type DistinctAssetAccumulationLimitCoordinate =
  DirectPurposeSourceCoordinate;

/** `<violation>:<source kind>:<source index>`. */
export const distinctAssetAccumulationLimitDetectionId = (
  coordinate: DistinctAssetAccumulationLimitCoordinate,
): string =>
  `${DISTINCT_ASSET_ACCUMULATION_LIMIT_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}`;

/** A rejection this family can contradict: one whose reason ranks in or
 * after the value phase. The network context moves only `NetworkIdMismatch`,
 * which ranks before it either way. */
const contradictableRejection = (verdict: SDK.OperatorVerdict) =>
  verdict !== "ForcedTxValid" &&
  claimedReasonReachesPhase(
    verdict.ForcedTxInvalid.reason,
    { body_network_mismatch: true },
    VALUE_PHASE,
  );

export const distinctAssetAccumulationLimitReplay = directPurposeRule({
  violationId: DISTINCT_ASSET_ACCUMULATION_LIMIT_VIOLATION_ID,
  candidate: (_fields, verdict) =>
    verdict === undefined ||
    verdict === "ForcedTxValid" ||
    contradictableRejection(verdict),
  allowUnopened: isRejection,
  inspect: async (material, coordinate) => {
    const detection = distinctAssetAccumulationLimitDetection(material);
    return detection === null
      ? null
      : {
          crossing: detection.crossing,
          detectionId: distinctAssetAccumulationLimitDetectionId(coordinate),
        };
  },
  diagnostic: (prepared) =>
    prepared.crossing !== null
      ? "an asset entry of the transaction exceeds the distinct-asset accumulation limit"
      : "the forced rejection claims an asset accumulation-limit crossing the transaction does not have",
});
export const {
  prepare: prepareDistinctAssetAccumulationLimitReplay,
  detect: detectDistinctAssetAccumulationLimitReplay,
} = distinctAssetAccumulationLimitReplay;

/** The `distinctAssetAccumulationLimit` workflow artifact: the
 * retained payload, the predecessor ledger and the coordinate, re-planned on
 * every admission. */
export const DISTINCT_ASSET_ACCUMULATION_LIMIT_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "distinctAssetAccumulationLimit",
    artifactVersion:
      "midgard-distinct-asset-accumulation-limit-workflow-artifact-v2",
    prepare: prepareDistinctAssetAccumulationLimitReplay,
    detect: detectDistinctAssetAccumulationLimitReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingDistinctAssetAccumulationLimitProof({
        material: admitted.material,
        contracts,
        prover,
      }),
    paging: distinctAssetAccumulationLimitPaging,
  });
