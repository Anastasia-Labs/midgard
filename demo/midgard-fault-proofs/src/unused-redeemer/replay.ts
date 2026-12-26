/** Complete `unusedRedeemer` replay of one block: every accepted transaction
 * that carries a redeemer, every forced `UnusedRedeemer` rejection, and every
 * forced rejection with a redeemer whose reason is recorded at or after the
 * unused audit, is planned through the prover's verdict. An admitted forced
 * transaction carries no redeemers. */
import type * as SDK from "@al-ft/midgard-sdk/core";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import { directPurposeRule } from "../direct-purpose-family/replay.js";
import { type DirectPurposeSourceCoordinate } from "../direct-purpose-family/replay-support.js";
import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import {
  requireConvictingUnusedRedeemerProof,
  unusedRedeemerDetection,
} from "./prover.js";

export const UNUSED_REDEEMER_VIOLATION_ID = "unused-redeemer";

export type UnusedRedeemerCoordinate = DirectPurposeSourceCoordinate;

/** `<source kind>:<source index>:<raw field-8 index>`. */
export const unusedRedeemerDetectionId = (
  coordinate: UnusedRedeemerCoordinate,
  redeemerIndex: bigint,
): string =>
  `${UNUSED_REDEEMER_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${redeemerIndex.toString()}`;

const isUnusedRedeemerRejection = (verdict: SDK.OperatorVerdict): boolean =>
  verdict !== "ForcedTxValid" &&
  typeof verdict.ForcedTxInvalid.reason === "object" &&
  "UnusedRedeemer" in verdict.ForcedTxInvalid.reason;

/** A rejection whose reason some network context places at or after the
 * unused audit; the prover decides admission under the bound context. */
const auditPhaseRejection = (verdict: SDK.OperatorVerdict): boolean =>
  verdict !== "ForcedTxValid" &&
  claimedReasonReachesPhase(
    verdict.ForcedTxInvalid.reason,
    { body_network_mismatch: false },
    8,
  );

export const unusedRedeemerReplay = directPurposeRule({
  violationId: UNUSED_REDEEMER_VIOLATION_ID,
  candidate: (fields, verdict) =>
    verdict === undefined
      ? fields.hasRedeemer()
      : isUnusedRedeemerRejection(verdict) ||
        (auditPhaseRejection(verdict) && fields.hasRedeemer()),
  allowUnopened: (verdict) => verdict !== undefined,
  inspect: async (material, coordinate) => {
    const detection = await unusedRedeemerDetection(material);
    return detection === null
      ? null
      : {
          redeemerIndex: detection.redeemerIndex,
          detectionId: unusedRedeemerDetectionId(
            coordinate,
            detection.redeemerIndex,
          ),
        };
  },
  diagnostic: (prepared) =>
    `redeemer ${prepared.redeemerIndex.toString()} refutes the recorded verdict`,
});
export const {
  prepare: prepareUnusedRedeemerReplay,
  detect: detectUnusedRedeemerReplay,
} = unusedRedeemerReplay;

/** The `unusedRedeemer` workflow artifact: the retained payload, the
 * predecessor ledger and the coordinate, re-planned on every admission. */
export const UNUSED_REDEEMER_ARTIFACT_FAMILY = directPurposeArtifactFamily({
  label: "unusedRedeemer",
  artifactVersion: "midgard-unused-redeemer-workflow-artifact-v2",
  prepare: prepareUnusedRedeemerReplay,
  detect: detectUnusedRedeemerReplay,
  prove: (admitted, contracts, prover) =>
    requireConvictingUnusedRedeemerProof({
      material: admitted.material,
      contracts,
      prover,
      redeemerIndex: admitted.redeemerIndex,
    }),
});
