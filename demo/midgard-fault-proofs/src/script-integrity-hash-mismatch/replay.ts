/** Complete `scriptIntegrityHashMismatch` replay of one block: every accepted
 * or forced-valid transaction, every forced rejection recording a script
 * integrity hash mismatch, and every forced rejection whose reason ranks after
 * the script-integrity phase, is planned through the prover's verdict. */
import type * as SDK from "@al-ft/midgard-sdk/core";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import {
  directPurposeRule,
  isRejection,
} from "../direct-purpose-family/replay.js";
import { type DirectPurposeSourceCoordinate } from "../direct-purpose-family/replay-support.js";
import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";
import {
  requireConvictingScriptIntegrityHashMismatchProof,
  scriptIntegrityHashMismatchDetection,
  scriptIntegrityHashMismatchPaging,
} from "./prover.js";

export const SCRIPT_INTEGRITY_HASH_MISMATCH_VIOLATION_ID =
  "script-integrity-hash-mismatch";

/** The script-integrity phase of the first-fault order. */
const SCRIPT_INTEGRITY_PHASE = 10;

export type ScriptIntegrityHashMismatchCoordinate =
  DirectPurposeSourceCoordinate;

/** `<violation>:<source kind>:<source index>`. */
export const scriptIntegrityHashMismatchDetectionId = (
  coordinate: ScriptIntegrityHashMismatchCoordinate,
): string =>
  `${SCRIPT_INTEGRITY_HASH_MISMATCH_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}`;

/** A rejection this family can contradict: one recording this reason, or one
 * whose reason ranks after the script-integrity phase. The network context
 * moves only `NetworkIdMismatch`, which ranks before it either way. */
const contradictableRejection = (verdict: SDK.OperatorVerdict) =>
  verdict !== "ForcedTxValid" &&
  (verdict.ForcedTxInvalid.reason === "ScriptIntegrityHashMismatch" ||
    claimedReasonReachesPhase(
      verdict.ForcedTxInvalid.reason,
      { body_network_mismatch: true },
      SCRIPT_INTEGRITY_PHASE + 1,
    ));

export const scriptIntegrityHashMismatchReplay = directPurposeRule({
  violationId: SCRIPT_INTEGRITY_HASH_MISMATCH_VIOLATION_ID,
  candidate: (_fields, verdict) =>
    verdict === undefined ||
    verdict === "ForcedTxValid" ||
    contradictableRejection(verdict),
  allowUnopened: isRejection,
  inspect: async (material, coordinate) => {
    const detection = await scriptIntegrityHashMismatchDetection(material);
    return detection === null
      ? null
      : {
          mismatch: detection.mismatch,
          detectionId: scriptIntegrityHashMismatchDetectionId(coordinate),
        };
  },
  diagnostic: (prepared) =>
    prepared.mismatch
      ? "the committed script integrity hash differs from the one the transaction's executions require"
      : "the forced rejection claims a script integrity hash mismatch the transaction does not have",
});
export const {
  prepare: prepareScriptIntegrityHashMismatchReplay,
  detect: detectScriptIntegrityHashMismatchReplay,
} = scriptIntegrityHashMismatchReplay;

/** The `scriptIntegrityHashMismatch` workflow artifact: the retained
 * payload, the predecessor ledger and the coordinate, re-planned on every
 * admission. */
export const SCRIPT_INTEGRITY_HASH_MISMATCH_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "scriptIntegrityHashMismatch",
    artifactVersion:
      "midgard-script-integrity-hash-mismatch-workflow-artifact-v2",
    prepare: prepareScriptIntegrityHashMismatchReplay,
    detect: detectScriptIntegrityHashMismatchReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingScriptIntegrityHashMismatchProof({
        material: admitted.material,
        contracts,
        prover,
      }),
    paging: scriptIntegrityHashMismatchPaging,
  });
