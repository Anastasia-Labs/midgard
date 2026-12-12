/** Complete `receivePurposeLanguage` replay of one block: every accepted
 * transaction that carries a redeemer and every forced rejection recording
 * `ReceivePurposePlutusV3Forbidden` is planned through the prover's verdict.
 * A forced transaction carries no redeemers, so no forced execution is
 * forbidden and only its recorded claim can convict. */
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { directPurposeArtifactFamily } from "../direct-purpose-family/artifact-family.js";
import { directPurposeRule } from "../direct-purpose-family/replay.js";
import { type DirectPurposeSourceCoordinate } from "../direct-purpose-family/replay-support.js";
import {
  receivePurposeLanguageDetection,
  requireConvictingReceivePurposeLanguageProof,
} from "./prover.js";

export const RECEIVE_PURPOSE_LANGUAGE_VIOLATION_ID =
  "receive-purpose-plutus-v3-forbidden";

export type ReceivePurposeLanguageCoordinate = DirectPurposeSourceCoordinate;

/** `<source kind>:<source index>:` then the forbidden execution's receive
 * ordinal, or `claim` for a recorded claim's verdict. */
export const receivePurposeLanguageDetectionId = (
  coordinate: ReceivePurposeLanguageCoordinate,
  observed: SDKFraudProof.DirectPurposeCoordinate | null,
): string =>
  `${RECEIVE_PURPOSE_LANGUAGE_VIOLATION_ID}:${coordinate.sourceKind.toString()}:${coordinate.sourceIndex.toString()}:${observed === null ? "claim" : observed.index.toString()}`;

const recordsReceiveLanguage = (verdict: SDK.OperatorVerdict): boolean =>
  verdict !== "ForcedTxValid" &&
  typeof verdict.ForcedTxInvalid.reason === "object" &&
  "ReceivePurposePlutusV3Forbidden" in verdict.ForcedTxInvalid.reason;

export const receivePurposeLanguageReplay = directPurposeRule({
  violationId: RECEIVE_PURPOSE_LANGUAGE_VIOLATION_ID,
  candidate: (fields, verdict) =>
    verdict === undefined
      ? fields.hasRedeemer()
      : recordsReceiveLanguage(verdict),
  allowUnopened: () => false,
  inspect: async (material, coordinate) => {
    const detection = await receivePurposeLanguageDetection(material);
    return detection === null
      ? null
      : {
          observed: detection.observed,
          detectionId: receivePurposeLanguageDetectionId(
            coordinate,
            detection.observed,
          ),
        };
  },
  diagnostic: (prepared) =>
    prepared.observed === null
      ? "the forced rejection records a receive-language outcome the transaction does not have"
      : `receive purpose ${prepared.observed.index.toString()} executes a PlutusV3 source with a redeemer`,
});
export const {
  prepare: prepareReceivePurposeLanguageReplay,
  detect: detectReceivePurposeLanguageReplay,
} = receivePurposeLanguageReplay;

/** The `receivePurposeLanguage` workflow artifact: the retained
 * payload, the predecessor ledger and the coordinate, re-planned on every
 * admission. */
export const RECEIVE_PURPOSE_LANGUAGE_ARTIFACT_FAMILY =
  directPurposeArtifactFamily({
    label: "receivePurposeLanguage",
    artifactVersion: "midgard-receive-purpose-language-workflow-artifact-v2",
    prepare: prepareReceivePurposeLanguageReplay,
    detect: detectReceivePurposeLanguageReplay,
    prove: (admitted, contracts, prover) =>
      requireConvictingReceivePurposeLanguageProof({
        material: admitted.material,
        contracts,
        prover,
        ...(admitted.observed === null ? {} : { observed: admitted.observed }),
      }),
  });
