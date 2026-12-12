import { computeDaSha256Hash } from "@al-ft/midgard-core/da-transport";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import type { RoutedFieldPreimageLengthEvidence } from "./evidence.js";
import { forcedFieldPreimageLengthRawFinding } from "./evidence-forced.js";

/** Only a forced entry carries a claimed source alongside its full bytes.
 * A normal entry derives its entire field-length vector from the bytes. */
export const exactFieldPreimageLengthRawFinding = async ({
  observation,
  payloadEnvelopeCbor,
}: {
  readonly observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation;
  readonly payloadEnvelopeCbor: Uint8Array;
}): Promise<RoutedFieldPreimageLengthEvidence> => {
  const view = await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
  const forced = await forcedFieldPreimageLengthRawFinding({
    headerHash: observation.headerHash,
    header: observation.header,
    view,
  });
  if (forced === undefined) {
    throw new Error(
      "fieldPreimageLengthMismatch found no accepted forced mismatch",
    );
  }
  const payloadSha256 =
    computeDaSha256Hash(payloadEnvelopeCbor).toString("hex");
  return Object.freeze({
    ...forced,
    payloadEnvelopeSha256: payloadSha256,
    payloadSha256,
  });
};
