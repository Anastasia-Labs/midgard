import {
  type NormalizedTimeRange,
  normalizeNativeTxValidityRange,
  type VerdictSubject,
  verdictSubjectIsCanonical,
} from "@al-ft/midgard-sdk/fraud-proof";

import { claimedReasonReachesPhase } from "../evidence/claimed-coordinate.js";

export type InvalidRangeReason =
  | "ValidityIntervalMalformed"
  | "ValidityIntervalExcludesBlockSlot";

export type InvalidRangeEvidence = Readonly<{
  subject: VerdictSubject;
  blockSlot: bigint;
  normalizedRange: NormalizedTimeRange;
}>;

export const invalidRangeFaultForReason = (
  reason: InvalidRangeReason,
  range: NormalizedTimeRange,
  slot: bigint,
): boolean => {
  if (reason === "ValidityIntervalMalformed") return range === "InvalidRange";
  if (range === "InvalidRange" || range === "Always") return false;
  if ("ClosedRange" in range)
    return range.ClosedRange.lower > slot || range.ClosedRange.upper < slot;
  if ("FromNegInf" in range) return range.FromNegInf.upper < slot;
  return range.ToPosInf.lower > slot;
};

export const prepareInvalidRangeEvidence = ({
  subject,
  blockSlot,
  txBody,
  bodyNetworkMismatch = false,
}: Readonly<{
  subject: VerdictSubject;
  blockSlot: bigint;
  txBody: Parameters<typeof normalizeNativeTxValidityRange>[0];
  bodyNetworkMismatch?: boolean;
}>): InvalidRangeEvidence => {
  if (!verdictSubjectIsCanonical(subject))
    throw new Error("invalidRange: verdict subject is not canonical");
  if (subject.direction === 1n) {
    const reason = subject.rejection_reason;
    if (reason === null)
      throw new Error("invalidRange: typed rejection reason changed");
    if (
      reason !== "ValidityIntervalMalformed" &&
      reason !== "ValidityIntervalExcludesBlockSlot"
    ) {
      if (
        !claimedReasonReachesPhase(
          reason,
          { body_network_mismatch: bodyNetworkMismatch },
          4,
        )
      )
        throw new Error("invalidRange: typed rejection reason changed");
    }
  } else if (subject.direction !== 0n || subject.rejection_reason !== null) {
    throw new Error("invalidRange: direction/reason polarity changed");
  }
  return Object.freeze({
    subject,
    blockSlot,
    normalizedRange: normalizeNativeTxValidityRange(txBody),
  });
};

export const invalidRangeEvidenceCloses = (
  evidence: InvalidRangeEvidence,
): boolean => {
  const reason = evidence.subject.rejection_reason;
  const isInvalidRange = evidence.normalizedRange === "InvalidRange";
  const excludesSlot = invalidRangeFaultForReason(
    "ValidityIntervalExcludesBlockSlot",
    evidence.normalizedRange,
    evidence.blockSlot,
  );
  if (evidence.subject.direction === 0n) {
    return isInvalidRange || excludesSlot;
  }
  if (reason === null) return false;
  if (reason === "ValidityIntervalMalformed") return !isInvalidRange;
  if (reason === "ValidityIntervalExcludesBlockSlot") return !excludesSlot;
  // Compound Direction-B fault (`InvalidRange.hs` `step_02`):
  // `InvalidRange` beats `phase > 3`, `excludesSlot` beats `phase >= 7`.
  return (
    (isInvalidRange &&
      claimedReasonReachesPhase(reason, { body_network_mismatch: false }, 4)) ||
    (excludesSlot &&
      claimedReasonReachesPhase(reason, { body_network_mismatch: false }, 7))
  );
};
