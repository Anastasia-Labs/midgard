import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

/**
 * Exact on-chain availability-challenge status carried by `StateQueueNode.availability_challenge`
 * (Aiken `availability_challenge.ChallengeStatus`). Absent (`null`) means no
 * availability challenge is open or has completed on this node; `celestia-v1`
 * deployments leave this field permanently `null`.
 */
export const DaAvailabilityChallengeStatusSchema = Data.Enum([
  Data.Object({
    Challenged: Data.Object({
      challenge_asset_name: Data.Bytes({ minLength: 32, maxLength: 32 }),
    }),
  }),
  Data.Object({
    Published: Data.Object({
      terminal_commitment: Data.Bytes({ minLength: 32, maxLength: 32 }),
    }),
  }),
]);
export type DaAvailabilityChallengeStatus = Data.Static<
  typeof DaAvailabilityChallengeStatusSchema
>;
export const DaAvailabilityChallengeStatus =
  asDataType<DaAvailabilityChallengeStatus>(
    DaAvailabilityChallengeStatusSchema,
  );

export type DaAvailabilityChallengeStatusKind =
  | "Unchallenged"
  | "Challenged"
  | "Published";

export const daAvailabilityChallengeStatusKind = (
  status: DaAvailabilityChallengeStatus | null,
): DaAvailabilityChallengeStatusKind => {
  if (status === null) return "Unchallenged";
  if ("Challenged" in status) return "Challenged";
  return "Published";
};

/**
 * Mirrors the state-queue validator's merge rule: a head merges whenever no
 * availability challenge is live (`null` or `Published`).
 */
export const daAvailabilityChallengePermitsMerge = (
  status: DaAvailabilityChallengeStatus | null,
): boolean => status === null || "Published" in status;

/** Canonical diagnostic/idempotency identity for a node's DA commitment + challenge status. */
export const daAvailabilityNodeIdentity = (
  daCommitment: string,
  challengeStatus: DaAvailabilityChallengeStatus | null,
): string => {
  if (challengeStatus === null) return `Committed:${daCommitment}`;
  if ("Challenged" in challengeStatus) {
    return `Challenged:${daCommitment}:${challengeStatus.Challenged.challenge_asset_name}`;
  }
  return `Published:${daCommitment}:${challengeStatus.Published.terminal_commitment}`;
};
