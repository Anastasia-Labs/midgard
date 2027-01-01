import {
  MIDGARD_RETENTION_WINDOW,
  RETENTION_MS_PER_DAY,
} from "@al-ft/midgard-core";

/**
 * Committee deployments prune SQL history on the canonical recovery window.
 * Derived bundles and other backends keep the existing opt-in default. The
 * manifest's DA promise separately controls block manifests and their blobs.
 */
export const resolveHousekeepingRetentionDays = ({
  configured,
  hasCommitteeManifest,
}: {
  readonly configured: number | undefined;
  readonly hasCommitteeManifest: boolean;
}): number =>
  configured ??
  (hasCommitteeManifest ? MIDGARD_RETENTION_WINDOW.retentionDays : 0);

export const computeRetentionCutoff = (
  now: Date,
  retentionDays: number,
): Date => new Date(now.getTime() - retentionDays * RETENTION_MS_PER_DAY);

/**
 * Cutoff for a block's block_time below which it is no longer challengeable:
 * maturity counts from the commit, so a catch-up block whose end is far
 * behind stays challengeable for the full window.
 *
 * Derived from block maturity plus the worst-case proof-time BOUND (half
 * maturity). The measured dispute schedule is never used here.
 */
export const computeChallengeableCutoff = (now: Date): Date =>
  new Date(now.getTime() - MIDGARD_RETENTION_WINDOW.requiredRetentionMs);

/**
 * The housekeeping cutoff: the older of the retention window's cutoff and
 * the challengeability cutoff, so no housekeeping prune ever reaches a record
 * still inside the DA challenge horizon, whatever window was configured.
 */
export const computeHousekeepingCutoff = (
  now: Date,
  retentionDays: number,
): Date => {
  const retention = computeRetentionCutoff(now, retentionDays);
  const challengeable = computeChallengeableCutoff(now);
  return retention.getTime() < challengeable.getTime()
    ? retention
    : challengeable;
};
