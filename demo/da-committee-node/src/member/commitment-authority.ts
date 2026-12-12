import type { CommitteeConfig } from "../config.committee-config.js";

/**
 * What fixes the signed availability commitment besides the block itself: the
 * deployment identity and the response geometry. The committee's bond is the
 * pooled DA bond, so the commitment names no bond owner.
 */
export type DaAvailabilityCommitmentAuthority = Readonly<{
  deploymentIdentity: string;
  responseGeometry: Readonly<{
    chunkByteLength: number;
    trancheByteLength: number;
    maxTrancheCount: number;
  }>;
}>;

/** The commitment authority of the configured deployment. */
export const daAvailabilityCommitmentAuthorityFromConfig = (
  config: Pick<
    CommitteeConfig,
    "midgardNodeDeployment" | "availabilityChallenge"
  >,
): DaAvailabilityCommitmentAuthority => ({
  deploymentIdentity: config.midgardNodeDeployment.hubOraclePolicyId,
  responseGeometry: config.availabilityChallenge.responseGeometry,
});
