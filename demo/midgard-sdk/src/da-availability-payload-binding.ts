import { daAvailabilityCommitmentHash } from "./availability-challenge.assert-canonical-da-availability-commitment.js";
import { daAvailabilityPublishedTerminalCommitment } from "./availability-challenge.assert-canonical-da-availability-publication-datum.js";
import { buildDaAvailabilityCommitment } from "./availability-challenge.build-da-availability-commitment.js";
import type { DaAvailabilityResponseGeometry } from "./availability-challenge.da-availability-tranche-datum-schema.js";
import type { DaAvailabilityChallengeStatus } from "./da-availability-state.js";

/** The deployment inputs a committee availability commitment is built from. */
export type DaPayloadAvailabilityAuthority = Readonly<{
  /** The hub oracle policy id the committee signs for. */
  deploymentIdentity: string;
  responseGeometry: DaAvailabilityResponseGeometry;
}>;

/**
 * How a block's DA payload bytes stand against its state-queue node's
 * committee `da_commitment` (and optional `Published` terminal commitment):
 * - `bound`: the commitment rebuilt from the bytes matches the node's
 *   `da_commitment` (and, when `Published`, also its `terminal_commitment`);
 * - `mismatch`: the bytes do not rebuild that commitment.
 */
export type DaPayloadAvailabilityBinding = "bound" | "mismatch";

export const daPayloadAvailabilityBinding = (input: {
  readonly daCommitment: string;
  readonly availabilityChallenge?: DaAvailabilityChallengeStatus | null;
  readonly authority: DaPayloadAvailabilityAuthority;
  readonly headerHash: string;
  readonly payload: Uint8Array;
}): DaPayloadAvailabilityBinding => {
  try {
    const rebuilt = buildDaAvailabilityCommitment({
      deploymentIdentity: input.authority.deploymentIdentity,
      headerHash: input.headerHash,
      payload: input.payload,
      responseGeometry: input.authority.responseGeometry,
    });
    const actualCommitmentHash = daAvailabilityCommitmentHash(rebuilt);
    if (
      actualCommitmentHash.toLowerCase() !== input.daCommitment.toLowerCase()
    ) {
      return "mismatch";
    }
    const challenge = input.availabilityChallenge ?? null;
    if (challenge !== null && "Published" in challenge) {
      const actualTerminal = daAvailabilityPublishedTerminalCommitment(rebuilt);
      if (
        actualTerminal.toLowerCase() !==
        challenge.Published.terminal_commitment.toLowerCase()
      ) {
        return "mismatch";
      }
    }
    return "bound";
  } catch {
    return "mismatch";
  }
};
