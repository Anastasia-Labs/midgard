import { concatDaBlobs } from "@al-ft/midgard-core/da-blob";
import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import * as SDK from "@al-ft/midgard-sdk/da";

import type { HeldBlocks } from "../store/held-blocks.js";

/** The member's held blocks and their blob files, which a challenge is answered from. */
export type HeldBlockReads = Readonly<{
  held: Pick<HeldBlocks, "lookup">;
  blobs: Pick<DaBlobStore, "read">;
}>;

/**
 * The bytes the member holds for the header `commitment` names: the blobs of
 * its held block, read in manifest order and concatenated, checked against
 * `commitment`. `undefined` when the member holds no block for the header.
 * A held blob whose file is missing or does not hash to its id, and bytes
 * that do not match `commitment`, are the member's own fault and throw.
 */
export const heldAvailabilityPayload = async (
  args: HeldBlockReads &
    Readonly<{
      deploymentIdentity: string;
      commitment: SDK.DaAvailabilityCommitment;
    }>,
): Promise<Buffer | undefined> => {
  const { commitment } = args;
  if (commitment.deployment_identity !== args.deploymentIdentity) {
    throw new Error("availability commitment belongs to another deployment");
  }
  const block = await args.held.lookup(
    Buffer.from(commitment.header_hash, "hex"),
  );
  if (block === undefined) {
    return undefined;
  }
  const blobs: Buffer[] = [];
  for (const { blobId } of block.blobs) {
    const bytes = await args.blobs.read(blobId);
    if (bytes === undefined) {
      throw new Error(
        `held block ${commitment.header_hash} names blob ${Buffer.from(blobId).toString("hex")}, whose file is missing or does not match its id`,
      );
    }
    blobs.push(bytes);
  }
  const payload = concatDaBlobs(blobs);
  if (!SDK.verifyDaAvailabilityPayloadCommitment({ commitment, payload })) {
    throw new Error(
      `held block ${commitment.header_hash} does not match the challenged commitment`,
    );
  }
  return payload;
};
