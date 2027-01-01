import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";

import type { HeldBlock } from "./held-blocks.js";

/** Read the header once, even when it names hundreds of blobs. The same
 * ordered lists feed the member and the read-only public listener. */
export const HELD_BLOCK_BY_HEADER = `
  FROM committee_blocks b
  CROSS JOIN LATERAL (
    SELECT array_agg(blob_id ORDER BY position) AS blob_ids,
           array_agg(byte_length ORDER BY position) AS byte_lengths
      FROM committee_block_blobs
     WHERE header_hash = b.header_hash
  ) AS refs
 WHERE b.header_hash = $1`;

export type HeldManifestRow = {
  readonly header: Buffer;
  readonly blob_ids: Buffer[] | null;
  readonly byte_lengths: number[] | null;
};

export const manifestOf = ({
  header,
  blob_ids,
  byte_lengths,
}: HeldManifestRow): Pick<HeldBlock, "header" | "blobs"> => ({
  header,
  blobs:
    blob_ids === null || byte_lengths === null
      ? []
      : blob_ids.map((blobId, index) => ({
          blobId,
          byteLength: byte_lengths[index]!,
        })),
});

/** The manifest of a held block, rebuilt from its row and blob list: what a
 * member and the public listener answer `manifest-by-header` with for it. */
export const heldBlockManifest = (
  deploymentFingerprint: string,
  block: Pick<HeldBlock, "header" | "blobs">,
): Buffer =>
  encodeDaBlockManifest({
    deploymentFingerprint: Buffer.from(deploymentFingerprint, "hex"),
    header: block.header,
    blobs: block.blobs,
  });
