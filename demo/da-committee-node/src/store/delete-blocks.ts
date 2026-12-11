import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { SqlTx } from "@al-ft/midgard-l1-follower";

// The blobs of the blocks being deleted that no row of another block names.
const UNSHARED_BLOBS = `SELECT DISTINCT l.blob_id
  FROM committee_block_blobs l
 WHERE l.header_hash = ANY(?::bytea[])
   AND NOT EXISTS (
     SELECT 1 FROM committee_block_blobs o
      WHERE o.blob_id = l.blob_id AND o.header_hash <> ALL(?::bytea[])
   )`;

// The blob list goes with its block (`ON DELETE CASCADE`).
const DELETE_BLOCKS =
  "DELETE FROM committee_blocks WHERE header_hash = ANY(?::bytea[]) RETURNING 1 AS one";

const bytes = (value: unknown): Buffer => {
  if (!(value instanceof Uint8Array))
    throw new Error(`deleting blocks: not bytes: ${typeof value}`);
  return Buffer.from(value);
};

/**
 * Deletes held blocks in `tx`: first the files of their blobs that no other
 * block's row names and `isNamed` does not name, then their rows and blob
 * lists. `isNamed` answers for the blocks being collected and the backfill
 * in progress; a block stays named there until its hold has returned. The
 * other rows are read first, then `isNamed` is asked and the files unlinked
 * in one synchronous step, so a block that starts naming a blob meanwhile is
 * seen: by the read once its hold has committed, by `isNamed` before. The
 * read must see the rows other connections have committed by then, and the
 * deletes `tx` has made already, so `tx` runs at READ COMMITTED. A stop
 * after the files go leaves the rows, and deleting again finishes the job.
 * Returns how many blocks it deleted.
 */
export const deleteHeldBlocksIn = async (
  tx: SqlTx,
  blobs: DaBlobStore,
  headerHashes: readonly Buffer[],
  isNamed: (blobId: Buffer) => boolean,
): Promise<number> => {
  if (headerHashes.length === 0) return 0;
  const hashes = [...headerHashes];
  const unshared = await tx.query(UNSHARED_BLOBS, [hashes, hashes]);
  for (const row of unshared) {
    const blobId = bytes(row.blob_id);
    if (!isNamed(blobId)) blobs.removeSync(blobId);
  }
  return (await tx.query(DELETE_BLOCKS, [hashes])).length;
};
