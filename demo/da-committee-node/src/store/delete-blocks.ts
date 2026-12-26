import type { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { SqlRow } from "@al-ft/midgard-l1-follower";

// Check each distinct blob only once, even when a page of expired blocks
// shares it. One reference outside this page suffices to keep its file.
const UNSHARED_BLOBS = `SELECT candidate.blob_id
  FROM (
    SELECT DISTINCT blob_id FROM committee_block_blobs
     WHERE header_hash = ANY($1::bytea[])
  ) candidate
 WHERE NOT EXISTS (
   SELECT 1 FROM committee_block_blobs held
    WHERE held.blob_id = candidate.blob_id AND held.header_hash <> ALL($1::bytea[])
 )`;

// The blob list goes with its block (`ON DELETE CASCADE`).
const DELETE_BLOCKS =
  "DELETE FROM committee_blocks WHERE header_hash = ANY($1::bytea[]) RETURNING 1 AS one";

const bytes = (value: unknown): Buffer => {
  if (!(value instanceof Uint8Array))
    throw new Error(`deleting blocks: not bytes: ${typeof value}`);
  return Buffer.from(value);
};

/**
 * Deletes held blocks under `LOCK_BLOCK_WRITES`: first any files named by
 * neither another row nor `isNamed`, then the rows and the blob
 * lists. `isNamed` answers for the blocks being collected and the backfill
 * in progress; a block stays named there until its hold has returned. The
 * caller takes the block write lock before it reads references at READ
 * COMMITTED, so no other hold can commit and drop its in-memory names
 * between the read and the synchronous check and unlink below. A stop
 * after the files go leaves the rows, and deleting again finishes the job.
 * Returns how many blocks it deleted.
 */
export const deleteHeldBlocksIn = async (
  query: (sql: string, params: [Buffer[]]) => Promise<SqlRow[]>,
  blobs: DaBlobStore,
  headerHashes: readonly Buffer[],
  isNamed: (blobId: Buffer) => boolean,
): Promise<number> => {
  if (headerHashes.length === 0) return 0;
  const hashes = [...headerHashes];
  const unshared = await query(UNSHARED_BLOBS, [hashes]);
  for (const row of unshared) {
    const blobId = bytes(row.blob_id);
    if (!isNamed(blobId)) blobs.removeSync(blobId);
  }
  return (await query(DELETE_BLOCKS, [hashes])).length;
};
