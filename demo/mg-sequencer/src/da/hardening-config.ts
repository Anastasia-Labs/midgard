import { Config } from "effect";

/** Where the sequencer keeps its blob files; read through `daBlobStoreRoot`. */
export const daBlobStoreConfig = Config.all({
  DA_BLOB_STORE_PATH: Config.string("DA_BLOB_STORE_PATH").pipe(
    Config.withDefault(""),
  ),
});

/**
 * The directory of the sequencer's blob files, which the DA thread writes
 * and the node's readers read. A node has no default: blobs
 * are durable state, so the operator names where they live.
 */
export const daBlobStoreRoot = (
  config: Readonly<{ DA_BLOB_STORE_PATH: string }>,
): string => {
  const root = config.DA_BLOB_STORE_PATH.trim();
  if (root.length === 0) {
    throw new Error("DA_BLOB_STORE_PATH is required for a sequencer");
  }
  return root;
};
