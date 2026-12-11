import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";
import { Config } from "effect";

import { positiveSafeInteger } from "../artifact-schema.js";

/** A blank or unset `name` takes `fallback`. */
const positiveInteger = (name: string, fallback: number) =>
  Config.string(name).pipe(
    Config.withDefault(""),
    Config.mapAttempt((value) =>
      value.trim().length === 0
        ? fallback
        : positiveSafeInteger(Number(value), name),
    ),
  );

/**
 * The DA payload envelope settings. `makeConfig` parses them once with the
 * rest of the node configuration. The other DA settings (the committee,
 * owners, threshold and cosigner) are in `deploymentConfig`,
 * src/services/config.deployment.ts.
 */
export const daHardeningConfig = Config.all({
  MIDGARD_DA_PAYLOAD_ENVELOPE: Config.string(
    "MIDGARD_DA_PAYLOAD_ENVELOPE",
  ).pipe(
    Config.withDefault(""),
    Config.mapAttempt((value): DaPayloadEmissionMode => {
      const mode = value.trim() || "zstd";
      if (mode !== "identity" && mode !== "zstd") {
        throw new Error("MIDGARD_DA_PAYLOAD_ENVELOPE must be identity or zstd");
      }
      return mode;
    }),
  ),
  MIDGARD_DA_ZSTD_LEVEL: positiveInteger("MIDGARD_DA_ZSTD_LEVEL", 3).pipe(
    Config.validate({
      message: "MIDGARD_DA_ZSTD_LEVEL must be an integer in [1, 19]",
      validation: (level) => level <= 19,
    }),
  ),
});

/** Where the sequencer keeps its blob files; read through `daBlobStoreRoot`. */
export const daBlobStoreConfig = Config.all({
  DA_BLOB_STORE_PATH: Config.string("DA_BLOB_STORE_PATH").pipe(
    Config.withDefault(""),
  ),
});

/**
 * The directory of the sequencer's blob files, which the DA thread writes
 * and the node's readers read. A `committee-v1` node has no default: blobs
 * are durable state, so the operator names where they live.
 */
export const daBlobStoreRoot = (
  config: Readonly<{ DA_BLOB_STORE_PATH: string }>,
): string => {
  const root = config.DA_BLOB_STORE_PATH.trim();
  if (root.length === 0) {
    throw new Error("DA_BLOB_STORE_PATH is required for a committee-v1 node");
  }
  return root;
};
