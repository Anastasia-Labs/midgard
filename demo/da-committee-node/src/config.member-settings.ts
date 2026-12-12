import { isAbsolute } from "node:path";

import type { Env } from "./config.committee-config.js";
import { optionalNonEmpty } from "./config.operational-provider-identity.js";

/** The native trie builder the member checks block roots with: the
 * sequencer's owner binary, pinned by its SHA-256. */
export type NativeTrieBuilderConfig = Readonly<{
  binaryPath: string;
  binarySha256: string;
}>;

/** Where the owner binary is when the operator does not say: the native
 * package's release build, from this package's directory, as for the
 * sequencer. */
const DEFAULT_OWNER_BINARY_PATH =
  "../midgard-mpf-native/native/target/release/architecture-g-owner";

const SHA256_HEX = /^[0-9a-f]{64}$/;

/** What to set when the owner binary's pin is refused. */
const OWNER_PIN_REMEDY =
  "Build the owner with `node scripts/contrib.mjs native --package @al-ft/midgard-mpf-native` " +
  "from the repository root and pin its `sha256sum`; the release image ships the pin as " +
  "/app/native/architecture-g-owner.sha256.";

/** The member's blob directory (`DA_BLOB_STORE_PATH`): required, absolute.
 * The runtime refuses to start when it is not an existing directory. */
export const blobStorePathConfig = (env: Env): string => {
  const path = optionalNonEmpty(env.DA_BLOB_STORE_PATH);
  if (path === undefined) {
    throw new Error("DA_BLOB_STORE_PATH is required");
  }
  if (!isAbsolute(path)) {
    throw new Error("DA_BLOB_STORE_PATH must be an absolute directory path");
  }
  return path;
};

/** The native trie builder's binary (`MPF_NATIVE_OWNER_BINARY_PATH`) and its
 * pin (`MPF_NATIVE_OWNER_BINARY_SHA256`), the sequencer's settings. */
export const nativeTrieBuilderConfig = (env: Env): NativeTrieBuilderConfig => {
  const binaryPath =
    optionalNonEmpty(env.MPF_NATIVE_OWNER_BINARY_PATH) ??
    DEFAULT_OWNER_BINARY_PATH;
  const binarySha256 = optionalNonEmpty(env.MPF_NATIVE_OWNER_BINARY_SHA256);
  if (binarySha256 === undefined || !SHA256_HEX.test(binarySha256)) {
    throw new Error(
      `MPF_NATIVE_OWNER_BINARY_SHA256 must pin the native owner binary at ${binaryPath} as 64 lowercase hex characters. ${OWNER_PIN_REMEDY}`,
    );
  }
  return { binaryPath, binarySha256 };
};
