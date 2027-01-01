import { sha256 as nobleSha256 } from "@noble/hashes/sha2.js";

// Asked of the process, not imported: browsers bundle this module too.
const nodeHash =
  typeof process === "undefined"
    ? undefined
    : process.getBuiltinModule?.("node:crypto")?.hash;

/**
 * SHA-256 from Node's own `crypto`, about 10x faster on a mebibyte, or from
 * `@noble/hashes` in a runtime that has none. The digest is read as hex because
 * `Buffer.from` runs slower throughout the process once it has copied a buffer
 * that `hash` made.
 */
export const sha256 = (message: Uint8Array): Uint8Array =>
  nodeHash === undefined
    ? nobleSha256(message)
    : Buffer.from(nodeHash("sha256", message, "hex"), "hex");
