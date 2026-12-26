import { createHash } from "node:crypto";

/** SHA-256 digests; strings are hashed as UTF-8. */
export const sha256 = (value: string | Uint8Array): Buffer =>
  createHash("sha256").update(value).digest();

export const sha256Hex = (value: string | Uint8Array): string =>
  createHash("sha256").update(value).digest("hex");
