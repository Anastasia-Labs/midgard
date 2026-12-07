import { computeHash28, HASH28_LENGTH } from "./codec/hash.js";

/**
 * 25-byte domain prefix (`0xff || "MidgardBridgedL1PolicyV1"`) for L1-bridged
 * policies on L2. Leading byte `0xff` is disjoint from every Cardano
 * (`0x00..0x7f`) and Midgard (`0x80..0xfe`) script hash version tag.
 *
 * Twin of `bridged_l1_policy_domain_v1` in
 * `onchain/aiken/lib/midgard/bridged-asset-v1.ak`.
 */
export const BRIDGED_L1_POLICY_DOMAIN_V1 = Buffer.from(
  "ff4d696467617264427269646765644c31506f6c6963795631",
  "hex",
);

export const POLICY_ID_HEX_PATTERN = /^[0-9a-f]{56}$/iu;

export const isPolicyIdHex = (value: string): boolean =>
  POLICY_ID_HEX_PATTERN.test(value);

const BRIDGED_L1_POLICY_PREIMAGE_BYTES =
  BRIDGED_L1_POLICY_DOMAIN_V1.length + HASH28_LENGTH;

/**
 * Derive the canonical 28-byte (56-hex-char, lowercase) L2 policy ID for a
 * 28-byte L1 native policy ID. ADA (`""`) is never passed here; only non-ADA
 * L1 policies are derived, while `asset_name` is preserved verbatim.
 */
export const deriveBridgedL1PolicyId = (l1PolicyIdHex: string): string => {
  if (!isPolicyIdHex(l1PolicyIdHex)) {
    throw new Error(
      `L1 policy id must be 28 bytes (56 hex chars), got ${l1PolicyIdHex.length} chars`,
    );
  }
  const preimage = Buffer.allocUnsafe(BRIDGED_L1_POLICY_PREIMAGE_BYTES);
  BRIDGED_L1_POLICY_DOMAIN_V1.copy(preimage, 0);
  preimage.write(l1PolicyIdHex, BRIDGED_L1_POLICY_DOMAIN_V1.length, "hex");
  return computeHash28(preimage).toString("hex");
};
