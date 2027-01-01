/**
 * Canonical empty root constants for in-memory scratch MPF tries.
 */
import * as SDK from "@al-ft/midgard-sdk/core";

export const ROOT_KEY = "__root__";

export const MPF_EMPTY_ROOT_HEX = SDK.EMPTY_MERKLE_TREE_ROOT;

export const MPF_EMPTY_ROOT = Buffer.from(MPF_EMPTY_ROOT_HEX, "hex");

export const MPF_INTERNAL_NULL_ROOT_HEX = "00".repeat(32);

export const MPF_INTERNAL_NULL_ROOT = Buffer.alloc(32);
