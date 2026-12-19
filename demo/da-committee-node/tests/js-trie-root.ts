import { Trie } from "@aiken-lang/merkle-patricia-forestry";
import * as SDK from "@al-ft/midgard-sdk/core";

import type { ScratchRootBuilder } from "../src/da/block-check.js";

/** The phas root of one BuildScratchRoot request from the JavaScript trie the
 * member builds today's roots with. It does not look for a repeated key. */
export const jsTrieRoot: ScratchRootBuilder = async (payload) => {
  const request = Buffer.from(
    payload.buffer,
    payload.byteOffset,
    payload.byteLength,
  );
  const count = request.readUInt32LE(0);
  if (count === 0) return SDK.EMPTY_MERKLE_TREE_ROOT;
  const leaves: { key: Buffer; value: Buffer }[] = [];
  let offset = 4;
  const field = () => {
    const length = request.readUInt32LE(offset);
    const value = request.subarray(offset + 4, offset + 4 + length);
    offset += 4 + length;
    return value;
  };
  for (let index = 0; index < count; index += 1) {
    leaves.push({ key: field(), value: field() });
  }
  return Buffer.from((await Trie.fromList(leaves)).hash).toString("hex");
};
