import {
  HASH_BYTES,
  type StoredNode,
} from "./service.normalize-owner-options.js";

const nibbleOfCharCode = (code: number): number =>
  code <= 57 ? code - 48 : (code | 32) - 87;

export const encodeStoredNode = (hashHex: string, value: unknown): Buffer => {
  const node = value as StoredNode;
  const prefixLen = node.prefix.length;
  if (node.__kind === "Leaf") {
    const keyLen = node.key.length >>> 1;
    const valLen = node.value.length >>> 1;
    const output = Buffer.allocUnsafe(
      1 + HASH_BYTES + 1 + prefixLen + 2 + 4 + keyLen + valLen,
    );
    let offset = 0;
    output[offset++] = 1;
    output.write(hashHex, offset, HASH_BYTES, "hex");
    offset += HASH_BYTES;
    output[offset++] = prefixLen;
    for (let i = 0; i < prefixLen; i += 1) {
      output[offset++] = nibbleOfCharCode(node.prefix.charCodeAt(i));
    }
    output.writeUInt16LE(keyLen, offset);
    offset += 2;
    output.writeUInt32LE(valLen, offset);
    offset += 4;
    if (keyLen > 0) {
      output.write(node.key, offset, keyLen, "hex");
      offset += keyLen;
    }
    if (valLen > 0) {
      output.write(node.value, offset, valLen, "hex");
    }
    return output;
  }
  let bitmap = 0;
  let childCount = 0;
  for (let i = 0; i < 16; i += 1) {
    if (node.children[i] !== null) {
      bitmap |= 1 << i;
      childCount += 1;
    }
  }
  const output = Buffer.allocUnsafe(
    1 + HASH_BYTES + 1 + prefixLen + 8 + 2 + childCount * HASH_BYTES,
  );
  let offset = 0;
  output[offset++] = 2;
  output.write(hashHex, offset, HASH_BYTES, "hex");
  offset += HASH_BYTES;
  output[offset++] = prefixLen;
  for (let i = 0; i < prefixLen; i += 1) {
    output[offset++] = nibbleOfCharCode(node.prefix.charCodeAt(i));
  }
  output.writeBigUInt64LE(BigInt(node.size), offset);
  offset += 8;
  output.writeUInt16LE(bitmap, offset);
  offset += 2;
  for (let i = 0; i < 16; i += 1) {
    const child = node.children[i];
    if (child !== null && child !== undefined) {
      output.write(child, offset, HASH_BYTES, "hex");
      offset += HASH_BYTES;
    }
  }
  return output;
};
