import { toBufferView } from "./codec.js";
import { HASH_BYTES } from "./protocol.js";
import type { DecodedPromotionRecord, NodeHash, StoredNode } from "./types.js";

const KIND_LEAF = 1;
const KIND_BRANCH = 2;

const NIBBLE_TO_HEX = Buffer.from("0123456789abcdef");
/** Holds one prefix, whose length is a byte, while it is decoded: appending
 * to a string instead would keep every intermediate piece alive. */
const PREFIX_DIGITS = Buffer.alloc(255);

const encodePrefixNibbles = (
  prefix: string,
  target: Buffer,
  offset: number,
): number => {
  target.writeUInt8(prefix.length, offset);
  let cursor = offset + 1;
  for (let index = 0; index < prefix.length; index += 1) {
    const code = prefix.charCodeAt(index);
    const nibble =
      code >= 48 && code <= 57
        ? code - 48
        : code >= 97 && code <= 102
          ? code - 87
          : -1;
    if (nibble < 0) {
      throw new Error(`MPF node has non-canonical prefix nibble at ${index}`);
    }
    target[cursor++] = nibble;
  }
  return cursor;
};

const decodeNodeAfterKind = (
  kind: number,
  buf: Buffer,
  startOffset: number,
  label: string,
): { readonly stored: StoredNode; readonly nextOffset: number } => {
  let offset = startOffset;
  if (offset >= buf.length) {
    throw new Error(`${label} prefix length is truncated`);
  }
  const prefixLength = buf.readUInt8(offset++);
  if (offset + prefixLength > buf.length) {
    throw new Error(`${label} prefix is truncated`);
  }
  for (let index = 0; index < prefixLength; index += 1) {
    const nibble = buf[offset + index]!;
    if (nibble > 15) {
      throw new Error(`${label} prefix is not canonical nibbles`);
    }
    PREFIX_DIGITS[index] = NIBBLE_TO_HEX[nibble]!;
  }
  const prefix = PREFIX_DIGITS.toString("latin1", 0, prefixLength);
  offset += prefixLength;

  if (kind === KIND_LEAF) {
    if (offset + 6 > buf.length) {
      throw new Error(`${label} leaf header is truncated`);
    }
    const keyLength = buf.readUInt16LE(offset);
    offset += 2;
    const valueLength = buf.readUInt32LE(offset);
    offset += 4;
    const end = offset + keyLength + valueLength;
    if (end > buf.length) {
      throw new Error(`${label} leaf payload is truncated`);
    }
    const key = buf.toString("hex", offset, offset + keyLength);
    offset += keyLength;
    const value = buf.toString("hex", offset, end);
    return {
      stored: { __kind: "Leaf", prefix, key, value },
      nextOffset: end,
    };
  }

  if (kind === KIND_BRANCH) {
    if (offset + 10 > buf.length) {
      throw new Error(`${label} branch header is truncated`);
    }
    const size = buf.readBigUInt64LE(offset);
    offset += 8;
    if (size > BigInt(Number.MAX_SAFE_INTEGER)) {
      throw new Error(`${label} branch size exceeds safe integer`);
    }
    const bitmap = buf.readUInt16LE(offset);
    offset += 2;
    const children: (NodeHash | null)[] = new Array<NodeHash | null>(16).fill(
      null,
    );
    for (let branch = 0; branch < 16; branch += 1) {
      if ((bitmap & (1 << branch)) === 0) continue;
      if (offset + HASH_BYTES > buf.length) {
        throw new Error(`${label} child hash is truncated`);
      }
      children[branch] = buf.toString("hex", offset, offset + HASH_BYTES);
      offset += HASH_BYTES;
    }
    return {
      stored: { __kind: "Branch", prefix, children, size: Number(size) },
      nextOffset: offset,
    };
  }

  throw new Error(`Unknown ${label} kind ${kind.toString()}`);
};

const writeHex = (
  output: Buffer,
  hex: string,
  offset: number,
  expectedBytes: number,
  field: string,
): number => {
  if (
    hex.length !== expectedBytes * 2 ||
    output.write(hex, offset, expectedBytes, "hex") !== expectedBytes
  ) {
    throw new Error(`MPF node has invalid ${field} hex`);
  }
  return offset + expectedBytes;
};

const encodeNodeInto = (
  node: StoredNode,
  hashHex: NodeHash | undefined,
): Buffer => {
  const hashLen = hashHex === undefined ? 0 : HASH_BYTES;
  if (node.__kind === "Leaf") {
    const keyBytes = node.key.length >>> 1;
    const valueBytes = node.value.length >>> 1;
    const output = Buffer.allocUnsafe(
      1 + hashLen + 1 + node.prefix.length + 2 + 4 + keyBytes + valueBytes,
    );
    let offset = 0;
    output[offset++] = KIND_LEAF;
    if (hashHex !== undefined) {
      offset = writeHex(output, hashHex, offset, HASH_BYTES, "hash");
    }
    offset = encodePrefixNibbles(node.prefix, output, offset);
    output.writeUInt16LE(keyBytes, offset);
    offset += 2;
    output.writeUInt32LE(valueBytes, offset);
    offset += 4;
    offset = writeHex(output, node.key, offset, keyBytes, "leaf key");
    writeHex(output, node.value, offset, valueBytes, "leaf value");
    return output;
  }

  let bitmap = 0;
  let childCount = 0;
  for (let index = 0; index < 16; index += 1) {
    if (node.children[index] !== null) {
      bitmap |= 1 << index;
      childCount += 1;
    }
  }
  const output = Buffer.allocUnsafe(
    1 + hashLen + 1 + node.prefix.length + 8 + 2 + childCount * HASH_BYTES,
  );
  let offset = 0;
  output[offset++] = KIND_BRANCH;
  if (hashHex !== undefined) {
    offset = writeHex(output, hashHex, offset, HASH_BYTES, "hash");
  }
  offset = encodePrefixNibbles(node.prefix, output, offset);
  output.writeBigUInt64LE(BigInt(node.size), offset);
  offset += 8;
  output.writeUInt16LE(bitmap, offset);
  offset += 2;
  for (let index = 0; index < 16; index += 1) {
    const child = node.children[index];
    if (child !== null && child !== undefined) {
      offset = writeHex(output, child, offset, HASH_BYTES, "child hash");
    }
  }
  return output;
};

/** Compact binary encoding of a `StoredNode` (without hash prefix), used by SQLite storage. */
export const encodeStoredNodeBody = (node: StoredNode): Buffer =>
  encodeNodeInto(node, undefined);

/** Decodes a compact binary `StoredNode` produced by `encodeStoredNodeBody`. */
export const decodeStoredNodeBody = (bytes: Uint8Array): StoredNode => {
  if (bytes.byteLength < 2) {
    throw new Error("Stored MPF node body is truncated");
  }
  const kind = bytes[0]!;
  const { stored, nextOffset } = decodeNodeAfterKind(
    kind,
    toBufferView(bytes),
    1,
    "Stored MPF node",
  );
  if (nextOffset !== bytes.byteLength) {
    throw new Error("Stored MPF node body has trailing bytes");
  }
  return stored;
};

const assertStoredNode = (value: unknown, hashHex: string): StoredNode => {
  if (typeof value !== "object" || value === null || !("__kind" in value)) {
    throw new Error(`MPF record ${hashHex} is not a node`);
  }
  const candidate = value as Record<string, unknown>;
  if (
    typeof candidate.prefix !== "string" ||
    !/^[0-9a-f]*$/.test(candidate.prefix)
  ) {
    throw new Error(`MPF record ${hashHex} has a non-canonical prefix`);
  }
  if (candidate.__kind === "Leaf") {
    if (
      typeof candidate.key !== "string" ||
      !/^(?:[0-9a-f]{2})*$/.test(candidate.key) ||
      typeof candidate.value !== "string" ||
      !/^(?:[0-9a-f]{2})*$/.test(candidate.value)
    ) {
      throw new Error(`MPF leaf ${hashHex} has invalid key/value hex`);
    }
    return {
      __kind: "Leaf",
      prefix: candidate.prefix,
      key: candidate.key,
      value: candidate.value,
    };
  }
  if (
    candidate.__kind !== "Branch" ||
    !Array.isArray(candidate.children) ||
    candidate.children.length !== 16 ||
    candidate.children.some(
      (child) => child !== null && !/^[0-9a-f]{64}$/.test(String(child)),
    ) ||
    !Number.isSafeInteger(candidate.size) ||
    Number(candidate.size) < 0
  ) {
    throw new Error(`MPF branch ${hashHex} is invalid`);
  }
  return {
    __kind: "Branch",
    prefix: candidate.prefix,
    children: candidate.children.map((child) =>
      child === null ? null : String(child),
    ),
    size: Number(candidate.size),
  };
};

/** Encodes a typed `StoredNode` with its 32-byte hash without redundant regex re-validation. */
export const encodeTrustedStoredNodeRecord = (
  hashHex: NodeHash,
  node: StoredNode,
): Buffer => encodeNodeInto(node, hashHex);

/** Validates an untrusted value and encodes it in the `architecture-g-owner` wire record format. */
export const encodeStoredNodeRecord = (
  hashHex: NodeHash,
  value: unknown,
): Buffer => encodeNodeInto(assertStoredNode(value, hashHex), hashHex);

const walkPromotionRecords = (
  bytes: Uint8Array,
  visit: (hashHex: NodeHash, stored: StoredNode) => void,
): void => {
  const buf = toBufferView(bytes);
  let offset = 0;
  while (offset < buf.length) {
    if (buf.length - offset < 34) {
      throw new Error("Native MPF promotion record is truncated");
    }
    const kind = buf.readUInt8(offset++);
    const hashHex = buf.toString("hex", offset, offset + HASH_BYTES);
    offset += HASH_BYTES;
    const { stored, nextOffset } = decodeNodeAfterKind(
      kind,
      buf,
      offset,
      "Native MPF promotion",
    );
    offset = nextOffset;
    visit(hashHex, stored);
  }
};

/** Parses concatenated `architecture-g-owner` promotion/node records. */
export const parsePromotionRecords = (
  bytes: Uint8Array,
): DecodedPromotionRecord[] => {
  const records: DecodedPromotionRecord[] = [];
  walkPromotionRecords(bytes, (hashHex, stored) => {
    records.push({ hashHex, stored });
  });
  return records;
};

/** Parses concatenated `architecture-g-owner` promotion records directly into a hash map. */
export const parsePromotionRecordsMap = (
  bytes: Uint8Array,
): Map<NodeHash, StoredNode> => {
  const nodes = new Map<NodeHash, StoredNode>();
  walkPromotionRecords(bytes, (hashHex, stored) => {
    nodes.set(hashHex, stored);
  });
  return nodes;
};
