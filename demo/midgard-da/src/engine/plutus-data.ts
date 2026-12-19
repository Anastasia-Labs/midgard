/**
 * Minimal Lucid-free canonical Plutus Data CBOR encoder matching Aiken's
 * `builtin.serialise_data`. Only covers the Plutus Data constructors needed
 * by DA commitments and withdraw-zero `da_verifier` redeemers.
 */

export type PlutusData =
  | bigint
  | Uint8Array
  | readonly PlutusData[]
  | { readonly constr: number; readonly fields: readonly PlutusData[] };

export const plutusConstr = (
  constr: number,
  fields: readonly PlutusData[],
): PlutusData => ({ constr, fields });

const PLUTUS_BYTES_CHUNK = 64;

const encodeHead = (majorType: number, arg: bigint): Buffer => {
  const high = majorType << 5;
  if (arg < 24n) return Buffer.from([high | Number(arg)]);
  if (arg <= 0xffn) return Buffer.from([high | 24, Number(arg)]);
  if (arg <= 0xffffn) {
    const out = Buffer.alloc(3);
    out[0] = high | 25;
    out.writeUInt16BE(Number(arg), 1);
    return out;
  }
  if (arg <= 0xffff_ffffn) {
    const out = Buffer.alloc(5);
    out[0] = high | 26;
    out.writeUInt32BE(Number(arg), 1);
    return out;
  }
  if (arg <= 0xffff_ffff_ffff_ffffn) {
    const out = Buffer.alloc(9);
    out[0] = high | 27;
    out.writeBigUInt64BE(arg, 1);
    return out;
  }
  throw new RangeError(`CBOR argument out of uint64 range: ${arg.toString()}`);
};

const encodeBigInt = (value: bigint): Buffer => {
  if (value >= 0n) {
    if (value <= 0xffff_ffff_ffff_ffffn) return encodeHead(0, value);
    const hex = value.toString(16);
    const padded = hex.length % 2 === 0 ? hex : `0${hex}`;
    const magnitude = Buffer.from(padded, "hex");
    return Buffer.concat([
      encodeHead(6, 2n),
      encodeHead(2, BigInt(magnitude.length)),
      magnitude,
    ]);
  }
  const inverted = -1n - value;
  if (inverted <= 0xffff_ffff_ffff_ffffn) return encodeHead(1, inverted);
  const hex = inverted.toString(16);
  const padded = hex.length % 2 === 0 ? hex : `0${hex}`;
  const magnitude = Buffer.from(padded, "hex");
  return Buffer.concat([
    encodeHead(6, 3n),
    encodeHead(2, BigInt(magnitude.length)),
    magnitude,
  ]);
};

const encodeBytes = (bytes: Uint8Array): Buffer => {
  if (bytes.length <= PLUTUS_BYTES_CHUNK) {
    return Buffer.concat([encodeHead(2, BigInt(bytes.length)), bytes]);
  }
  const chunks: Uint8Array[] = [Buffer.from([0x5f])];
  for (let offset = 0; offset < bytes.length; offset += PLUTUS_BYTES_CHUNK) {
    const slice = bytes.subarray(
      offset,
      Math.min(offset + PLUTUS_BYTES_CHUNK, bytes.length),
    );
    chunks.push(encodeHead(2, BigInt(slice.length)), slice);
  }
  chunks.push(Buffer.from([0xff]));
  return Buffer.concat(chunks);
};

const encodeList = (items: readonly PlutusData[]): Buffer => {
  if (items.length === 0) return Buffer.from([0x80]);
  return Buffer.concat([
    Buffer.from([0x9f]),
    ...items.map(serialisePlutusData),
    Buffer.from([0xff]),
  ]);
};

const encodeConstr = (tag: number, fields: readonly PlutusData[]): Buffer => {
  if (!Number.isSafeInteger(tag) || tag < 0) {
    throw new RangeError(`Invalid Plutus constructor tag: ${String(tag)}`);
  }
  const encodedFields = encodeList(fields);
  if (tag < 7) {
    return Buffer.concat([encodeHead(6, BigInt(121 + tag)), encodedFields]);
  }
  if (tag < 128) {
    return Buffer.concat([
      encodeHead(6, BigInt(1280 + (tag - 7))),
      encodedFields,
    ]);
  }
  return Buffer.concat([
    encodeHead(6, 102n),
    encodeHead(4, 2n),
    encodeBigInt(BigInt(tag)),
    encodedFields,
  ]);
};

/** Serialise a `PlutusData` value to Aiken-canonical Plutus Data CBOR bytes. */
export const serialisePlutusData = (value: PlutusData): Buffer => {
  if (typeof value === "bigint") return encodeBigInt(value);
  if (value instanceof Uint8Array) return encodeBytes(value);
  if ("constr" in value) return encodeConstr(value.constr, value.fields);
  return encodeList(value);
};

export const hexBytes = (hex: string): Buffer => Buffer.from(hex, "hex");

const safeLength = (value: bigint): number => {
  if (value > BigInt(Number.MAX_SAFE_INTEGER)) {
    throw new RangeError("CBOR length exceeds safe integer");
  }
  return Number(value);
};

const readCborHead = (
  bytes: Uint8Array,
  offset: number,
): {
  readonly major: number;
  readonly ai: number;
  readonly value: bigint;
  readonly next: number;
} => {
  if (offset >= bytes.length) {
    throw new RangeError("Unexpected end of CBOR input");
  }
  const head = bytes[offset]!;
  const major = head >> 5;
  const ai = head & 0x1f;
  if (ai < 24) return { major, ai, value: BigInt(ai), next: offset + 1 };
  if (ai === 24) {
    if (offset + 2 > bytes.length) throw new RangeError("Truncated CBOR uint8");
    return { major, ai, value: BigInt(bytes[offset + 1]!), next: offset + 2 };
  }
  if (ai === 25) {
    if (offset + 3 > bytes.length) {
      throw new RangeError("Truncated CBOR uint16");
    }
    return {
      major,
      ai,
      value: BigInt((bytes[offset + 1]! << 8) | bytes[offset + 2]!),
      next: offset + 3,
    };
  }
  if (ai === 26) {
    if (offset + 5 > bytes.length) {
      throw new RangeError("Truncated CBOR uint32");
    }
    const v =
      (bytes[offset + 1]! * 0x100_0000 +
        ((bytes[offset + 2]! << 16) |
          (bytes[offset + 3]! << 8) |
          bytes[offset + 4]!)) >>>
      0;
    return { major, ai, value: BigInt(v), next: offset + 5 };
  }
  if (ai === 27) {
    if (offset + 9 > bytes.length) {
      throw new RangeError("Truncated CBOR uint64");
    }
    const hi = BigInt(
      (bytes[offset + 1]! * 0x100_0000 +
        ((bytes[offset + 2]! << 16) |
          (bytes[offset + 3]! << 8) |
          bytes[offset + 4]!)) >>>
        0,
    );
    const lo = BigInt(
      (bytes[offset + 5]! * 0x100_0000 +
        ((bytes[offset + 6]! << 16) |
          (bytes[offset + 7]! << 8) |
          bytes[offset + 8]!)) >>>
        0,
    );
    return { major, ai, value: (hi << 32n) | lo, next: offset + 9 };
  }
  if (ai === 31) return { major, ai, value: -1n, next: offset + 1 };
  throw new RangeError(`Unsupported CBOR additional info ${ai.toString()}`);
};

/** Skip one complete CBOR item starting at `offset` and return the byte offset after it. */
export const skipCborItem = (bytes: Uint8Array, offset: number): number => {
  const { major, ai, value, next } = readCborHead(bytes, offset);
  if (major === 0 || major === 1) {
    if (ai === 31) throw new RangeError("Indefinite integer is invalid CBOR");
    return next;
  }
  if (major === 2 || major === 3) {
    if (ai === 31) {
      let cur = next;
      while (cur < bytes.length && bytes[cur] !== 0xff) {
        const chunk = readCborHead(bytes, cur);
        if (chunk.major !== major || chunk.ai === 31) {
          throw new RangeError("Invalid indefinite byte/text string chunk");
        }
        cur = chunk.next + safeLength(chunk.value);
        if (cur > bytes.length) throw new RangeError("Truncated CBOR chunk");
      }
      if (cur >= bytes.length) {
        throw new RangeError("Unterminated indefinite byte/text string");
      }
      return cur + 1;
    }
    const end = next + safeLength(value);
    if (end > bytes.length) throw new RangeError("Truncated CBOR byte/text");
    return end;
  }
  if (major === 4) {
    let cur = next;
    if (ai === 31) {
      while (cur < bytes.length && bytes[cur] !== 0xff) {
        cur = skipCborItem(bytes, cur);
      }
      if (cur >= bytes.length) {
        throw new RangeError("Unterminated indefinite CBOR array");
      }
      return cur + 1;
    }
    const len = safeLength(value);
    for (let i = 0; i < len; i++) cur = skipCborItem(bytes, cur);
    return cur;
  }
  if (major === 5) {
    let cur = next;
    if (ai === 31) {
      while (cur < bytes.length && bytes[cur] !== 0xff) {
        cur = skipCborItem(bytes, cur);
        cur = skipCborItem(bytes, cur);
      }
      if (cur >= bytes.length) {
        throw new RangeError("Unterminated indefinite CBOR map");
      }
      return cur + 1;
    }
    const len = safeLength(value);
    for (let i = 0; i < len; i++) {
      cur = skipCborItem(bytes, cur);
      cur = skipCborItem(bytes, cur);
    }
    return cur;
  }
  if (major === 6) {
    if (ai === 31) throw new RangeError("Indefinite tag is invalid CBOR");
    return skipCborItem(bytes, next);
  }
  if (major === 7) {
    if (ai === 31) throw new RangeError("Unexpected CBOR break byte");
    return next;
  }
  throw new RangeError(`Unknown CBOR major type ${major.toString()}`);
};

/**
 * Enter a Plutus `Constr(0, [...])` at `offset` and return the byte offset of
 * its first field (plus whether the field list is indefinite or its fixed length).
 */
export const enterPlutusConstr0 = (
  bytes: Uint8Array,
  offset: number,
): { readonly fieldsOffset: number; readonly length: number | null } => {
  const tag = readCborHead(bytes, offset);
  if (tag.major !== 6 || tag.ai === 31) {
    throw new RangeError("Expected Plutus Constr CBOR tag");
  }
  let listOffset: number;
  if (tag.value === 121n) {
    listOffset = tag.next;
  } else if (tag.value === 102n) {
    const pair = readCborHead(bytes, tag.next);
    if (pair.major !== 4 || pair.value !== 2n) {
      throw new RangeError("Invalid general Plutus Constr tag 102 wrapper");
    }
    const index = readCborHead(bytes, pair.next);
    if (index.major !== 0 || index.value !== 0n) {
      throw new RangeError("Expected Plutus Constr index 0");
    }
    listOffset = index.next;
  } else {
    throw new RangeError(
      `Expected Plutus Constr(0) tag 121, got tag ${tag.value.toString()}`,
    );
  }
  const arr = readCborHead(bytes, listOffset);
  if (arr.major !== 4) {
    throw new RangeError("Expected CBOR array for Plutus Constr fields");
  }
  return {
    fieldsOffset: arr.next,
    length: arr.ai === 31 ? null : safeLength(arr.value),
  };
};
