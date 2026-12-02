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
  const chunks: Buffer[] = [Buffer.from([0x5f])];
  for (let offset = 0; offset < bytes.length; offset += PLUTUS_BYTES_CHUNK) {
    const slice = bytes.subarray(
      offset,
      Math.min(offset + PLUTUS_BYTES_CHUNK, bytes.length),
    );
    chunks.push(encodeHead(2, BigInt(slice.length)), Buffer.from(slice));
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
