/**
 * A lenient, span-preserving CBOR reader for Cardano L1 blocks.
 *
 * L1 blocks are not Midgard-canonical: wallets emit indefinite-length arrays
 * and byte strings, and non-minimal heads. This reader accepts every
 * well-formed RFC 8949 item and reports byte offsets, so callers can take the
 * exact slice of any item. Skipping is iterative, so a deeply nested datum or
 * redeemer cannot exhaust the call stack.
 */

export class CborReadError extends Error {
  constructor(message: string, offset: number) {
    super(`${message} at offset ${offset}`);
    this.name = "CborReadError";
  }
}

export type CborHead = Readonly<{
  major: number;
  /** The argument; for an indefinite head, -1. */
  value: bigint;
  indefinite: boolean;
  /** Offset just after the head (and after a definite string's argument). */
  next: number;
}>;

const BREAK = 0xff;

const majorAt = (bytes: Uint8Array, offset: number): number =>
  (bytes[offset] as number) >> 5;

const isIndefinite = (bytes: Uint8Array, offset: number): boolean =>
  ((bytes[offset] as number) & 0x1f) === 31;

/** The offset just after the head at `offset`, which must be well formed. */
const headEnd = (bytes: Uint8Array, offset: number): number => {
  if (offset >= bytes.length) throw new CborReadError("unexpected end", offset);
  const info = (bytes[offset] as number) & 0x1f;
  if (info < 24) return offset + 1;
  if (info === 31) {
    const major = majorAt(bytes, offset);
    if (major === 0 || major === 1 || major === 6)
      throw new CborReadError("indefinite length on a non-container", offset);
    return offset + 1;
  }
  if (info > 27) throw new CborReadError("reserved additional info", offset);
  const next = offset + 1 + (1 << (info - 24));
  if (next > bytes.length) throw new CborReadError("truncated head", offset);
  return next;
};

export const readHead = (bytes: Uint8Array, offset: number): CborHead => {
  const next = headEnd(bytes, offset);
  const major = majorAt(bytes, offset);
  if (isIndefinite(bytes, offset))
    return { major, value: -1n, indefinite: true, next };
  const info = (bytes[offset] as number) & 0x1f;
  let value = info < 24 ? BigInt(info) : 0n;
  for (let index = offset + 1; index < next; index += 1)
    value = (value << 8n) | BigInt(bytes[index] as number);
  return { major, value, indefinite: false, next };
};

/**
 * The argument of the definite head at `offset` that ends at `next`, as a
 * number. One past the safe integers is refused, named at `refusedAt`.
 */
const smallArgument = (
  bytes: Uint8Array,
  offset: number,
  next: number,
  refusedAt: number,
): number => {
  const info = (bytes[offset] as number) & 0x1f;
  if (info < 24) return info;
  let value = 0;
  for (let index = offset + 1; index < next; index += 1)
    value = value * 256 + (bytes[index] as number);
  if (value > Number.MAX_SAFE_INTEGER)
    throw new CborReadError("length too large", refusedAt);
  return value;
};

/** The offset just after the item that starts at `offset`. */
export const skipItem = (bytes: Uint8Array, offset: number): number => {
  // Items still due before the innermost indefinite container (or the whole
  // item) may end, and the same count for each one around it.
  let due = 1;
  const outer: number[] = [];
  let position = offset;
  for (;;) {
    if (due === 0) {
      if (outer.length === 0) return position;
      if (bytes[position] === BREAK) {
        position += 1;
        due = outer.pop() as number;
        continue;
      }
      due = 1;
    }
    const start = position;
    position = headEnd(bytes, start);
    due -= 1;
    const major = majorAt(bytes, start);
    if (isIndefinite(bytes, start)) {
      if (major === 7) throw new CborReadError("unexpected break", start);
      outer.push(due);
      due = 0;
    } else if (major === 2 || major === 3) {
      position += smallArgument(bytes, start, position, position);
      if (position > bytes.length)
        throw new CborReadError("truncated item", position);
    } else if (major === 4)
      due += smallArgument(bytes, start, position, position);
    else if (major === 5)
      due += smallArgument(bytes, start, position, position) * 2;
    else if (major === 6) due += 1;
  }
};

/** Offsets of each element of the array at `offset`, and its end. */
export const readArray = (
  bytes: Uint8Array,
  offset: number,
): { items: number[]; end: number } => {
  const start = headEnd(bytes, offset);
  if (majorAt(bytes, offset) !== 4)
    throw new CborReadError("expected an array", offset);
  const items: number[] = [];
  let position = start;
  if (isIndefinite(bytes, offset)) {
    while (bytes[position] !== BREAK) {
      if (position >= bytes.length)
        throw new CborReadError("unterminated array", position);
      items.push(position);
      position = skipItem(bytes, position);
    }
    return { items, end: position + 1 };
  }
  const length = smallArgument(bytes, offset, start, offset);
  for (let index = 0; index < length; index += 1) {
    items.push(position);
    position = skipItem(bytes, position);
  }
  return { items, end: position };
};

/** Key and value offsets of each entry of the map at `offset`. */
export const readMap = (
  bytes: Uint8Array,
  offset: number,
): { entries: { key: number; value: number }[]; end: number } => {
  const start = headEnd(bytes, offset);
  if (majorAt(bytes, offset) !== 5)
    throw new CborReadError("expected a map", offset);
  const entries: { key: number; value: number }[] = [];
  let position = start;
  const readEntry = () => {
    const key = position;
    const value = skipItem(bytes, key);
    position = skipItem(bytes, value);
    entries.push({ key, value });
  };
  if (isIndefinite(bytes, offset)) {
    while (bytes[position] !== BREAK) {
      if (position >= bytes.length)
        throw new CborReadError("unterminated map", position);
      readEntry();
    }
    return { entries, end: position + 1 };
  }
  const length = smallArgument(bytes, offset, start, offset);
  for (let index = 0; index < length; index += 1) readEntry();
  return { entries, end: position };
};

export const readUint = (bytes: Uint8Array, offset: number): bigint => {
  const head = readHead(bytes, offset);
  if (head.major !== 0) throw new CborReadError("expected an unsigned", offset);
  return head.value;
};

export const readSmallUint = (bytes: Uint8Array, offset: number): number => {
  const next = headEnd(bytes, offset);
  if (majorAt(bytes, offset) !== 0)
    throw new CborReadError("expected an unsigned", offset);
  return smallArgument(bytes, offset, next, offset);
};

export const readInt = (bytes: Uint8Array, offset: number): bigint => {
  const head = readHead(bytes, offset);
  if (head.major === 0) return head.value;
  if (head.major === 1) return -1n - head.value;
  throw new CborReadError("expected an integer", offset);
};

/** A byte string's content; indefinite strings are concatenated. */
export const readBytes = (bytes: Uint8Array, offset: number): Buffer => {
  const start = headEnd(bytes, offset);
  if (majorAt(bytes, offset) !== 2)
    throw new CborReadError("expected bytes", offset);
  if (!isIndefinite(bytes, offset)) {
    const end = start + smallArgument(bytes, offset, start, offset);
    if (end > bytes.length) throw new CborReadError("truncated bytes", offset);
    return Buffer.from(bytes.subarray(start, end));
  }
  const chunks: Buffer[] = [];
  let position = start;
  while (bytes[position] !== BREAK) {
    if (position >= bytes.length)
      throw new CborReadError("unterminated bytes", position);
    const content = headEnd(bytes, position);
    if (majorAt(bytes, position) !== 2 || isIndefinite(bytes, position))
      throw new CborReadError("bad indefinite bytes chunk", position);
    const end = content + smallArgument(bytes, position, content, position);
    if (end > bytes.length)
      throw new CborReadError("truncated bytes", position);
    chunks.push(Buffer.from(bytes.subarray(content, end)));
    position = end;
  }
  return Buffer.concat(chunks);
};

/** A tag's number and the offset of the tagged item. */
export const readTag = (
  bytes: Uint8Array,
  offset: number,
): { tag: bigint; item: number } => {
  const head = readHead(bytes, offset);
  if (head.major !== 6) throw new CborReadError("expected a tag", offset);
  return { tag: head.value, item: head.next };
};

/** The offset of the item, skipping one optional tag `tag`. */
export const untag = (
  bytes: Uint8Array,
  offset: number,
  tag: bigint,
): number => {
  const head = readHead(bytes, offset);
  return head.major === 6 && head.value === tag ? head.next : offset;
};

export const isNull = (bytes: Uint8Array, offset: number): boolean =>
  bytes[offset] === 0xf6;

export const slice = (bytes: Uint8Array, start: number, end: number): Buffer =>
  Buffer.from(bytes.subarray(start, end));
