import { createHash } from "node:crypto";
import { isProxy } from "node:util/types";

export type WatcherDurableStoreErrorCode = "invalid_field";

export class WatcherDurableStoreError extends Error {
  readonly code: WatcherDurableStoreErrorCode;
  readonly path: string;

  constructor(code: WatcherDurableStoreErrorCode, path: string) {
    super(`Watcher durable store rejected: ${code} at ${path}`);
    this.name = "WatcherDurableStoreError";
    this.code = code;
    this.path = path;
  }
}

const fail = (code: WatcherDurableStoreErrorCode, path: string): never => {
  throw new WatcherDurableStoreError(code, path);
};

type JsonRecord = Record<string, unknown>;

const plainRecord = (value: unknown, path: string): JsonRecord => {
  if (typeof value !== "object" || value === null || Array.isArray(value)) {
    fail("invalid_field", path);
  }
  const candidate = value as object;
  const prototype = Object.getPrototypeOf(candidate);
  if (prototype !== Object.prototype && prototype !== null) {
    fail("invalid_field", path);
  }
  if (Reflect.ownKeys(candidate).length !== Object.keys(candidate).length) {
    fail("invalid_field", path);
  }
  return value as JsonRecord;
};

// Reuse only encodings whose entire reachable JSON tree has been validated
// and is frozen. A frozen container with a mutable child is never cacheable.
// Weak keys let discarded snapshot revisions and their encodings be collected.
const immutableCanonicalJson = new WeakMap<object, string>();
const immutableCanonicalBuffers = new WeakMap<object, Buffer>();
const nonCacheableFrozen = new WeakSet<object>();
const validatedFrozenArrays = new WeakSet<object>();
const validatedFrozenRecords = new WeakSet<object>();

const OPEN_BRACE = Buffer.from("{");
const CLOSE_BRACE = Buffer.from("}");
const OPEN_BRACKET = Buffer.from("[");
const CLOSE_BRACKET = Buffer.from("]");
const COMMA = Buffer.from(",");
const COLON = Buffer.from(":");

const validateArray = (value: unknown[], path: string): void => {
  if (validatedFrozenArrays.has(value)) return;
  if (Object.getPrototypeOf(value) !== Array.prototype) {
    fail("invalid_field", path);
  }
  const ownKeys = Reflect.ownKeys(value);
  if (ownKeys.length !== value.length + 1) {
    fail("invalid_field", path);
  }
  for (const key of ownKeys) {
    if (key === "length") continue;
    if (
      typeof key !== "string" ||
      !/^(?:0|[1-9][0-9]*)$/u.test(key) ||
      Number(key) >= value.length
    ) {
      fail("invalid_field", path);
    }
  }
  for (let index = 0; index < value.length; index += 1) {
    const descriptor = Object.getOwnPropertyDescriptor(value, index.toString());
    if (
      descriptor === undefined ||
      !descriptor.enumerable ||
      descriptor.get !== undefined ||
      descriptor.set !== undefined
    ) {
      fail("invalid_field", `${path}.${index}`);
    }
  }
  if (Object.isFrozen(value)) validatedFrozenArrays.add(value);
};

const validateRecord = (value: unknown, path: string): JsonRecord => {
  if (
    typeof value === "object" &&
    value !== null &&
    validatedFrozenRecords.has(value)
  ) {
    return value as JsonRecord;
  }
  const record = plainRecord(value, path);
  for (const key of Object.keys(record)) {
    const descriptor = Object.getOwnPropertyDescriptor(record, key);
    if (
      descriptor === undefined ||
      !descriptor.enumerable ||
      descriptor.get !== undefined ||
      descriptor.set !== undefined
    ) {
      fail("invalid_field", `${path}.${key}`);
    }
  }
  if (Object.isFrozen(record)) validatedFrozenRecords.add(record);
  return record;
};

const canonicalJson = (
  value: unknown,
  path = "$",
  ancestors = new WeakSet<object>(),
): string => {
  if (
    value === null ||
    typeof value === "boolean" ||
    typeof value === "string"
  ) {
    return JSON.stringify(value);
  }
  if (typeof value === "number") {
    if (!Number.isSafeInteger(value)) {
      fail("invalid_field", path);
    }
    return value.toString();
  }
  if (typeof value !== "object" || value === null) {
    fail("invalid_field", path);
  }
  const objectValue = value as object;
  if (isProxy(objectValue)) {
    fail("invalid_field", path);
  }
  if (ancestors.has(objectValue)) {
    fail("invalid_field", path);
  }
  const cached = immutableCanonicalJson.get(objectValue);
  if (cached !== undefined) return cached;
  ancestors.add(objectValue);
  let immutable = Object.isFrozen(objectValue);
  const encodeChild = (child: unknown, childPath: string): string => {
    const encoded = canonicalJson(child, childPath, ancestors);
    if (
      typeof child === "object" &&
      child !== null &&
      !immutableCanonicalJson.has(child)
    ) {
      immutable = false;
    }
    return encoded;
  };
  let result: string;
  if (Array.isArray(value)) {
    validateArray(value, path);
    result = `[${value
      .map((member, index) => encodeChild(member, `${path}.${index}`))
      .join(",")}]`;
  } else {
    const record = validateRecord(value, path);
    result = `{${Object.keys(record)
      .sort()
      .map(
        (key) =>
          `${JSON.stringify(key)}:${encodeChild(record[key], `${path}.${key}`)}`,
      )
      .join(",")}}`;
  }
  ancestors.delete(objectValue);
  if (immutable) immutableCanonicalJson.set(objectValue, result);
  return result;
};

type ByteSink = (chunk: Buffer | string) => void;

/**
 * Single-pass streaming canonical JSON writer. Caches UTF-8 buffers bottom-up
 * for small deeply-frozen subtrees while streaming large arrays (> 64 entries)
 * and shallowly-frozen containers without materializing giant buffers or
 * walking any subtree twice. Returns true iff `value` was safely cacheable as
 * a single deeply-immutable buffer.
 */
const streamCanonicalJson = (
  sink: ByteSink,
  value: unknown,
  path = "$",
  ancestors = new WeakSet<object>(),
): boolean => {
  if (
    value === null ||
    typeof value === "boolean" ||
    typeof value === "string"
  ) {
    sink(JSON.stringify(value));
    return true;
  }
  if (typeof value === "number") {
    if (!Number.isSafeInteger(value)) {
      fail("invalid_field", path);
    }
    sink(value.toString());
    return true;
  }
  if (typeof value !== "object" || value === null) {
    fail("invalid_field", path);
  }
  const objectValue = value as object;
  if (isProxy(objectValue)) {
    fail("invalid_field", path);
  }
  if (ancestors.has(objectValue)) {
    fail("invalid_field", path);
  }
  const isLargeArray = Array.isArray(value) && value.length > 64;
  if (!isLargeArray) {
    const cachedBuf = immutableCanonicalBuffers.get(objectValue);
    if (cachedBuf !== undefined) {
      sink(cachedBuf);
      return true;
    }
    const cachedStr = immutableCanonicalJson.get(objectValue);
    if (cachedStr !== undefined) {
      const buf = Buffer.from(cachedStr, "utf8");
      immutableCanonicalBuffers.set(objectValue, buf);
      sink(buf);
      return true;
    }
  }
  const attemptCache =
    !isLargeArray &&
    Object.isFrozen(objectValue) &&
    !nonCacheableFrozen.has(objectValue);
  const chunks: Buffer[] | null = attemptCache ? [] : null;
  const childSink: ByteSink =
    chunks === null
      ? sink
      : (chunk) => {
          chunks.push(
            typeof chunk === "string" ? Buffer.from(chunk, "utf8") : chunk,
          );
        };

  ancestors.add(objectValue);
  let allChildrenCacheable = attemptCache;
  if (Array.isArray(value)) {
    validateArray(value, path);
    childSink(OPEN_BRACKET);
    for (let index = 0; index < value.length; index += 1) {
      if (index > 0) childSink(COMMA);
      if (
        !streamCanonicalJson(
          childSink,
          value[index],
          `${path}.${index}`,
          ancestors,
        )
      ) {
        allChildrenCacheable = false;
      }
    }
    childSink(CLOSE_BRACKET);
  } else {
    const record = validateRecord(value, path);
    const keys = Object.keys(record).sort();
    childSink(OPEN_BRACE);
    for (let index = 0; index < keys.length; index += 1) {
      const key = keys[index]!;
      if (index > 0) childSink(COMMA);
      childSink(JSON.stringify(key));
      childSink(COLON);
      if (
        !streamCanonicalJson(
          childSink,
          record[key],
          `${path}.${key}`,
          ancestors,
        )
      ) {
        allChildrenCacheable = false;
      }
    }
    childSink(CLOSE_BRACE);
  }
  ancestors.delete(objectValue);

  if (chunks !== null) {
    if (allChildrenCacheable) {
      const buf = Buffer.concat(chunks);
      immutableCanonicalBuffers.set(objectValue, buf);
      sink(buf);
      return true;
    }
    nonCacheableFrozen.add(objectValue);
    for (const chunk of chunks) sink(chunk);
  }
  return false;
};

export const watcherCanonicalJson = (value: unknown): string =>
  canonicalJson(value);

export const watcherSha256CanonicalJson = (value: unknown): string => {
  const hash = createHash("sha256");
  streamCanonicalJson((chunk) => {
    if (typeof chunk === "string") hash.update(chunk, "utf8");
    else hash.update(chunk);
  }, value);
  return hash.digest("hex");
};

export const watcherSameCanonicalJson = (
  left: unknown,
  right: unknown,
): boolean => {
  try {
    return watcherCanonicalJson(left) === watcherCanonicalJson(right);
  } catch {
    return false;
  }
};
