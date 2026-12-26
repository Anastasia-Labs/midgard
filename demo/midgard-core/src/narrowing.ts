/**
 * Narrowing helpers for the handful of standard-library predicates that hand
 * back `any`.
 *
 * `Array.isArray`, `Object.getPrototypeOf` and `JSON.parse` are all declared to
 * produce `any`, so the very checks written to make untrusted input safe are
 * what let `any` back in — and from there it spreads silently through every
 * value derived from it. Each helper here does the same runtime check with a
 * result type that stops at `unknown`.
 *
 * These exist so the `no-unsafe-*` ESLint rules can stay on: see the ratcheted
 * package list in `demo/eslint.config.mjs`.
 */

/**
 * `Array.isArray` is declared `value is any[]`, so narrowing an `unknown` with
 * it produces an array of `any`. This keeps the elements `unknown`.
 */
export const isUnknownArray = (value: unknown): value is readonly unknown[] =>
  Array.isArray(value);

/**
 * `Object.getPrototypeOf` is declared to return `any`. A plain-record check
 * only ever compares the result against `Object.prototype` or `null`, so
 * `unknown` carries everything a caller needs.
 */
export const prototypeOf = (value: object): unknown =>
  Object.getPrototypeOf(value) as unknown;

/**
 * True for a `{}`-prototype object with no symbol keys — the shape Midgard
 * admits wherever it hashes or canonicalises a decoded record. Arrays and
 * class instances are rejected.
 */
export const isPlainRecord = (
  value: unknown,
): value is Record<string, unknown> => {
  if (typeof value !== "object" || value === null || Array.isArray(value)) {
    return false;
  }
  const prototype = prototypeOf(value);
  if (prototype !== Object.prototype && prototype !== null) {
    return false;
  }
  return Reflect.ownKeys(value).length === Object.keys(value).length;
};

/**
 * How a record's own keys differ from `keys`: the required keys it lacks and
 * the keys it has beyond them, each in order. Both are empty when they match.
 */
export const recordKeyMismatch = (
  record: Readonly<Record<string, unknown>>,
  keys: readonly string[],
): Readonly<{ missing: readonly string[]; unknown: readonly string[] }> => {
  const expected = new Set(keys);
  return {
    missing: keys.filter(
      (key) => !Object.prototype.hasOwnProperty.call(record, key),
    ),
    unknown: Object.keys(record).filter((key) => !expected.has(key)),
  };
};

/** `value` when it is a plain record whose own keys are exactly `keys`. */
export const exactRecord = (
  value: unknown,
  keys: readonly string[],
): Record<string, unknown> | null => {
  if (!isPlainRecord(value)) return null;
  const { missing, unknown } = recordKeyMismatch(value, keys);
  return missing.length === 0 && unknown.length === 0 ? value : null;
};

/**
 * `JSON.parse` is declared to return `any`. Decoded JSON is untrusted input and
 * has to be validated regardless, so `unknown` is the honest result type.
 */
export const parseJsonUnknown = (text: string): unknown =>
  JSON.parse(text) as unknown;
