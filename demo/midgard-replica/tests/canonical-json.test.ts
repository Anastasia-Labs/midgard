import { createHash } from "node:crypto";

import { describe, expect, it } from "vitest";

import {
  watcherCanonicalJson,
  WatcherDurableStoreError,
  watcherSha256CanonicalJson,
} from "../src/canonical-json.js";

const deepFreeze = <T>(value: T): T => {
  if (value === null || typeof value !== "object") return value;
  if (Array.isArray(value)) {
    for (const item of value) deepFreeze(item);
  } else {
    for (const child of Object.values(value as Record<string, unknown>)) {
      deepFreeze(child);
    }
  }
  return Object.freeze(value);
};

const referenceSha256 = (value: unknown): string =>
  createHash("sha256").update(watcherCanonicalJson(value)).digest("hex");

describe("watcherSha256CanonicalJson streaming parity", () => {
  it("matches sha256(watcherCanonicalJson(value)) bit-for-bit cold and warm", () => {
    const sharedFrozenItem = deepFreeze({
      z: "last",
      a: "first",
      nested: { b: true, a: null, list: [1, "two", { k: "v" }] },
    });
    const largeFrozenArray = deepFreeze(
      Array.from({ length: 500 }, () => sharedFrozenItem),
    );
    const cases: readonly unknown[] = [
      null,
      true,
      false,
      0,
      42,
      'hello\n"world"\\slash',
      [],
      {},
      deepFreeze([]),
      deepFreeze({}),
      sharedFrozenItem,
      largeFrozenArray,
      // Frozen parent wrapping a >64 frozen array exercises streaming without
      // materializing a single combined multi-element buffer.
      Object.freeze({ z: 1, items: largeFrozenArray, a: "ok" }),
      {
        mixed: [sharedFrozenItem, { mutable: "yes", order: 2 }],
        empty: [],
        z: 1,
        a: 2,
      },
    ];
    for (const value of cases) {
      // Cold streaming call FIRST (before watcherCanonicalJson can warm any WeakMap).
      const cold = watcherSha256CanonicalJson(value);
      const warm = watcherSha256CanonicalJson(value);
      const expected = referenceSha256(value);
      expect(cold).toBe(expected);
      expect(warm).toBe(expected);
    }
  });

  it("never caches a frozen container with a mutable child across mutations", () => {
    const mutableChild = { count: 1, tag: "before" };
    const frozenParent = Object.freeze({ child: mutableChild, ok: true });
    const frozenList = Object.freeze([mutableChild]);

    const beforeParent = watcherSha256CanonicalJson(frozenParent);
    const beforeList = watcherSha256CanonicalJson(frozenList);
    expect(beforeParent).toBe(referenceSha256(frozenParent));
    expect(beforeList).toBe(referenceSha256(frozenList));

    mutableChild.count = 2;
    mutableChild.tag = "after";

    const afterParent = watcherSha256CanonicalJson(frozenParent);
    const afterList = watcherSha256CanonicalJson(frozenList);
    expect(afterParent).not.toBe(beforeParent);
    expect(afterList).not.toBe(beforeList);
    expect(afterParent).toBe(referenceSha256(frozenParent));
    expect(afterList).toBe(referenceSha256(frozenList));
  });

  it("rejects invalid values with identical WatcherDurableStoreError paths", () => {
    const cycle: Record<string, unknown> = {};
    cycle.self = cycle;
    const withGetter = Object.defineProperty({}, "x", {
      enumerable: true,
      get: () => 1,
    });
    const sparse = new Array<number>(2);
    sparse[1] = 1;
    const invalidCases: readonly unknown[] = [
      Number.NaN,
      1.5,
      undefined,
      cycle,
      withGetter,
      sparse,
      new Proxy({ a: 1 }, {}),
    ];
    for (const bad of invalidCases) {
      let jsonError: unknown;
      let shaError: unknown;
      try {
        watcherCanonicalJson(bad);
      } catch (error) {
        jsonError = error;
      }
      try {
        watcherSha256CanonicalJson(bad);
      } catch (error) {
        shaError = error;
      }
      expect(jsonError).toBeInstanceOf(WatcherDurableStoreError);
      expect(shaError).toBeInstanceOf(WatcherDurableStoreError);
      expect((shaError as WatcherDurableStoreError).path).toBe(
        (jsonError as WatcherDurableStoreError).path,
      );
    }
  });
});
