import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  configureCommitMpfRuntime,
  currentScratchRuntime,
} from "../src/mpf/engine-config.js";
import { assertNativeOwnerRuntimeMemoryBudget } from "../src/services/mpf-native-owner/index.js";
import {
  NATIVE_OWNER_PIN_REMEDY,
  requirePinnedNativeOwnerBinary,
} from "../src/services/native-mpf-startup.js";
import { buildAuthenticatedRootFromEncodedEntries } from "../src/workers/commit-block-header/transition-roots.js";

describe("commit MPF runtime configuration", () => {
  it("keeps insert mode local to the commit", async () => {
    const runtime = await Effect.runPromise(
      Effect.scoped(
        Effect.gen(function* () {
          yield* configureCommitMpfRuntime(
            { MPF_SCRATCH_BUILD: "insert" },
            {
              buildScratchRoot: async () => {
                throw new Error("unexpected native root");
              },
            },
          );
          return yield* currentScratchRuntime;
        }),
      ),
    );
    expect(runtime).toEqual({ mode: "insert" });
    expect(await Effect.runPromise(currentScratchRuntime)).toEqual({
      mode: "fromlist",
    });
  });

  it("routes nonempty deposit roots through the configured worker owner", async () => {
    const entries = [{ key: Buffer.from("a"), value: Buffer.from("b") }];
    const seen: unknown[] = [];
    const root =
      "f40d3057d68369de2c0856d0538432390785f323b1a262bdbe31d5a2bcaa4d49";
    const build = buildAuthenticatedRootFromEncodedEntries(
      "DepositsRootDomain",
      entries,
    );
    const built = await Effect.runPromise(
      Effect.scoped(
        Effect.gen(function* () {
          yield* configureCommitMpfRuntime(
            { MPF_SCRATCH_BUILD: "fromlist" },
            {
              buildScratchRoot: async (items) => {
                seen.push(items);
                return root;
              },
            },
          );
          return yield* build;
        }),
      ),
    );
    // Landing verifies the same data after the worker port has closed.
    const landed = await Effect.runPromise(build);
    expect(landed).toEqual(built);
    expect(seen).toEqual([entries]);
    expect(built.phasRoot).toBe(root);
    expect(built.count).toBe(1n);
  });

  const pinned = {
    MPF_NATIVE_OWNER_BINARY_PATH: "/app/native/architecture-g-owner",
    MPF_NATIVE_OWNER_BINARY_SHA256: "ab".repeat(32),
  };

  it("accepts a native owner pinned by path and SHA-256", async () => {
    await expect(
      Effect.runPromise(requirePinnedNativeOwnerBinary(pinned)),
    ).resolves.toBeUndefined();
  });

  it.each([
    ["an unset SHA-256", { MPF_NATIVE_OWNER_BINARY_SHA256: "" }, /SHA256/],
    [
      "an uppercase SHA-256",
      { MPF_NATIVE_OWNER_BINARY_SHA256: "AB".repeat(32) },
      /SHA256/,
    ],
    [
      "a truncated SHA-256",
      { MPF_NATIVE_OWNER_BINARY_SHA256: "ab".repeat(31) },
      /SHA256/,
    ],
    ["an empty binary path", { MPF_NATIVE_OWNER_BINARY_PATH: " " }, /PATH/],
  ])(
    "refuses to start the native owner from %s",
    async (_, override, error) => {
      await expect(
        Effect.runPromise(
          requirePinnedNativeOwnerBinary({ ...pinned, ...override }),
        ),
      ).rejects.toThrow(error);
    },
  );

  it.each([
    ["an unset SHA-256", { MPF_NATIVE_OWNER_BINARY_SHA256: "" }],
    ["an empty binary path", { MPF_NATIVE_OWNER_BINARY_PATH: " " }],
  ])(
    "names where to find the owner pin when refusing %s",
    async (_, override) => {
      const refusal = await Effect.runPromise(
        Effect.flip(requirePinnedNativeOwnerBinary({ ...pinned, ...override })),
      );
      expect(refusal.message).toContain(NATIVE_OWNER_PIN_REMEDY);
      // The remedy covers both supported runs: the image's shipped pin and
      // a host build.
      expect(NATIVE_OWNER_PIN_REMEDY).toContain(
        "/app/native/architecture-g-owner.sha256",
      );
      expect(NATIVE_OWNER_PIN_REMEDY).toContain(
        "node scripts/contrib.mjs native --package @al-ft/midgard-mpf-native",
      );
      expect(NATIVE_OWNER_PIN_REMEDY).toContain("sha256sum");
    },
  );

  it("enforces custom owner nodeCacheBytes in runtime memory budget checks", () => {
    const giB = 1024 * 1024 * 1024;
    expect(() =>
      assertNativeOwnerRuntimeMemoryBudget({
        cgroup: { kind: "finite", limitBytes: 8 * giB },
        v8HeapLimitBytes: 4 * giB,
        nodeCacheBytes: 4 * giB,
      }),
    ).toThrow(/owner_cache_bytes=4294967296/);
    expect(() =>
      assertNativeOwnerRuntimeMemoryBudget({
        cgroup: { kind: "finite", limitBytes: 12 * giB },
        v8HeapLimitBytes: 4 * giB,
        nodeCacheBytes: 4 * giB,
      }),
    ).not.toThrow();
  });
});
