import { Effect } from "effect";
import { afterEach, describe, expect, it } from "vitest";

import {
  configureCommitMpfRuntime,
  getMpfScratchBuild,
  setMpfScratchBuild,
} from "../src/mpf/engine-config.js";
import { assertNativeOwnerRuntimeMemoryBudget } from "../src/services/mpf-native-owner/index.js";
import {
  NATIVE_OWNER_PIN_REMEDY,
  requirePinnedNativeOwnerBinary,
} from "../src/services/native-mpf-startup.js";

describe("commit MPF runtime configuration", () => {
  afterEach(() => {
    setMpfScratchBuild("fromlist");
  });

  it("applies the scratch build configuration", async () => {
    await Effect.runPromise(
      configureCommitMpfRuntime({
        MPF_SCRATCH_BUILD: "insert",
      }),
    );
    expect(getMpfScratchBuild()).toBe("insert");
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
