import type { ChildProcess } from "node:child_process";

import { describe, expect, it } from "vitest";

import {
  computeBinarySha256,
  defaultNativeMpfOwnerBinaryPath,
  encodeScratchRootRequest,
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  NativeMpfRequestRefused,
  requestScratchRoot,
  startNativeChild,
} from "../src/index.js";

const NODE_CACHE_BYTES = 16 * 1024 * 1024;
const KEY_BYTES = 32;
const GENERATION_ID_BYTES = 16;

const startOwner = async () => {
  const binaryPath = defaultNativeMpfOwnerBinaryPath();
  return startNativeChild({
    options: {
      binaryPath,
      binarySha256: await computeBinarySha256(binaryPath),
      maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
      requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
      nodeCacheBytes: NODE_CACHE_BYTES,
    },
    root: NATIVE_MPF_EMPTY_ROOT,
  });
};

describe("NativeChildRpc", () => {
  it("closes, reporting no failure, when the child exits cleanly on the Shutdown before its answer is read", async () => {
    const rpc = await startOwner();
    const failures: Error[] = [];
    rpc.setFailureHandler((error) => failures.push(error));
    // The child's answers stay unread, so its clean exit is reported first,
    // as Node may do with a child that answers and exits at once.
    (rpc as unknown as { child: ChildProcess }).child.stdout?.pause();
    await expect(rpc.close()).resolves.toBeUndefined();
    expect(rpc.isClosed).toBe(true);
    expect(failures).toEqual([]);
  });

  it("rejects a request and a promotion the child answers with an Error frame with NativeMpfRequestRefused, and serves on", async () => {
    const rpc = await startOwner();
    try {
      const repeated = {
        key: Buffer.alloc(KEY_BYTES, 1),
        value: Buffer.alloc(0),
      };
      await expect(
        requestScratchRoot(rpc, encodeScratchRootRequest([repeated, repeated])),
      ).rejects.toBeInstanceOf(NativeMpfRequestRefused);
      // No generation has this id.
      await expect(
        rpc.promotion(
          Buffer.alloc(GENERATION_ID_BYTES),
          NATIVE_MPF_OWNER_DEFAULT_CAPS.promotionTimeoutMs,
        ),
      ).rejects.toBeInstanceOf(NativeMpfRequestRefused);
      await expect(
        requestScratchRoot(rpc, encodeScratchRootRequest([])),
      ).resolves.toBe(NATIVE_MPF_EMPTY_ROOT);
    } finally {
      await rpc.close();
    }
  });
});
