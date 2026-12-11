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

describe("NativeChildRpc", () => {
  it("rejects a request and a promotion the child answers with an Error frame with NativeMpfRequestRefused, and serves on", async () => {
    const binaryPath = defaultNativeMpfOwnerBinaryPath();
    const rpc = await startNativeChild({
      options: {
        binaryPath,
        binarySha256: await computeBinarySha256(binaryPath),
        maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
        requestTimeoutMs: NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs,
        nodeCacheBytes: NODE_CACHE_BYTES,
      },
      root: NATIVE_MPF_EMPTY_ROOT,
    });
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
