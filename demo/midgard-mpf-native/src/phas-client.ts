import {
  computeBinarySha256,
  defaultNativeMpfOwnerBinaryPath,
  type NativeChildRpc,
  startNativeChild,
} from "./child-rpc.js";
import {
  NATIVE_MPF_EMPTY_ROOT,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
} from "./protocol.js";
import {
  encodeScratchRootRequest,
  requestScratchRoot,
} from "./rpc-payloads.js";
import type { NodeHash } from "./types.js";

export type NativePhasEntry = {
  readonly key: Buffer;
  readonly value: Buffer;
};

export type NativePhasClientOptions = {
  readonly binaryPath?: string;
  readonly requestTimeoutMs?: number;
};

type CachedPhasChild = {
  readonly binaryPath: string;
  rpc: NativeChildRpc | undefined;
  starting: Promise<NativeChildRpc> | undefined;
};

let shared: CachedPhasChild | undefined;

const ensurePhasChild = async (
  binaryPath: string,
  requestTimeoutMs: number,
): Promise<NativeChildRpc> => {
  if (shared !== undefined && shared.binaryPath !== binaryPath) {
    const old = shared.rpc;
    shared = undefined;
    await old?.close().catch(() => undefined);
  }
  if (shared === undefined) {
    shared = { binaryPath, rpc: undefined, starting: undefined };
  }
  const slot = shared;
  if (slot.rpc !== undefined && !slot.rpc.isClosed) {
    return slot.rpc;
  }
  if (slot.starting !== undefined) {
    return await slot.starting;
  }
  slot.starting = (async () => {
    const sha256 = await computeBinarySha256(binaryPath);
    const rpc = await startNativeChild({
      options: {
        binaryPath,
        binarySha256: sha256,
        skipBinaryHashCheck: true,
        maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes,
        requestTimeoutMs,
        nodeCacheBytes: 0,
      },
    });
    rpc.unref();
    slot.rpc = rpc;
    return rpc;
  })().finally(() => {
    slot.starting = undefined;
  });
  return await slot.starting;
};

/**
 * Computes a stateless PHAS MPF root over `(key, value)` entries using the
 * Rayon-parallel Rust `BuildScratchRoot` RPC inside `architecture-g-owner`.
 *
 * Uses a lazily spawned, `unref()`ed stateless child process so callers without
 * an explicit `NativeMpfOwnerClient` still execute off the JS event loop without
 * holding the Node event loop open at process exit.
 */
export const computeNativePhasRoot = async (
  entries: readonly NativePhasEntry[],
  options: NativePhasClientOptions = {},
): Promise<NodeHash> => {
  if (entries.length === 0) return NATIVE_MPF_EMPTY_ROOT;
  const binaryPath = options.binaryPath ?? defaultNativeMpfOwnerBinaryPath();
  const requestTimeoutMs =
    options.requestTimeoutMs ?? NATIVE_MPF_OWNER_DEFAULT_CAPS.requestTimeoutMs;
  const child = await ensurePhasChild(binaryPath, requestTimeoutMs);
  return await requestScratchRoot(child, encodeScratchRootRequest(entries));
};

/** Cleanly shuts down the shared stateless PHAS helper process if running. */
export const closeNativePhasClient = async (): Promise<void> => {
  const current = shared;
  shared = undefined;
  if (current === undefined) return;
  const rpc = current.rpc ?? (await current.starting?.catch(() => undefined));
  await rpc?.close().catch(() => undefined);
};
