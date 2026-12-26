/**
 * The owner's side of a worker's `readNodes` request: trie nodes by hash
 * from the Rust-owned binary KV store. A worker reads the commit base's
 * ledger through it (`worker-ledger.ts`).
 */
import type { NativeChildRpc } from "@al-ft/midgard-mpf-native";

import {
  assertNativeMpfGenerationHandle,
  assertNativeMpfHashHex,
  type NativeMpfGenerationHandle,
} from "./protocol.js";
import { kvReadNodes } from "./service.kv-helpers.js";
import type { StoredNode } from "./service.normalize-owner-options.js";

/**
 * The nodes with `hashes`, in order; `undefined` for a hash the store does
 * not hold. Refuses anything but canonical 32-byte lowercase hex node hashes.
 */
export const readWorkerNodes = async (
  rpc: NativeChildRpc,
  hashes: unknown,
): Promise<(StoredNode | undefined)[]> => {
  const asked = hashes as string[];
  for (const hash of asked) {
    assertNativeMpfHashHex(String(hash), "readNodes hash");
  }
  if (asked.length === 0) return [];
  return await kvReadNodes(rpc, asked);
};

export const parseWorkerRequest = (
  message: unknown,
  lastRequestId: number | undefined,
):
  | { readonly requestId: number; readonly request: Record<string, unknown> }
  | undefined => {
  if (
    typeof message !== "object" ||
    message === null ||
    !("requestId" in message) ||
    !("method" in message)
  )
    return undefined;
  const request = message as Record<string, unknown>;
  if (!Number.isSafeInteger(request.requestId)) return undefined;
  const requestId = Number(request.requestId);
  if (lastRequestId === undefined || requestId <= lastRequestId)
    return undefined;
  return { requestId, request };
};

export const workerGenerationKey = (
  handle: NativeMpfGenerationHandle,
): string => {
  assertNativeMpfGenerationHandle(handle);
  return `${Buffer.from(handle.ownerEpoch).toString("hex")}:${Buffer.from(handle.generationId).toString("hex")}`;
};
