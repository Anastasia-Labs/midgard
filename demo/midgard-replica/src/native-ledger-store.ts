import { existsSync } from "node:fs";

import {
  createLedgerStore,
  type LedgerApplyEngine,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  type NativeKvLedgerStorageHandle,
  openNativeKvLedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store/native-kv";
import {
  openSqliteLedgerStorage,
  type SqliteLedgerStorage,
} from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import { defaultNativeMpfOwnerBinaryPath } from "@al-ft/midgard-mpf-native";

export type OpenReplicaLedgerStoreOptions = Readonly<{
  /** Ledger database path (or `:memory:` for in-memory SQLite tests). */
  path: string;
  /** Optional externally owned apply engine; `close()` will not close it. */
  engine?: LedgerApplyEngine;
  /** Optional explicit path to `architecture-g-owner`; defaults to `@al-ft/midgard-mpf-native`. */
  nativeBinaryPath?: string;
  /** Optional expected lowercase SHA-256 of the binary. */
  nativeBinarySha256?: string;
  /** Optional explicit child node cache budget in bytes; auto-sized from cgroup/host memory when omitted. */
  nodeCacheBytes?: number;
}>;

export type ReplicaLedgerStorage =
  | NativeKvLedgerStorageHandle
  | SqliteLedgerStorage;

export type ReplicaLedgerStore = Readonly<{
  storage: ReplicaLedgerStorage;
  store: LedgerStore;
  nativeEnabled: boolean;
  close(): Promise<void>;
}>;

/**
 * Opens a replica `LedgerStore` for `mg-node` and `mg-challenger`.
 *
 * When backed by disk (`path !== ":memory:"`) and no custom `engine` is passed,
 * opens the Rust-owned binary KV store (`architecture-g-owner --rpc --db <path>.mpf-kv`)
 * with Epoch GC and native witness generation. Falls back to SQLite for
 * `:memory:` tests, custom engines, or environments without a compiled default
 * native binary (failing closed when `nativeBinaryPath` is explicitly set).
 */
export const openReplicaLedgerStore = (
  options: OpenReplicaLedgerStoreOptions,
): ReplicaLedgerStore => {
  const envBinaryPath = process.env.MPF_NATIVE_OWNER_BINARY_PATH?.trim();
  const explicitBinaryPath =
    options.nativeBinaryPath ??
    (envBinaryPath !== undefined && envBinaryPath.length > 0
      ? envBinaryPath
      : undefined);
  const binaryPath = explicitBinaryPath ?? defaultNativeMpfOwnerBinaryPath();
  const binaryExists = existsSync(binaryPath);

  if (
    options.engine === undefined &&
    !binaryExists &&
    explicitBinaryPath !== undefined
  ) {
    throw new Error(
      `Configured native MPF owner binary does not exist at ${binaryPath}`,
    );
  }

  if (
    options.engine === undefined &&
    options.path !== ":memory:" &&
    binaryExists
  ) {
    const kv = openNativeKvLedgerStore({
      path: `${options.path}.mpf-kv`,
      binaryPath,
      ...(options.nativeBinarySha256 === undefined
        ? {}
        : { binarySha256: options.nativeBinarySha256 }),
      ...(options.nodeCacheBytes === undefined
        ? {}
        : { nodeCacheBytes: options.nodeCacheBytes }),
    });
    return Object.freeze({
      storage: kv.storage,
      store: kv.store,
      nativeEnabled: true,
      close: () => kv.close(),
    });
  }

  const storage = openSqliteLedgerStorage(options.path);
  const store = createLedgerStore(
    storage,
    options.engine === undefined ? undefined : { engine: options.engine },
  );

  let closed = false;
  return Object.freeze({
    storage,
    store,
    nativeEnabled: options.engine !== undefined,
    close: async () => {
      if (closed) return;
      closed = true;
      storage.close();
    },
  });
};
