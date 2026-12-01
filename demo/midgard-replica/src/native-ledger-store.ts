import { existsSync } from "node:fs";

import {
  createLedgerStore,
  type LedgerApplyEngine,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  openSqliteLedgerStorage,
  type SqliteLedgerStorage,
} from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import {
  createNativeMpfBatchEngine,
  defaultNativeMpfOwnerBinaryPath,
  type NativeMpfBatchEngine,
} from "@al-ft/midgard-mpf-native";

export type OpenReplicaLedgerStoreOptions = Readonly<{
  /** SQLite ledger database path (or `:memory:`). */
  path: string;
  /** Optional externally owned apply engine; `close()` will not close it. */
  engine?: LedgerApplyEngine;
  /** Optional explicit path to `architecture-g-owner`; defaults to `@al-ft/midgard-mpf-native`. */
  nativeBinaryPath?: string;
  /** Optional expected lowercase SHA-256 of the binary. */
  nativeBinarySha256?: string;
  /** Child node cache budget in bytes (defaults to 256 MiB). */
  nodeCacheBytes?: number;
  /** Force pure-JS MPF instead of spawning `architecture-g-owner`. */
  disableNative?: boolean;
}>;

export type ReplicaLedgerStore = Readonly<{
  storage: SqliteLedgerStorage;
  store: LedgerStore;
  nativeEnabled: boolean;
  close(): Promise<void>;
}>;

/**
 * Opens the compact binary SQLite `LedgerStorage` paired with the shared
 * Rust `architecture-g-owner` batch engine (`@al-ft/midgard-mpf-native`).
 *
 * Used by both `mg-node` and `mg-challenger` so MPF verification runs off the
 * JS event loop. When `nativeBinaryPath` is explicitly supplied and missing,
 * this fails closed; when omitted and no compiled default binary exists on disk
 * (e.g. a pure-JS unit test environment), it falls back to the JS trie engine.
 */
export const openReplicaLedgerStore = (
  options: OpenReplicaLedgerStoreOptions,
): ReplicaLedgerStore => {
  let ownedEngine: NativeMpfBatchEngine | undefined;
  let activeEngine: LedgerApplyEngine | undefined = options.engine;

  if (activeEngine === undefined && options.disableNative !== true) {
    const envBinaryPath = process.env.MPF_NATIVE_OWNER_BINARY_PATH?.trim();
    const explicitBinaryPath =
      options.nativeBinaryPath ??
      (envBinaryPath !== undefined && envBinaryPath.length > 0
        ? envBinaryPath
        : undefined);
    const binaryPath = explicitBinaryPath ?? defaultNativeMpfOwnerBinaryPath();
    if (existsSync(binaryPath)) {
      ownedEngine = createNativeMpfBatchEngine({
        binaryPath,
        ...(options.nativeBinarySha256 === undefined
          ? {}
          : { binarySha256: options.nativeBinarySha256 }),
        ...(options.nodeCacheBytes === undefined
          ? {}
          : { nodeCacheBytes: options.nodeCacheBytes }),
      });
      activeEngine = ownedEngine;
    } else if (explicitBinaryPath !== undefined) {
      throw new Error(
        `Configured native MPF owner binary does not exist at ${binaryPath}`,
      );
    }
  }

  let storage: SqliteLedgerStorage;
  try {
    storage = openSqliteLedgerStorage(options.path);
  } catch (error) {
    void ownedEngine?.close().catch(() => undefined);
    throw error;
  }

  const store = createLedgerStore(
    storage,
    activeEngine === undefined ? undefined : { engine: activeEngine },
  );

  let closed = false;
  return Object.freeze({
    storage,
    store,
    nativeEnabled: activeEngine !== undefined,
    close: async () => {
      if (closed) return;
      closed = true;
      try {
        await ownedEngine?.close();
      } finally {
        storage.close();
      }
    },
  });
};
