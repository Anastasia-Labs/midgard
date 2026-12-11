/**
 * Handle to the node's Rust-owned binary MPF KV store (`--db <path>`).
 *
 * Pre-startup paths (snapshot take-in and test seeding) open a short-lived
 * `NativeKvLedgerStore` through `withStore` and close it before handing
 * exclusive `--db` ownership to `ProductionNativeMpfOwnerService.create`.
 */
import type {
  LedgerStore,
  OutRefHex,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { openNativeKvLedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store/native-kv";
import { inspectNativeKvRoot } from "@al-ft/midgard-mpf-native";

/** Output bytes by out-ref, in order; `undefined` for an out-ref it lacks. */
export type LedgerOutputReader = (
  outRefs: readonly OutRefHex[],
) => Promise<(Buffer | undefined)[]>;

export type NativeOwnerLedger = {
  readonly dbPath: string;
  readonly readOutputs: LedgerOutputReader;
  readonly inspectDurableRoot: (
    binaryPath?: string,
  ) => Promise<string | undefined>;
  readonly withStore: <T>(
    run: (store: LedgerStore) => Promise<T>,
    options?: {
      readonly binaryPath?: string;
      readonly binarySha256?: string;
    },
  ) => Promise<T>;
  readonly close: () => Promise<void>;
};

export const openNativeOwnerLedger = async (
  path: string,
  readOutputs: LedgerOutputReader,
): Promise<NativeOwnerLedger> => ({
  dbPath: path,
  readOutputs,
  inspectDurableRoot: (binaryPath) => inspectNativeKvRoot(path, binaryPath),
  withStore: async (run, options) => {
    const handle = openNativeKvLedgerStore({
      path,
      readOutputs,
      ...(options?.binaryPath === undefined
        ? {}
        : { binaryPath: options.binaryPath }),
      ...(options?.binarySha256 === undefined
        ? {}
        : { binarySha256: options.binarySha256 }),
    });
    try {
      return await run(handle.store);
    } finally {
      await handle.close();
    }
  },
  close: async () => undefined,
});
