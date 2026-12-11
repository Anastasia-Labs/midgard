/**
 * Handle to the node's Rust-owned binary MPF KV store (`--db <path>`),
 * carrying the DB directory path and SQL output reader handed to
 * `ProductionNativeMpfOwnerService.create`.
 */
import type { OutRefHex } from "@al-ft/midgard-fault-proofs/ledger-store";

/** Output bytes by out-ref, in order; `undefined` for an out-ref it lacks. */
export type LedgerOutputReader = (
  outRefs: readonly OutRefHex[],
) => Promise<(Buffer | undefined)[]>;

export type NativeOwnerLedger = {
  readonly dbPath: string;
  readonly readOutputs: LedgerOutputReader;
};

export const openNativeOwnerLedger = async (
  path: string,
  readOutputs: LedgerOutputReader,
): Promise<NativeOwnerLedger> => ({
  dbPath: path,
  readOutputs,
});
