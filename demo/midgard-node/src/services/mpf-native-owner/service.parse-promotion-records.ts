import { LedgerNotRetained } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  NativeMpfRestoreReadFailed,
  NativeMpfRootNotRetained,
} from "@al-ft/midgard-mpf-native";

export {
  encodeNativeMpfEventLog,
  parsePromotionRecords,
} from "@al-ft/midgard-mpf-native";

export const restoreRefusal = (targetRoot: string, cause: unknown) =>
  cause instanceof LedgerNotRetained
    ? new NativeMpfRootNotRetained(targetRoot, { cause })
    : new NativeMpfRestoreReadFailed(targetRoot, { cause });
