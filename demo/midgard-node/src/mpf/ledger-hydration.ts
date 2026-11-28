/**
 * Ledger roots and transaction-root values from ledger entries.
 */

import { Effect } from "effect";
import * as FS from "fs";

import * as Ledger from "../database/utils/ledger.js";
import { FileSystemError } from "../utils.js";
import { keyValuePhasRoot } from "../workers/utils/mpf/phas.key-value-phas-non-membership-proof.js";
import { MpfError } from "./errors.js";
import { ledgerEntryToInsertBatchOp } from "./ledger-delta.js";

export { encodeTransactionRootValue } from "@al-ft/midgard-fault-proofs/block-replay";

export const computeLedgerMpfRootFromLedgerEntries = (
  entries: readonly Ledger.MinimalEntry[],
): Effect.Effect<string, MpfError> =>
  Effect.try({
    try: () => entries.map(ledgerEntryToInsertBatchOp),
    catch: (cause) => MpfError.rootBuild("ledger descriptor root", cause),
  }).pipe(
    Effect.flatMap((ops) =>
      keyValuePhasRoot(
        ops.map((op) => op.key),
        ops.map((op) => op.value),
      ),
    ),
  );

export const deleteMpfStore = (
  path: string,
  name: string,
): Effect.Effect<void, FileSystemError> =>
  Effect.try({
    try: () => FS.rmSync(path, { recursive: true, force: true }),
    catch: (e) =>
      new FileSystemError({
        message: `Failed to delete ${name}'s MPF LevelDB store from disk`,
        cause: e,
      }),
  }).pipe(Effect.withLogSpan(`Delete ${name} MPF store`));
