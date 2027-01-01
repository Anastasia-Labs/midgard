/**
 * The UTxO entries a batch materializes.
 */

import * as Ledger from "../database/utils/ledger.js";
import { type MpfBatchOp, type UtxoPayloadEntry } from "./types.js";

const compareBufferHex = (left: Buffer, right: Buffer): number => {
  const leftHex = left.toString("hex");
  const rightHex = right.toString("hex");
  return leftHex < rightHex ? -1 : leftHex > rightHex ? 1 : 0;
};

export const materializeUtxoPayloadEntries = (
  initialLedgerEntries: readonly Ledger.MinimalEntry[],
  ledgerOps: readonly MpfBatchOp[],
  insertedValues: ReadonlyMap<string, Buffer>,
): readonly UtxoPayloadEntry[] => {
  const entries = new Map<string, UtxoPayloadEntry>();
  for (const entry of initialLedgerEntries) {
    entries.set(entry[Ledger.Columns.OUTREF].toString("hex"), {
      outref: Buffer.from(entry[Ledger.Columns.OUTREF]),
      output: Buffer.from(entry[Ledger.Columns.OUTPUT]),
    });
  }
  for (const op of ledgerOps) {
    const key = op.key.toString("hex");
    if (op.type === "delete") {
      entries.delete(key);
      continue;
    }
    const output = insertedValues.get(key);
    if (output === undefined) {
      throw new Error(`Missing full output bytes for insertion ${key}`);
    }
    entries.set(key, {
      outref: Buffer.from(op.key),
      output: Buffer.from(output),
    });
  }
  return [...entries.values()].sort((left, right) =>
    compareBufferHex(left.outref, right.outref),
  );
};
