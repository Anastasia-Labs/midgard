import { setImmediate } from "node:timers/promises";

import {
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxFaultEvidenceMaterial,
} from "@al-ft/midgard-core/codec";
import { normalizeHex } from "@al-ft/midgard-core/hex";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { transitionTraceError } from "./errors.js";
import type { KeyValuePhasEntry } from "./phas.js";
import {
  type DataSchema,
  decodeData,
  type DecodedRootEntry,
  type DecodedTransactionEntry,
  entryBuffer,
  validatePayloadEntryArray,
} from "./reconstruct.transition-trace-reconstruction.js";

/** Every list of the view has well-formed hex entries, sorted by unique key. */
export const validateViewEntries = (view: SDKDa.DaBlockView): void => {
  validatePayloadEntryArray("withdrawals", view.withdrawals);
  validatePayloadEntryArray("forced_transactions", view.forced_transactions);
  validatePayloadEntryArray("transactions", view.transactions);
  validatePayloadEntryArray("deposits", view.deposits);
  validatePayloadEntryArray("transition_trace", view.transition_trace);
  validatePayloadEntryArray("event_to_step", view.event_to_step);
  validatePayloadEntryArray(
    "transaction_preimages",
    view.transaction_preimages,
  );
  validatePayloadEntryArray(
    "forced_transaction_preimages",
    view.forced_transaction_preimages,
  );
};

/** The trace's keys must be exactly 0..n-1 for its n members. */
export const validateDenseTransitionTrace = (
  entries: readonly DecodedRootEntry<bigint, SDK.TransitionStep>[],
): void => {
  const expectedCount = BigInt(entries.length);
  const seen = new Set<bigint>();
  for (const [index, entry] of entries.entries()) {
    if (entry.key !== entry.value.step_index) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `transition_trace[${index.toString()}].key must equal value.step_index.`,
      );
    }
    if (entry.key < 0n || entry.key >= expectedCount) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `transition_trace[${index.toString()}].key ${entry.key.toString()} is outside the transition step range.`,
      );
    }
    if (seen.has(entry.key)) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `transition_trace contains duplicate decoded key ${entry.key.toString()}.`,
      );
    }
    seen.add(entry.key);
  }
  // Distinct keys in [0, n) exhaust the range once all n entries pass.
};

// buildCountedRoot canonicalizes and copies the entries for the trie.
export const rawEntries = (
  fieldName: string,
  entries: readonly SDKDa.DaPayloadEntry[],
): readonly KeyValuePhasEntry[] =>
  entries.map(([key, value], index) => ({
    key: entryBuffer(key, `${fieldName}[${index.toString()}].key`),
    value: entryBuffer(value, `${fieldName}[${index.toString()}].value`),
  }));

export const decodeTypedEntries = async <K, V>({
  fieldName,
  entries,
  keySchema,
  valueSchema,
  valueEncoder,
}: {
  readonly fieldName: string;
  readonly entries: readonly SDKDa.DaPayloadEntry[];
  readonly keySchema: DataSchema;
  readonly valueSchema: DataSchema;
  readonly valueEncoder?: (value: V, raw: string) => string;
}): Promise<readonly DecodedRootEntry<K, V>[]> => {
  const decoded: DecodedRootEntry<K, V>[] = [];
  let lastYieldMs = performance.now();
  for (const [index, [keyHex, valueHex]] of entries.entries()) {
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    const keyBytes = entryBuffer(keyHex, `${fieldName}[${index}].key`);
    const valueBytes = entryBuffer(valueHex, `${fieldName}[${index}].value`);
    decoded.push({
      key: decodeData<K>(keyHex, keySchema, `${fieldName}[${index}].key`),
      value: decodeData<V>(
        valueHex,
        valueSchema,
        `${fieldName}[${index}].value`,
        valueEncoder,
      ),
      keyBytes,
      valueBytes,
    });
  }
  return decoded;
};

export const decodeTransactions = async ({
  entries,
  preimages,
}: {
  readonly entries: readonly SDKDa.DaPayloadEntry[];
  readonly preimages: readonly SDKDa.DaPayloadEntry[];
}): Promise<readonly DecodedTransactionEntry[]> => {
  const decoded: DecodedTransactionEntry[] = [];
  let lastYieldMs = performance.now();
  for (const [index, [keyHex, valueHex]] of entries.entries()) {
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    const txId = normalizeHex(keyHex, {
      fieldName: `transactions[${index.toString()}].key`,
      byteLength: 32,
      trim: false,
    });
    const valueBytes = entryBuffer(
      valueHex,
      `transactions[${index.toString()}].value`,
    );
    const value = decodeData<SDK.L2TransactionSource>(
      valueHex,
      SDK.L2TransactionSourceSchema,
      `transactions[${index.toString()}].value`,
    );
    // Both lists are projected and sorted together from each [0, tx].
    const fullTransactionCbor = entryBuffer(
      preimages[index]![1],
      `transaction_preimages[${index.toString()}].value`,
    );
    const raw = deriveMidgardNativeTxFaultEvidenceMaterial(fullTransactionCbor);
    const committedFieldDefect = raw.fieldPreimages
      .map((preimage, fieldIndex) =>
        SDKFraudProof.canonicalDecodabilityEvidenceFromCommittedField({
          badTxId: txId,
          fieldIndex,
          committedPreimage: preimage,
        }),
      )
      .find(({ isViolation }) => isViolation);
    if (committedFieldDefect !== undefined) {
      throw transitionTraceError(
        "authenticatedCommittedFieldDefect",
        `L1-authenticated transaction ${txId} commits defective field ${committedFieldDefect.fieldIndex.toString()} verdict ${committedFieldDefect.verdict.toString()}.`,
      );
    }
    let full: ReturnType<typeof decodeMidgardNativeTxFullFromCanonicalCbor>;
    try {
      full = decodeMidgardNativeTxFullFromCanonicalCbor(fullTransactionCbor);
    } catch (cause) {
      throw transitionTraceError(
        "malformedPayload",
        `Failed to decode authenticated transaction ${txId} after its field-envelope check.`,
        cause,
      );
    }
    decoded.push({
      txId,
      keyBytes: Buffer.from(txId, "hex"),
      value,
      valueBytes,
      fullTransactionCbor,
      validity: full.validity,
      fee: full.body.fee,
      spendInputsPreimage: Buffer.from(full.body.spendInputsPreimageCbor),
      outputsPreimage: Buffer.from(full.body.outputsPreimageCbor),
    });
  }
  return decoded;
};
