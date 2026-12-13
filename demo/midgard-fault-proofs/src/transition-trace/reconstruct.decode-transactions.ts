import { setImmediate } from "node:timers/promises";

import {
  decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence,
  decodeMidgardNativeTxCanonicalFields,
  midgardNativeTxFieldPreimages,
  validateMidgardNativeTxCanonical,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import { transitionTraceError } from "./errors.js";
import type { KeyValuePhasEntry } from "./phas.js";
import {
  type DataSchema,
  decodeData,
  type DecodedRootEntry,
  type DecodedTransactionEntry,
} from "./reconstruct.transition-trace-reconstruction.js";
import type { TransactionOpening } from "./transaction-opening.js";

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

// The SDK projects immutable hex pairs from bytes. PHAS rejects duplicate
// keys before typed decoding, which still checks the exact schema encoding.
export const rawEntries = (
  entries: readonly SDKDa.DaPayloadEntry[],
): readonly KeyValuePhasEntry[] =>
  entries.map(([key, value]) => ({
    key: Buffer.from(key, "hex"),
    value: Buffer.from(value, "hex"),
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
    decoded.push({
      key: decodeData<K>(keyHex, keySchema, `${fieldName}[${index}].key`),
      value: decodeData<V>(
        valueHex,
        valueSchema,
        `${fieldName}[${index}].value`,
        valueEncoder,
      ),
      keyBytes: Buffer.from(keyHex, "hex"),
      valueBytes: Buffer.from(valueHex, "hex"),
    });
  }
  return decoded;
};

export const decodeTransactions = async (
  {
    transactions: entries,
    transaction_preimages: preimages,
  }: SDKDa.DaBlockView,
  opening?: TransactionOpening,
): Promise<readonly DecodedTransactionEntry[]> => {
  const decoded: DecodedTransactionEntry[] = [];
  let lastYieldMs = performance.now();
  for (const [index, [keyHex, valueHex]] of entries.entries()) {
    if (performance.now() - lastYieldMs >= 8) {
      await setImmediate();
      lastYieldMs = performance.now();
    }
    const txId = keyHex;
    const valueBytes = Buffer.from(valueHex, "hex");
    // This exact immutable leaf was encoded by encodeL2TransactionSource
    // from the projection. There is no independently supplied Data to parse.
    const raw = opening?.material.get(entries[index]!);
    const value: SDK.L2TransactionSource = raw
      ? {
          tx_id: txId,
          source: {
            compact_cbor: raw.proofSource.compactCbor.toString("hex"),
            witness_set_compact_cbor:
              raw.proofSource.witnessSetCompactCbor.toString("hex"),
            field_preimage_lengths_cbor:
              raw.proofSource.fieldPreimageLengthsCbor.toString("hex"),
          },
        }
      : decodeData<SDK.L2TransactionSource>(
          valueHex,
          SDK.L2TransactionSourceSchema,
          `transactions[${index.toString()}].value`,
        );
    // Both lists are projected and sorted together from each [0, tx].
    const fullTransactionCbor = Buffer.from(preimages[index]![1], "hex");
    // Preserve the first provable field defect before strict decoding.
    const full =
      raw?.canonical ??
      decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence(
        fullTransactionCbor,
      );
    const preimagesByField =
      raw?.fieldPreimages ?? midgardNativeTxFieldPreimages(full);
    for (const [fieldIndex, preimage] of preimagesByField.entries()) {
      const verdict = SDKFraudProof.midgardEnvelopeVerdict(preimage);
      if (
        SDKFraudProof.isCanonicalDecodabilityViolation({ fieldIndex, verdict })
      ) {
        throw transitionTraceError(
          "authenticatedCommittedFieldDefect",
          `L1-authenticated transaction ${txId} commits defective field ${fieldIndex.toString()} verdict ${verdict.toString()}.`,
        );
      }
    }
    const entry = {
      txId,
      keyBytes: Buffer.from(txId, "hex"),
      value,
      valueBytes,
      fullTransactionCbor,
      validity: full.validity,
      fee: full.body.fee,
      spendInputsPreimage: Buffer.from(full.body.spendInputsPreimageCbor),
      outputsPreimage: Buffer.from(full.body.outputsPreimageCbor),
    };
    try {
      if (raw && opening) {
        const items = decodeMidgardNativeTxCanonicalFields(full);
        opening.material.delete(entries[index]!);
        opening.retain(
          entry,
          raw.transactionId,
          items,
          preimages[index]![1],
          valueHex,
        );
      } else validateMidgardNativeTxCanonical(full);
    } catch (cause) {
      throw transitionTraceError(
        "malformedPayload",
        `Failed to decode authenticated transaction ${txId} after its field-envelope check.`,
        cause,
      );
    }
    decoded.push(entry);
  }
  return decoded;
};
