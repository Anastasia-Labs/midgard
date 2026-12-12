import {
  decodeMidgardFieldArrayHeader,
  decodeMidgardNativeByteListPreimage,
  MidgardTxCodecError,
} from "@al-ft/midgard-core/codec";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import { MIDGARD_TRANSITION_STEP_SCHEMA_VERSION } from "@al-ft/midgard-core/consensus-profile";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import { decodeDaBlob } from "@al-ft/midgard-core/da-blob";
import { encodeScratchRootRequest } from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";

import {
  isCanonicalL2EventToStep,
  parseCanonicalL2TransitionStep,
} from "./trace-entry-parsers.js";

/** The six roots a header commits that a member rebuilds from blob entries. */
export const DA_LEAF_ROOTS = [
  "transactions",
  "withdrawals",
  "deposits",
  "forced_transactions",
  "transition_trace",
  "event_to_step",
] as const;

export type DaLeafRoot = (typeof DA_LEAF_ROOTS)[number];

/** The largest step index of a blob that holds no transition step. */
export const NO_STEP_INDEX = -1n;

/** DA rule 8 counts each forced submission at its length plus this. */
const FORCED_SUBMISSION_EXTRA_BYTES = 1;

/**
 * What the per-header check needs from one blob. Each root's leaves are one
 * BuildScratchRoot request (`encodeScratchRootRequest`: entry count, then the
 * entries), so the result crosses a thread boundary as six byte arrays and a
 * few numbers. Each request owns its whole ArrayBuffer and can be transferred.
 */
export type BlobCheckResult = {
  readonly requests: Readonly<Record<DaLeafRoot, Uint8Array>>;
  readonly canonicalTransactionBytes: number;
  readonly ledgerOperations: number;
  /** `NO_STEP_INDEX` when the blob holds no transition step. */
  readonly largestStepIndex: bigint;
};

export type BlobCheckReasonCode =
  | "transaction_not_canonical"
  | "transaction_outside_profile"
  /** A withdrawal, deposit or forced key is not a canonical output reference. */
  | "source_key_not_canonical"
  | "forced_value_not_canonical"
  | "forced_envelope_not_canonical"
  /** The forced value's transaction id or proof source is not its envelope's. */
  | "forced_binding_mismatch"
  /** A `ForcedTxValid` forced transaction's inputs or outputs do not decode. */
  | "forced_items_malformed"
  | "step_not_canonical"
  | "step_wrong_schema_version"
  | "step_key_not_index"
  | "step_index_negative"
  | "event_key_not_canonical"
  | "event_to_step_not_canonical";

/** A blob breaks a per-blob rule. `decodeDaBlob`'s `DaWireError` is the other
 * refusal `checkBlob` throws; anything else it throws is a bug. */
export class BlobCheckRefusal extends Error {
  readonly reasonCode: BlobCheckReasonCode;
  readonly cause?: unknown;

  constructor(
    reasonCode: BlobCheckReasonCode,
    message: string,
    options?: { readonly cause?: unknown },
  ) {
    super(message);
    this.name = "BlobCheckRefusal";
    this.reasonCode = reasonCode;
    if (options?.cause !== undefined) {
      this.cause = options.cause;
    }
  }
}

const refuse = (
  reasonCode: BlobCheckReasonCode,
  index: number,
  message: string,
  cause?: unknown,
): never => {
  throw new BlobCheckRefusal(
    reasonCode,
    `entry ${index.toString()} ${message}`,
    {
      cause,
    },
  );
};

type DataSchema = Parameters<typeof LucidData.Nullable>[0];

/** The value `hex` encodes under `schema`, when it is that value's exact
 * encoding. A Lucid decode refuses malformed bytes with a plain error. */
const decodeCanonical = <A>(hex: string, schema: DataSchema): A | undefined => {
  try {
    const value = LucidData.from(hex, schema as never) as A;
    return LucidData.to(value as never, schema as never) === hex
      ? value
      : undefined;
  } catch {
    return undefined;
  }
};

const view = (bytes: Uint8Array): Buffer =>
  Buffer.isBuffer(bytes)
    ? bytes
    : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

const checkOutputReferenceKey = (index: number, key: Buffer): void => {
  if (
    decodeCanonical<SDK.OutputReference>(
      key.toString("hex"),
      SDK.OutputReference as never,
    ) === undefined
  ) {
    refuse("source_key_not_canonical", index, "key is not an output reference");
  }
};

const transactionLeaf = (index: number, bytes: Buffer) => {
  let leaf;
  try {
    // The decoders refuse malformed bytes with plain errors as well.
    leaf = SDK.decodeCanonicalTransactionLeaf(bytes);
  } catch (cause) {
    return refuse("transaction_not_canonical", index, "does not decode", cause);
  }
  const { tx, key, value } = leaf;
  let violation;
  try {
    // The envelope has canonical byte lists. The consensus check also
    // decodes their items, including transaction outputs and scripts.
    violation = validateMidgardConsensusTx(tx, bytes.length);
  } catch (cause) {
    if (!(cause instanceof MidgardTxCodecError)) throw cause;
    return refuse(
      "transaction_not_canonical",
      index,
      "malformed field item",
      cause,
    );
  }
  if (violation !== null) {
    return refuse(
      "transaction_outside_profile",
      index,
      `${violation.code} ${violation.featureId} ${violation.detail}`,
    );
  }
  return {
    key,
    value,
    // Both lists have passed the strict decoder. Count them without
    // materialising the input and output bytes again.
    ledgerOperations:
      decodeMidgardFieldArrayHeader(tx.body.spendInputsPreimageCbor).count +
      decodeMidgardFieldArrayHeader(tx.body.outputsPreimageCbor).count,
  };
};

/** The ledger operations a forced transaction adds, after its binding. */
const forcedLedgerOperations = (
  index: number,
  value: Buffer,
  submission: Buffer,
): number => {
  const forced = decodeCanonical<SDK.ForcedInclusionTxV1>(
    value.toString("hex"),
    SDK.ForcedInclusionTxV1Schema as never,
  );
  if (forced === undefined) {
    return refuse("forced_value_not_canonical", index, "value");
  }
  let material;
  try {
    material = deriveMidgardForcedTxFaultEvidenceMaterial(submission);
  } catch (cause) {
    return refuse("forced_envelope_not_canonical", index, "envelope", cause);
  }
  // The value carries the proof-source triple and nothing derived from it,
  // so these four equalities are the whole of the binding.
  const submitted = forced.submitted_source;
  const derived = material.proofSource;
  if (
    forced.tx_id !== material.transactionId.toString("hex") ||
    submitted.compact_cbor !== derived.compactCbor.toString("hex") ||
    submitted.witness_set_compact_cbor !==
      derived.witnessSetCompactCbor.toString("hex") ||
    submitted.field_preimage_lengths_cbor !==
      derived.fieldPreimageLengthsCbor.toString("hex")
  ) {
    return refuse(
      "forced_binding_mismatch",
      index,
      "value is not its envelope's",
    );
  }
  // An invalid verdict rejects the transaction, so its items need not decode
  // and add no ledger operation.
  if (forced.verdict !== "ForcedTxValid") return 0;
  try {
    const { body } = material.canonical;
    return (
      decodeMidgardNativeByteListPreimage(body.spendInputsPreimageCbor).length +
      decodeMidgardNativeByteListPreimage(body.outputsPreimageCbor).length
    );
  } catch (cause) {
    return refuse("forced_items_malformed", index, "items", cause);
  }
};

/** A canonical transition step whose key is the canonical encoding of its
 * step index. */
const canonicalStep = (
  index: number,
  key: Buffer,
  value: Buffer,
): { readonly schemaVersion: bigint; readonly stepIndex: bigint } => {
  // The fast reader takes only canonical L2 steps whose key is their index.
  const fast = parseCanonicalL2TransitionStep(key, value);
  if (fast !== undefined) return fast;
  const step = decodeCanonical<SDK.TransitionStep>(
    value.toString("hex"),
    SDK.TransitionStepSchema as never,
  );
  if (step === undefined) {
    return refuse("step_not_canonical", index, "value");
  }
  if (
    key.toString("hex") !==
    LucidData.to(step.step_index as never, LucidData.Integer() as never)
  ) {
    return refuse("step_key_not_index", index, "key");
  }
  return { schemaVersion: step.schema_version, stepIndex: step.step_index };
};

/** The step index of a transition step entry. */
const transitionStepIndex = (
  index: number,
  key: Buffer,
  value: Buffer,
): bigint => {
  const step = canonicalStep(index, key, value);
  if (step.schemaVersion !== BigInt(MIDGARD_TRANSITION_STEP_SCHEMA_VERSION)) {
    return refuse("step_wrong_schema_version", index, "schema version");
  }
  // A step opens on chain only with an index of at least zero.
  if (step.stepIndex < 0n) {
    return refuse("step_index_negative", index, "step index");
  }
  return step.stepIndex;
};

const checkEventToStep = (index: number, key: Buffer, value: Buffer): void => {
  if (isCanonicalL2EventToStep(key, value)) return;
  if (
    decodeCanonical<SDK.EventKey>(
      key.toString("hex"),
      SDK.EventKeySchema as never,
    ) === undefined
  ) {
    refuse("event_key_not_canonical", index, "key");
  }
  if (
    decodeCanonical<SDK.EventToStepValue>(
      value.toString("hex"),
      SDK.EventToStepValueSchema as never,
    ) === undefined
  ) {
    refuse("event_to_step_not_canonical", index, "value");
  }
};

/**
 * The per-blob rules of a committee member: every entry of `blob` is in the
 * one encoding a fraud proof can open, every normal transaction is inside the
 * consensus profile, and every forced transaction is bound to its envelope.
 * Returns the blob's leaves per root and its sums toward the block limits.
 */
export const checkBlob = async (blob: Uint8Array): Promise<BlobCheckResult> => {
  const entries = await decodeDaBlob(blob);
  const leaves: Record<
    DaLeafRoot,
    { readonly key: Buffer; readonly value: Buffer }[]
  > = {
    transactions: [],
    withdrawals: [],
    deposits: [],
    forced_transactions: [],
    transition_trace: [],
    event_to_step: [],
  };
  let canonicalTransactionBytes = 0;
  let ledgerOperations = 0;
  let largestStepIndex = NO_STEP_INDEX;
  for (const [index, entry] of entries.entries()) {
    if (entry.kind === "transaction") {
      const tx = view(entry.tx);
      const leaf = transactionLeaf(index, tx);
      canonicalTransactionBytes += tx.length;
      ledgerOperations += leaf.ledgerOperations;
      leaves.transactions.push(leaf);
      continue;
    }
    const key = view(entry.key);
    const value = view(entry.value);
    switch (entry.kind) {
      case "withdrawal":
        checkOutputReferenceKey(index, key);
        leaves.withdrawals.push({ key, value });
        break;
      case "deposit":
        checkOutputReferenceKey(index, key);
        ledgerOperations += 1;
        leaves.deposits.push({ key, value });
        break;
      case "forcedTransaction": {
        checkOutputReferenceKey(index, key);
        const submission = view(entry.tx);
        ledgerOperations += forcedLedgerOperations(index, value, submission);
        canonicalTransactionBytes +=
          submission.length + FORCED_SUBMISSION_EXTRA_BYTES;
        leaves.forced_transactions.push({ key, value });
        break;
      }
      case "transitionStep": {
        const stepIndex = transitionStepIndex(index, key, value);
        if (stepIndex > largestStepIndex) largestStepIndex = stepIndex;
        leaves.transition_trace.push({ key, value });
        break;
      }
      case "eventToStep":
        checkEventToStep(index, key, value);
        leaves.event_to_step.push({ key, value });
        break;
    }
  }
  return {
    requests: {
      transactions: encodeScratchRootRequest(leaves.transactions),
      withdrawals: encodeScratchRootRequest(leaves.withdrawals),
      deposits: encodeScratchRootRequest(leaves.deposits),
      forced_transactions: encodeScratchRootRequest(leaves.forced_transactions),
      transition_trace: encodeScratchRootRequest(leaves.transition_trace),
      event_to_step: encodeScratchRootRequest(leaves.event_to_step),
    },
    canonicalTransactionBytes,
    ledgerOperations,
    largestStepIndex,
  };
};
