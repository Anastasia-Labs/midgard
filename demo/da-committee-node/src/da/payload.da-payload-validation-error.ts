import { type DaPayloadEnvelopeTimingStage } from "@al-ft/midgard-core/da-payload-envelope";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data as LucidData } from "@lucid-evolution/lucid";

import type {
  PayloadCountSet,
  PayloadRootSet,
  ValidationSummary,
} from "../domain.js";
import { normalizeHex } from "../utils/hex.js";

export type DataSchema = Parameters<typeof LucidData.Nullable>[0];

export type PayloadVerificationOptions = {
  readonly payloadSchemaVersion: 1;
  readonly stateQueueOutRef: string;
  readonly timing?: DaPayloadVerificationTimingOptions;
  /** Optional already-hashed / unwrapped / strictly decoded payload (e.g. pre-commit submit hot path). */
  readonly preDecoded?: Readonly<{
    readonly payloadSha256: string;
    readonly innerBytes: Buffer;
    readonly payload: SDKDa.DaPayload;
    readonly skipHeaderComparison?: boolean;
  }>;
};

export type DaPayloadVerificationTimingStage =
  | DaPayloadEnvelopeTimingStage
  | "stored_hash"
  | "inner_decode"
  | "payload_structure_validation"
  | "semantic_validation";

export type DaPayloadVerificationTimingOptions = {
  readonly monotonicNow?: () => number;
  readonly onStageTiming?: (
    stage: DaPayloadVerificationTimingStage,
    durationMs: number,
  ) => void;
};

export type DaPayloadRootSet = PayloadRootSet & {
  /**
   * Built from the body's members: derived data, not header-committed. The
   * header pins it to the empty tree; compare through headerCommittedRoots.
   */
  readonly validationTracesRoot: string;
};

export type DaPayloadCountSet = PayloadCountSet & {
  /**
   * The body's member count: derived data, not header-committed. The header
   * pins it to 0; compare through headerCommittedCounts.
   */
  readonly validationTraceCount: bigint;
};

// A header commits the body's roots and counts except the validation-trace
// pair, which it pins to the empty tree while the body keeps the built members.
export const headerCommittedRoots = <
  Roots extends { readonly validationTracesRoot: string },
>(
  roots: Roots,
): Roots => ({ ...roots, validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT });

export const headerCommittedCounts = <
  Counts extends { readonly validationTraceCount: bigint },
>(
  counts: Counts,
): Counts => ({ ...counts, validationTraceCount: 0n });

export type VerifiedDaPayload = {
  readonly payload: SDKDa.DaPayload;
  readonly storedPayloadCbor: Buffer;
  readonly innerPayloadCbor: Buffer;
  readonly payloadSha256: string;
  readonly roots: DaPayloadRootSet;
  readonly counts: DaPayloadCountSet;
  readonly validation: Omit<
    ValidationSummary,
    "rootSummary" | "countSummary"
  > & {
    readonly rootSummary: DaPayloadRootSet;
    readonly countSummary: DaPayloadCountSet;
  };
};

export class DaPayloadValidationError extends Error {
  readonly code:
    | "malformed_da"
    | "non_canonical"
    | "wrong_version"
    | "duplicate_key"
    | "unsorted_key"
    | "header_hash_mismatch"
    | "header_mismatch"
    | "malformed_transaction"
    | "malformed_trace"
    | "unsupported_feature"
    | "consensus_bound"
    | "version_mismatch"
    | "root_mismatch"
    | "count_mismatch"
    | "coverage_mismatch";

  constructor(
    code: DaPayloadValidationError["code"],
    message: string,
    options?: ErrorOptions,
  ) {
    // The wrapped cause stays in the message: committee tick logs and the
    // stored validation_error carry only `message`.
    super(
      options?.cause === undefined
        ? message
        : `${message}: ${formatUnknownError(options.cause)}`,
      options,
    );
    this.name = "DaPayloadValidationError";
    this.code = code;
  }
}

export const readMonotonicNow = (
  timing: DaPayloadVerificationTimingOptions | undefined,
): number | undefined => {
  try {
    return (timing?.monotonicNow ?? (() => performance.now()))();
  } catch {
    return undefined;
  }
};

export const recordTiming = (
  timing: DaPayloadVerificationTimingOptions | undefined,
  stage: DaPayloadVerificationTimingStage,
  startedAt: number | undefined,
): void => {
  if (startedAt === undefined) return;
  const completedAt = readMonotonicNow(timing);
  if (completedAt === undefined) return;
  try {
    timing?.onStageTiming?.(stage, completedAt - startedAt);
  } catch {
    // Observability must not change committee validation semantics.
  }
};

export const validateEntries = (
  fieldName: string,
  entries: readonly SDKDa.DaPayloadEntry[],
): void => {
  let previousKey: string | undefined;
  for (const [index, [key, value]] of entries.entries()) {
    const normalizedKey = normalizeHex(key, {
      fieldName: `${fieldName}[${index.toString()}].key`,
    });
    normalizeHex(value, {
      fieldName: `${fieldName}[${index.toString()}].value`,
    });
    if (previousKey !== undefined) {
      if (normalizedKey === previousKey) {
        throw new DaPayloadValidationError(
          "duplicate_key",
          `${fieldName} contains duplicate key ${normalizedKey}`,
        );
      }
      if (normalizedKey < previousKey) {
        throw new DaPayloadValidationError(
          "unsorted_key",
          `${fieldName} keys must be sorted ascending`,
        );
      }
    }
    previousKey = normalizedKey;
  }
};

const validateCounts = (counts: SDKDa.DaPayloadCounts): void => {
  const fields = [
    ["withdrawal_count", counts.withdrawalCount],
    ["forced_transaction_count", counts.forcedTransactionCount],
    ["l2_transaction_count", counts.l2TransactionCount],
    ["deposit_count", counts.depositCount],
    ["total_event_count", counts.totalEventCount],
    ["transition_step_count", counts.transitionStepCount],
  ] as const;
  for (const [field, count] of fields) {
    if (count < 0n) {
      throw new DaPayloadValidationError(
        "count_mismatch",
        `${field} must be non-negative`,
      );
    }
  }
  const expectedTotal =
    counts.withdrawalCount +
    counts.forcedTransactionCount +
    counts.l2TransactionCount +
    counts.depositCount;
  if (counts.totalEventCount !== expectedTotal) {
    throw new DaPayloadValidationError(
      "count_mismatch",
      `total_event_count ${counts.totalEventCount.toString()} does not match source counts ${expectedTotal.toString()}`,
    );
  }
  if (counts.transitionStepCount !== counts.totalEventCount) {
    throw new DaPayloadValidationError(
      "count_mismatch",
      "transition_step_count must equal total_event_count",
    );
  }
};

export const validateDaPayloadCounts = (
  counts: SDKDa.DaPayloadCounts,
): void => {
  validateCounts(counts);
  if (counts.validationTraceCount < 0n) {
    throw new DaPayloadValidationError(
      "count_mismatch",
      "validation_trace_count must be non-negative",
    );
  }
  const expectedValidationTraces =
    counts.forcedTransactionCount + counts.l2TransactionCount;
  if (counts.validationTraceCount !== expectedValidationTraces) {
    throw new DaPayloadValidationError(
      "count_mismatch",
      `validation_trace_count ${counts.validationTraceCount.toString()} must equal forced_transaction_count + l2_transaction_count ${expectedValidationTraces.toString()}`,
    );
  }
};

export const decodeCanonicalData = <A>(
  hex: string,
  schema: DataSchema,
  fieldName: string,
): A => {
  const normalized = normalizeHex(hex, { fieldName });
  try {
    const value = LucidData.from(normalized, schema as never) as A;
    const recoded = LucidData.to(value as never, schema as never);
    if (recoded !== normalized) {
      throw new Error(`${fieldName} is not canonical for its schema`);
    }
    return value;
  } catch (cause) {
    throw new DaPayloadValidationError(
      "malformed_trace",
      `failed to decode ${fieldName}`,
      { cause },
    );
  }
};
