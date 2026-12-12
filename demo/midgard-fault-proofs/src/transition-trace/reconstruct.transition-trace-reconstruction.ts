import { normalizeHex } from "@al-ft/midgard-core/hex";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { LedgerScratch } from "../ledger-store/scratch.js";
import { transitionTraceError } from "./errors.js";
import { type CountedRoot } from "./phas.js";

export type DataSchema = Parameters<typeof Data.Nullable>[0];

export type PayloadRootSet = {
  readonly withdrawalsRoot: string;
  readonly forcedTransactionsRoot: string;
  readonly transactionsRoot: string;
  readonly depositsRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly validationTracesRoot: string;
};

export type PayloadCountSet = {
  readonly withdrawalCount: bigint;
  readonly forcedTransactionCount: bigint;
  readonly l2TransactionCount: bigint;
  readonly depositCount: bigint;
  readonly totalEventCount: bigint;
  readonly transitionStepCount: bigint;
  readonly validationTraceCount: bigint;
};

export type DecodedRootEntry<K, V> = {
  readonly key: K;
  readonly value: V;
  readonly keyBytes: Buffer;
  readonly valueBytes: Buffer;
};

export type DecodedTransactionEntry = {
  readonly txId: string;
  readonly keyBytes: Buffer;
  readonly value: SDK.L2TransactionSource;
  readonly valueBytes: Buffer;
  readonly fullTransactionCbor: Buffer;
  readonly validity: SDK.MidgardTxValidity;
  readonly fee: bigint;
  readonly spendInputsPreimage: Buffer;
  readonly outputsPreimage: Buffer;
};

export type DecodedForcedTransactionEntry = DecodedRootEntry<
  SDK.OutputReference,
  SDK.ForcedInclusionTxV1
> & {
  readonly fullTransactionCbor: Buffer;
  readonly fee: bigint;
};

export type SourceEventRecord =
  | {
      readonly phase: "Withdrawal";
      readonly eventKey: SDK.EventKey;
      readonly fingerprint: string;
      readonly entry: DecodedRootEntry<SDK.OutputReference, SDK.WithdrawalInfo>;
    }
  | {
      readonly phase: "ForcedTransaction";
      readonly eventKey: SDK.EventKey;
      readonly fingerprint: string;
      readonly entry: DecodedForcedTransactionEntry;
    }
  | {
      readonly phase: "L2Transaction";
      readonly eventKey: SDK.EventKey;
      readonly fingerprint: string;
      readonly entry: DecodedTransactionEntry;
    }
  | {
      readonly phase: "Deposit";
      readonly eventKey: SDK.EventKey;
      readonly fingerprint: string;
      readonly entry: DecodedRootEntry<SDK.OutputReference, SDK.DepositInfo>;
    };

export type TransitionTraceReconstruction = {
  readonly view: SDKDa.DaBlockView;
  readonly payloadEnvelopeCbor: Buffer;
  /** `SDKDa.daBlockPayloadSha256` of `payloadEnvelopeCbor`. */
  readonly payloadSha256: string;
  /** The committed header, from the block's state-queue node on L1. */
  readonly header: SDK.Header;
  readonly headerHash: string;
  readonly roots: PayloadRootSet;
  readonly counts: PayloadCountSet;
  readonly withdrawals: readonly DecodedRootEntry<
    SDK.OutputReference,
    SDK.WithdrawalInfo
  >[];
  readonly forcedTransactions: readonly DecodedForcedTransactionEntry[];
  readonly transactions: readonly DecodedTransactionEntry[];
  readonly deposits: readonly DecodedRootEntry<
    SDK.OutputReference,
    SDK.DepositInfo
  >[];
  readonly transitionTrace: readonly DecodedRootEntry<
    bigint,
    SDK.TransitionStep
  >[];
  readonly eventToStep: readonly DecodedRootEntry<
    SDK.EventKey,
    SDK.EventToStepValue
  >[];
  readonly sourceEvents: readonly SourceEventRecord[];
  readonly sourceEventsByFingerprint: ReadonlyMap<string, SourceEventRecord>;
  readonly traceByStepIndex: ReadonlyMap<
    bigint,
    DecodedRootEntry<bigint, SDK.TransitionStep>
  >;
  readonly eventToStepByFingerprint: ReadonlyMap<
    string,
    DecodedRootEntry<SDK.EventKey, SDK.EventToStepValue>
  >;
  readonly rootData: {
    readonly withdrawals: CountedRoot;
    readonly forcedTransactions: CountedRoot;
    readonly transactions: CountedRoot;
    readonly deposits: CountedRoot;
    readonly transitionTrace: CountedRoot;
    readonly eventToStep: CountedRoot;
  };
};

export type ReconstructDaPayloadOptions = {
  readonly scratch?: LedgerScratch | undefined;
  readonly payloadEnvelopeCbor: Uint8Array;
  /** The block's header, from its state-queue node on L1. */
  readonly committedHeader: SDK.Header;
  /** When given, the hash `committedHeader` must have. */
  readonly expectedHeaderHash?: string;
};

export const normalizeHeaderHash = (value: string, fieldName: string): string =>
  normalizeHex(value, { fieldName, byteLength: 28, trim: true });

export const normalizeEntryHex = (value: string, fieldName: string): string =>
  normalizeHex(value, { fieldName, trim: false, allowEmpty: true });

export const entryBuffer = (value: string, fieldName: string): Buffer =>
  Buffer.from(normalizeEntryHex(value, fieldName), "hex");

export const decodeData = <A>(
  hex: string,
  schema: DataSchema,
  fieldName: string,
  canonicalEncoder?: (value: A, raw: string) => string,
): A => {
  const normalized = normalizeEntryHex(hex, fieldName);
  try {
    const decoded = Data.from(normalized, schema as never) as A;
    const canonical =
      canonicalEncoder === undefined
        ? Data.to(decoded as never, schema as never)
        : canonicalEncoder(decoded, normalized);
    if (canonical !== normalized) {
      throw new Error(`${fieldName} is not canonical for its schema`);
    }
    return decoded;
  } catch (cause) {
    throw transitionTraceError(
      "malformedPayload",
      `Failed to decode ${fieldName}.`,
      cause,
    );
  }
};

export const encodeData = <A>(value: A, schema: DataSchema): Buffer =>
  Buffer.from(Data.to(value as never, schema as never), "hex");

export const eventKeyFingerprint = (eventKey: SDK.EventKey): string =>
  encodeData(eventKey, SDK.EventKeySchema).toString("hex");

export const eventKeyPhase = (eventKey: SDK.EventKey): SDK.TransitionPhase => {
  if ("WithdrawalEventKey" in eventKey) {
    return "Withdrawal";
  }
  if ("ForcedTransactionEventKey" in eventKey) {
    return "ForcedTransaction";
  }
  if ("L2TransactionEventKey" in eventKey) {
    return "L2Transaction";
  }
  return "Deposit";
};

export const sourceEventKey = (source: SourceEventRecord): SDK.EventKey =>
  source.eventKey;

export const validatePayloadEntryArray = (
  fieldName: string,
  entries: readonly SDKDa.DaPayloadEntry[],
): void => {
  let previousKey: string | undefined;
  for (const [index, [key, value]] of entries.entries()) {
    const normalizedKey = normalizeEntryHex(
      key,
      `${fieldName}[${index.toString()}].key`,
    );
    normalizeEntryHex(value, `${fieldName}[${index.toString()}].value`);
    if (previousKey !== undefined && normalizedKey === previousKey) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `${fieldName} contains duplicate key ${normalizedKey}.`,
      );
    }
    if (previousKey !== undefined && normalizedKey < previousKey) {
      throw transitionTraceError(
        "invalidPayloadEntries",
        `${fieldName} keys must be sorted ascending.`,
      );
    }
    previousKey = normalizedKey;
  }
};
