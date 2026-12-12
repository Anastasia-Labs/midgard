import { MIDGARD_CONSENSUS_PROFILE_ID } from "@al-ft/midgard-core/consensus-profile";

import * as DepositsDB from "./deposits.js";
import * as ForcedTransactionsDB from "./forcedTransactions.js";
import {
  type MemberRecord,
  type Row,
  type UtxoInput,
  type WithdrawalMemberRecord,
} from "./pendingBlockFinalizations.columns.js";
import type * as TxTable from "./utils/tx.js";
import * as WithdrawalsDB from "./withdrawals.js";

export type Record = Row & {
  readonly depositEventIds: readonly Buffer[];
  readonly forcedTransactionEventIds: readonly Buffer[];
  readonly withdrawalEventIds: readonly Buffer[];
  readonly mempoolTxIds: readonly Buffer[];
  readonly depositMembers: readonly MemberRecord[];
  readonly forcedTransactionMembers: readonly MemberRecord[];
  readonly withdrawalMembers: readonly WithdrawalMemberRecord[];
  readonly ledgerDelta: LedgerDeltaInput;
  readonly nativeMpfReplay?: NativeMpfReplayInput;
};

export type LedgerDeltaInput = {
  readonly spent: readonly Buffer[];
  readonly produced: readonly UtxoInput[];
};

export type NativeMpfReplayInput = {
  readonly schema: 1;
  readonly ownerBinarySha256: Buffer;
  readonly baseRoot: Buffer;
  readonly candidateRoot: Buffer;
  readonly eventLog: Buffer;
  readonly eventLogDigest: Buffer;
  readonly eventRoots: Buffer;
  readonly eventCount: number;
};

export type PendingBlockFinalizationMetadata = {
  /** The deployment's hub-oracle policy id (56 lowercase hex). */
  readonly hubOraclePolicyId: string;
  readonly consensusProfileId: typeof MIDGARD_CONSENSUS_PROFILE_ID;
  readonly stateQueueLeaseToken: string;
  readonly baseSnapshotId: string;
  readonly baseTailOutRef: string;
  readonly baseTailHeaderHash: Buffer;
  readonly baseTailDatumCbor: string;
  readonly baseRoots: {
    readonly utxosRoot: string;
    readonly forcedTransactionsRoot: string;
    readonly transactionsRoot: string;
    readonly depositsRoot: string;
    readonly withdrawalsRoot: string;
  };
  readonly blockStartTime: Date;
  readonly expectedRoots: {
    readonly utxosRoot: string;
    readonly forcedTransactionsRoot: string;
    readonly transactionsRoot: string;
    readonly depositsRoot: string;
    readonly withdrawalsRoot: string;
    readonly transitionTraceRoot: string;
    readonly eventToStepRoot: string;
  };
  readonly expectedCounts: {
    readonly withdrawalCount: bigint;
    readonly forcedTransactionCount: bigint;
    readonly l2TransactionCount: bigint;
    readonly depositCount: bigint;
    readonly totalEventCount: bigint;
    readonly transitionStepCount: bigint;
  };
};

/**
 * What the journal insert did. `prepared`: the journal row is in. `held`: a
 * journal whose commit was signed already holds this header hash (identical
 * content on the same base, built in the same scheduler window). Its signed
 * bytes can still land, and landing takes that journal in, so it is never
 * replaced and nothing is written; the commit waits for the next window,
 * whose block end time gives the replacement another header.
 */
export type PreparedPendingSubmission =
  | { readonly kind: "prepared" }
  | { readonly kind: "held"; readonly heldHeaderHash: Buffer };

export type PrepareInput = {
  readonly preparedTxHash?: Buffer;
  readonly headerHash: Buffer;
  readonly headerCbor: Buffer;
  readonly metadata: PendingBlockFinalizationMetadata;
  readonly blockEndTime: Date;
  /** The block's commit time (its node's `block_time`); at or after its end. */
  readonly blockTime: Date;
  readonly depositEventIds: readonly Buffer[];
  readonly depositEntries: readonly DepositsDB.Entry[];
  readonly forcedTransactionEventIds: readonly Buffer[];
  readonly forcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
  readonly withdrawalEventIds: readonly Buffer[];
  readonly withdrawalEntries: readonly WithdrawalsDB.Entry[];
  readonly mempoolTxs: readonly Pick<
    TxTable.EntryWithTimeStamp,
    TxTable.Columns.TX_ID | TxTable.Columns.TIMESTAMPTZ
  >[];
  readonly ledgerDelta: LedgerDeltaInput;
  readonly nativeMpfReplay?: NativeMpfReplayInput;
};

export const exactBytes = (
  value: unknown,
  label: string,
  length?: number,
): Buffer => {
  if (
    !(value instanceof Uint8Array) ||
    (length === undefined ? value.length === 0 : value.length !== length)
  ) {
    throw new Error(
      length === undefined
        ? `${label} must be non-empty bytes`
        : `${label} must contain exactly ${length.toString()} bytes`,
    );
  }
  return Buffer.from(value);
};

export const exactNonEmptyString = (value: unknown, label: string): string => {
  if (typeof value !== "string" || value.length === 0) {
    throw new Error(`${label} must be a non-empty string`);
  }
  return value;
};

export const exactHex = (
  value: unknown,
  bytes: number,
  label: string,
): string => {
  if (
    typeof value !== "string" ||
    !new RegExp(`^[0-9a-f]{${(bytes * 2).toString()}}$`, "u").test(value)
  ) {
    throw new Error(
      `${label} must be exactly ${bytes.toString()} lowercase hex bytes`,
    );
  }
  return value;
};

export const exactDate = (value: unknown, label: string): Date => {
  if (!(value instanceof Date) || !Number.isFinite(value.getTime())) {
    throw new Error(`${label} must be a valid Date`);
  }
  return new Date(value.getTime());
};

export const exactNonNegativeBigInt = (
  value: unknown,
  label: string,
): bigint => {
  if (typeof value !== "bigint" || value < 0n) {
    throw new Error(`${label} must be a non-negative bigint`);
  }
  return value;
};
