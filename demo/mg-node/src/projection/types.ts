import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import { isReplicaHeadLevel, type TxPosition } from "./schema.js";

export type ProjectionTip = Readonly<{
  headerHash: string;
  utxosRoot: string;
  headLevel: ReplicaHeadLevel;
  seq: number;
}>;

export type LandedBlockRow = Readonly<{
  headerHash: Buffer;
  parentHash: Buffer;
  utxosRoot: Buffer;
  depositsRoot: Buffer;
  withdrawalsRoot: Buffer;
  forcedTransactionsRoot: Buffer;
  /** The Cardano transaction that committed the block; null when L1 no longer named it. */
  cardanoTxHash: Buffer | null;
  startTimeMs: number;
  endTimeMs: number;
  blockTimeMs: number;
  l2TransactionCount: number;
  depositCount: number;
  withdrawalCount: number;
  forcedTransactionCount: number;
  totalEventCount: number;
  headLevel: ReplicaHeadLevel;
  seq: number;
}>;

/** The block something is in, as a list or a lookup reports it. */
export type BlockPlace = Readonly<{
  headerHash: Buffer;
  /** When the block was committed on L1. */
  blockTimeMs: number;
  headLevel: ReplicaHeadLevel;
}>;

export type ListedTx = BlockPlace &
  TxPosition &
  Readonly<{
    txCbor: Buffer;
    /** Applied from a forced order on L1. */
    forced: boolean;
  }>;

/** The place of an event in a newest-first list. */
export type EventPosition = Readonly<{ timeMs: number; eventId: Buffer }>;

/** A page of events, of one owner when given; `owner` as `eventOwnerOfAddress` gives it. */
export type EventsPage = Readonly<{
  owner?: Buffer;
  before?: EventPosition;
  limit: number;
}>;

export type EventEntry = EventPosition &
  Readonly<{
    /**
     * The L2 output of a deposit, the info of a withdrawal or the inclusion of
     * a forced transaction; null when unreadable.
     */
    content: Buffer | null;
  }>;

export type IncludedEvent = EventEntry &
  Readonly<{
    block: BlockPlace;
    /** Of a withdrawal: the address that held the output it names. */
    withdrawnFrom: string | null;
  }>;

export type ForcedRejection = BlockPlace & Readonly<{ inclusionCbor: Buffer }>;

export type ProjectedTxInclusion = BlockPlace &
  Readonly<{
    /** Absent once the block is final and the body was dropped. */
    txCbor: Buffer | undefined;
  }>;

export type ProjectedTxStatusRow = Readonly<{
  headerHashHex: string;
  headLevel: ReplicaHeadLevel;
}>;

export type ProjectedDepositRow = Readonly<{
  headerHashHex: string;
  headLevel: ReplicaHeadLevel;
  depositsRootHex: string;
  depositInfoCborHex: string;
}>;

export type ProjectedWithdrawalRow = Readonly<{
  headerHashHex: string;
  headLevel: ReplicaHeadLevel;
  withdrawalsRootHex: string;
  withdrawalInfoCborHex: string;
}>;

export type BlockEventEntryRow = Readonly<{
  eventId: Buffer;
  infoCbor: Buffer;
}>;

export const toBuffer = (value: unknown): Buffer => {
  if (Buffer.isBuffer(value)) return value;
  const view = value as Uint8Array;
  return Buffer.from(view.buffer, view.byteOffset, view.byteLength);
};

export const toBlockPlace = (row: Record<string, unknown>): BlockPlace => ({
  headerHash: toBuffer(row.header_hash),
  blockTimeMs: Number(row.block_time_ms),
  headLevel: isReplicaHeadLevel(row.head_level) ? row.head_level : "landed",
});

export const toLandedBlockRow = (
  row: Record<string, unknown>,
): LandedBlockRow => ({
  headerHash: toBuffer(row.header_hash),
  parentHash: toBuffer(row.parent_hash),
  utxosRoot: toBuffer(row.utxos_root),
  depositsRoot: toBuffer(row.deposits_root),
  withdrawalsRoot: toBuffer(row.withdrawals_root),
  forcedTransactionsRoot: toBuffer(row.forced_transactions_root),
  cardanoTxHash:
    row.cardano_tx_hash === null ? null : toBuffer(row.cardano_tx_hash),
  startTimeMs: Number(row.start_time_ms),
  endTimeMs: Number(row.end_time_ms),
  blockTimeMs: Number(row.block_time_ms),
  l2TransactionCount: Number(row.l2_transaction_count),
  depositCount: Number(row.deposit_count),
  withdrawalCount: Number(row.withdrawal_count),
  forcedTransactionCount: Number(row.forced_transaction_count),
  totalEventCount: Number(row.total_event_count),
  headLevel: isReplicaHeadLevel(row.head_level) ? row.head_level : "landed",
  seq: Number(row.seq),
});
