import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import { isReplicaHeadLevel } from "./schema.js";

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

export type ProjectedTxInclusion = Readonly<{
  headerHash: Buffer;
  txCbor: Buffer;
  headLevel: ReplicaHeadLevel;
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

export type RetainedDaPayloadRow = Readonly<{
  headerHash: Buffer;
  payloadSha256: Buffer;
  payloadCbor: Buffer;
}>;

export type RetainedDaPayloadMeta = Readonly<{
  payloadSha256: Buffer;
  payloadBytes: number;
}>;

export const toBuffer = (value: unknown): Buffer => {
  if (Buffer.isBuffer(value)) return value;
  const view = value as Uint8Array;
  return Buffer.from(view.buffer, view.byteOffset, view.byteLength);
};

export const toLandedBlockRow = (
  row: Record<string, unknown>,
): LandedBlockRow => ({
  headerHash: toBuffer(row.header_hash),
  parentHash: toBuffer(row.parent_hash),
  utxosRoot: toBuffer(row.utxos_root),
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
