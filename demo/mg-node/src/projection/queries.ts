import type { DatabaseSync } from "node:sqlite";

import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import type {
  ReplicaHeadLevel,
  ReplicaTrackedTip,
} from "@al-ft/midgard-replica";

import {
  queryBlockDepositEntryRows,
  queryBlockWithdrawalEntryRows,
  queryDepositProjectionRow,
  queryWithdrawalProjectionRow,
} from "./event-proofs.js";
import { prepareReadStmts, type ProjectionReadStmts } from "./read-stmts.js";
import {
  decodeOutRefList,
  decodeUndoRows,
  HEAD_LEVEL_RANK,
  isReplicaHeadLevel,
  type LiveUtxoRow,
} from "./schema.js";
import {
  type BlockEventEntryRow,
  type LandedBlockRow,
  type ProjectedDepositRow,
  type ProjectedTxInclusion,
  type ProjectedTxStatusRow,
  type ProjectedWithdrawalRow,
  type ProjectionTip,
  type RetainedDaPayloadMeta,
  type RetainedDaPayloadRow,
  toBuffer,
  toLandedBlockRow,
} from "./types.js";

const toLiveUtxoRow = (raw: Record<string, unknown>): LiveUtxoRow => ({
  outref: toBuffer(raw.outref),
  address: String(raw.address),
  outputCbor: toBuffer(raw.output_cbor),
});

export class MgNodeProjectionQueries {
  private readonly stmts: ProjectionReadStmts;
  private cachedTip: ProjectionTip | undefined;
  private cachedAnchor: ProjectionTip | undefined;

  constructor(db: DatabaseSync, options: Readonly<{ indexHistory: boolean }>) {
    this.stmts = prepareReadStmts(db, options);
    this.cachedTip = this.loadTip();
    this.cachedAnchor = this.loadAnchor();
  }

  private meta(key: string): string | undefined {
    return (this.stmts.getMeta.get(key) as { value: string } | undefined)
      ?.value;
  }

  private loadTip(): ProjectionTip | undefined {
    const headerHash = this.meta("tip_header_hash");
    const utxosRoot = this.meta("tip_utxos_root");
    const headLevel = this.meta("tip_head_level");
    if (
      headerHash === undefined ||
      utxosRoot === undefined ||
      !isReplicaHeadLevel(headLevel)
    ) {
      return undefined;
    }
    return {
      headerHash,
      utxosRoot,
      headLevel,
      seq: Number(this.meta("tip_seq") ?? 0),
    };
  }

  private loadAnchor(): ProjectionTip | undefined {
    const headerHash = this.meta("anchor_header_hash");
    const utxosRoot = this.meta("anchor_utxos_root");
    const headLevel = this.meta("anchor_head_level");
    if (
      headerHash === undefined ||
      utxosRoot === undefined ||
      !isReplicaHeadLevel(headLevel)
    ) {
      return undefined;
    }
    return { headerHash, utxosRoot, headLevel, seq: 0 };
  }

  setCachedTip(tip: ProjectionTip): void {
    this.cachedTip = tip;
  }

  setCachedAnchor(anchor: ProjectionTip): void {
    this.cachedAnchor = anchor;
  }

  tip(): ProjectionTip | undefined {
    return this.cachedTip;
  }

  anchorHeadLevel(): ReplicaHeadLevel | undefined {
    return this.cachedAnchor?.headLevel;
  }

  persistedChain(): readonly ReplicaTrackedTip[] {
    const anchor = this.cachedAnchor;
    if (anchor === undefined) return [];
    const chain: ReplicaTrackedTip[] = [
      {
        headerHash: anchor.headerHash,
        prevHeaderHash: "",
        utxosRoot: anchor.utxosRoot,
        headLevel: anchor.headLevel,
      },
    ];
    const rows = this.stmts.selectTrackedBlocksAsc.all() as {
      header_hash: Uint8Array;
      parent_hash: Uint8Array;
      utxos_root: Uint8Array;
      head_level: string;
    }[];
    for (const row of rows) {
      const headerHash = toBuffer(row.header_hash).toString("hex");
      if (chain.length === 1 && headerHash === anchor.headerHash) continue;
      chain.push({
        headerHash,
        prevHeaderHash: toBuffer(row.parent_hash).toString("hex"),
        utxosRoot: toBuffer(row.utxos_root).toString("hex"),
        headLevel: isReplicaHeadLevel(row.head_level)
          ? row.head_level
          : "landed",
      });
    }
    return chain;
  }

  headAt(minHeadLevel: ReplicaHeadLevel): ProjectionTip | undefined {
    const currentTip = this.cachedTip;
    if (currentTip === undefined) return undefined;
    if (
      HEAD_LEVEL_RANK[currentTip.headLevel] >= HEAD_LEVEL_RANK[minHeadLevel]
    ) {
      return currentTip;
    }
    const row = this.stmts.selectLatestBlockAtRank.get(
      HEAD_LEVEL_RANK[minHeadLevel],
    ) as Record<string, unknown> | undefined;
    if (row !== undefined) {
      const block = toLandedBlockRow(row);
      return {
        headerHash: block.headerHash.toString("hex"),
        utxosRoot: block.utxosRoot.toString("hex"),
        headLevel: block.headLevel,
        seq: block.seq,
      };
    }
    const anchor = this.cachedAnchor;
    return anchor !== undefined &&
      HEAD_LEVEL_RANK[anchor.headLevel] >= HEAD_LEVEL_RANK[minHeadLevel]
      ? anchor
      : undefined;
  }

  querySpendableUtxosByAddress(
    input: Readonly<{
      address: string;
      cursor?: Buffer;
      limit: number;
      excludeOutRefs?: ReadonlySet<string>;
      head?: ReplicaHeadLevel;
    }>,
  ): Readonly<{ rows: readonly LiveUtxoRow[]; headLevel: ReplicaHeadLevel }> {
    const currentTip = this.tip();
    const exclude = input.excludeOutRefs;
    const targetHead =
      input.head !== undefined && currentTip !== undefined
        ? this.headAt(input.head)
        : currentTip;
    const headLevel: ReplicaHeadLevel =
      targetHead?.headLevel ?? input.head ?? "landed";

    if (
      currentTip !== undefined &&
      targetHead !== undefined &&
      targetHead.seq < currentTip.seq
    ) {
      return {
        rows: this.queryAddressUtxosAtSeq(
          input.address,
          targetHead.seq,
          input.cursor,
          input.limit,
          exclude,
        ),
        headLevel,
      };
    }

    const need = input.limit + 1;
    const rows: LiveUtxoRow[] = [];
    let cursor = input.cursor ?? Buffer.alloc(0);
    const batchSize =
      exclude !== undefined && exclude.size > 0
        ? Math.min(need + Math.min(exclude.size, need), 200)
        : need;
    while (rows.length < need) {
      const batch = this.stmts.selectUtxosByAddressPage.all(
        input.address,
        cursor,
        batchSize,
      ) as Record<string, unknown>[];
      if (batch.length === 0) break;
      for (const raw of batch) {
        const row = toLiveUtxoRow(raw);
        cursor = row.outref;
        if (exclude !== undefined && exclude.has(row.outref.toString("hex"))) {
          continue;
        }
        rows.push(row);
        if (rows.length === need) break;
      }
      if (batch.length < batchSize) break;
    }
    return { rows, headLevel };
  }

  private queryAddressUtxosAtSeq(
    address: string,
    targetSeq: number,
    cursor: Buffer | undefined,
    limit: number,
    exclude?: ReadonlySet<string>,
  ): readonly LiveUtxoRow[] {
    const byOutRef = new Map<string, LiveUtxoRow>();
    for (const raw of this.stmts.selectUtxosByAddressAll.all(address) as Record<
      string,
      unknown
    >[]) {
      const row = toLiveUtxoRow(raw);
      byOutRef.set(row.outref.toString("hex"), row);
    }
    const undos = this.stmts.selectUndosAboveSeq.all(targetSeq) as {
      spent_utxos: Uint8Array;
      produced_outrefs: Uint8Array;
    }[];
    for (const undo of undos) {
      for (const outRef of decodeOutRefList(undo.produced_outrefs)) {
        byOutRef.delete(outRef.toString("hex"));
      }
      for (const row of decodeUndoRows(undo.spent_utxos)) {
        if (row.address === address)
          byOutRef.set(row.outref.toString("hex"), row);
      }
    }
    return [...byOutRef.values()]
      .filter(
        (row) =>
          (cursor === undefined || Buffer.compare(row.outref, cursor) > 0) &&
          (exclude === undefined || !exclude.has(row.outref.toString("hex"))),
      )
      .sort((a, b) => Buffer.compare(a.outref, b.outref))
      .slice(0, limit + 1);
  }

  async querySpendableUtxosByOutRefs(
    input: Readonly<{
      outRefs: readonly Buffer[];
      excludeOutRefs?: ReadonlySet<string>;
      head?: ReplicaHeadLevel;
      ledgerStore?: LedgerStore;
    }>,
  ): Promise<
    Readonly<{
      rows: readonly { readonly outref: Buffer; readonly output: Buffer }[];
      headLevel: ReplicaHeadLevel;
    }>
  > {
    const currentTip = this.tip();
    const targetHead =
      input.head !== undefined && currentTip !== undefined
        ? this.headAt(input.head)
        : currentTip;
    if (
      input.head !== undefined &&
      currentTip !== undefined &&
      targetHead === undefined
    ) {
      throw new Error(
        `Requested head level '${input.head}' is not yet available`,
      );
    }
    const headLevel: ReplicaHeadLevel =
      targetHead?.headLevel ?? input.head ?? "landed";
    const exclude = input.excludeOutRefs;

    if (
      currentTip !== undefined &&
      targetHead !== undefined &&
      targetHead.seq < currentTip.seq &&
      input.ledgerStore !== undefined
    ) {
      const ledger = await input.ledgerStore.at(targetHead.utxosRoot);
      const requested = input.outRefs.filter(
        (outRef) =>
          exclude === undefined || !exclude.has(outRef.toString("hex")),
      );
      const readMap = await ledger.read(requested);
      const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
      for (const outRef of requested) {
        const entry = readMap.get(outRef.toString("hex"));
        if (entry?.output !== undefined) {
          rows.push({ outref: outRef, output: toBuffer(entry.output) });
        }
      }
      return { rows, headLevel };
    }

    const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
    for (const outRef of input.outRefs) {
      if (exclude !== undefined && exclude.has(outRef.toString("hex")))
        continue;
      const raw = this.stmts.selectUtxo.get(outRef) as
        | { output_cbor: Uint8Array }
        | undefined;
      if (raw !== undefined) {
        rows.push({
          outref: outRef,
          output: toBuffer(raw.output_cbor),
        });
      }
    }
    return { rows, headLevel };
  }

  queryRecentBlocks(
    input: Readonly<{
      cursor?: Readonly<{ endTimeMs: number; headerHash: Buffer }>;
      limit: number;
      minHeadLevel?: ReplicaHeadLevel;
    }>,
  ): readonly LandedBlockRow[] {
    const minRank =
      input.minHeadLevel === undefined
        ? 0
        : HEAD_LEVEL_RANK[input.minHeadLevel];
    const rows =
      input.cursor === undefined
        ? (this.stmts.selectRecentBlocksFirst.all(
            minRank,
            input.limit + 1,
          ) as Record<string, unknown>[])
        : (this.stmts.selectRecentBlocksAfter.all(
            minRank,
            input.cursor.endTimeMs,
            input.cursor.headerHash,
            input.limit + 1,
          ) as Record<string, unknown>[]);
    return rows.map(toLandedBlockRow);
  }

  queryBlockTxHashes(
    input: Readonly<{
      headerHash: Buffer;
      cursor?: Buffer;
      limit: number;
    }>,
  ): Readonly<{
    hashes: readonly Buffer[];
    headLevel: ReplicaHeadLevel | undefined;
  }> {
    const block = this.stmts.selectBlockHeadByHash.get(input.headerHash) as
      | { head_level: string }
      | undefined;
    if (block === undefined) {
      return { hashes: [], headLevel: undefined };
    }
    const rows = this.stmts.selectBlockTxHashes.all(
      input.headerHash,
      input.cursor ?? Buffer.alloc(0),
      input.limit + 1,
    ) as { tx_id: Uint8Array }[];
    return {
      hashes: rows.map((row) => toBuffer(row.tx_id)),
      headLevel: isReplicaHeadLevel(block.head_level)
        ? block.head_level
        : undefined,
    };
  }

  queryTxByHash(txId: Buffer): ProjectedTxInclusion | undefined {
    const row = this.stmts.selectTxByHash.get(txId) as
      | { header_hash: Uint8Array; tx_cbor: Uint8Array; head_level: string }
      | undefined;
    if (row === undefined) return undefined;
    return {
      headerHash: toBuffer(row.header_hash),
      txCbor: toBuffer(row.tx_cbor),
      headLevel: isReplicaHeadLevel(row.head_level) ? row.head_level : "landed",
    };
  }

  queryTxStatuses(
    txIds: readonly Buffer[],
    minHeadLevel?: ReplicaHeadLevel,
  ): ReadonlyMap<string, ProjectedTxStatusRow> {
    const minRank =
      minHeadLevel === undefined ? 0 : HEAD_LEVEL_RANK[minHeadLevel];
    const result = new Map<string, ProjectedTxStatusRow>();
    for (const txId of txIds) {
      const hex = txId.toString("hex");
      if (result.has(hex)) continue;
      const row = this.stmts.selectTxStatusByHash.get(txId) as
        | { header_hash: Uint8Array; head_level: string; head_rank: number }
        | undefined;
      if (row !== undefined && Number(row.head_rank) >= minRank) {
        result.set(hex, {
          headerHashHex: toBuffer(row.header_hash).toString("hex"),
          headLevel: isReplicaHeadLevel(row.head_level)
            ? row.head_level
            : "landed",
        });
      }
    }
    return result;
  }

  queryDepositProjection = (eventId: Buffer): ProjectedDepositRow | undefined =>
    queryDepositProjectionRow(this.stmts, eventId);
  queryBlockDepositEntries = (
    headerHash: Buffer,
  ): readonly BlockEventEntryRow[] =>
    queryBlockDepositEntryRows(this.stmts, headerHash);
  queryWithdrawalProjection = (
    eventId: Buffer,
  ): ProjectedWithdrawalRow | undefined =>
    queryWithdrawalProjectionRow(this.stmts, eventId);
  queryBlockWithdrawalEntries = (
    headerHash: Buffer,
  ): readonly BlockEventEntryRow[] =>
    queryBlockWithdrawalEntryRows(this.stmts, headerHash);

  queryAddressHistory(
    input: Readonly<{
      address: string;
      cursor?: Buffer;
      limit: number;
    }>,
  ): readonly { readonly txId: Buffer; readonly txCbor: Buffer }[] {
    if (this.stmts.selectAddressHistory === undefined) return [];
    const rows = this.stmts.selectAddressHistory.all(
      input.address,
      input.cursor ?? Buffer.alloc(0),
      input.limit + 1,
    ) as { tx_id: Uint8Array; tx_cbor: Uint8Array }[];
    return rows.map((row) => ({
      txId: toBuffer(row.tx_id),
      txCbor: toBuffer(row.tx_cbor),
    }));
  }

  queryRetainedDaPayload(headerHash: Buffer): RetainedDaPayloadRow | undefined {
    const row = this.stmts.selectRetainedPayload.get(headerHash) as
      | {
          header_hash: Uint8Array;
          payload_sha256: Uint8Array;
          payload_cbor: Uint8Array;
        }
      | undefined;
    return row === undefined
      ? undefined
      : {
          headerHash: toBuffer(row.header_hash),
          payloadSha256: toBuffer(row.payload_sha256),
          payloadCbor: toBuffer(row.payload_cbor),
        };
  }

  queryRetainedDaPayloadMeta(
    headerHash: Buffer,
  ): RetainedDaPayloadMeta | undefined {
    const row = this.stmts.selectRetainedPayloadMeta.get(headerHash) as
      | { payload_sha256: Uint8Array; payload_bytes: number }
      | undefined;
    if (row === undefined) return undefined;
    return {
      payloadSha256: toBuffer(row.payload_sha256),
      payloadBytes: Number(row.payload_bytes),
    };
  }

  queryRetainedDaPayloadSha256(headerHash: Buffer): Buffer | undefined {
    const row = this.stmts.selectRetainedPayloadSha256.get(headerHash) as
      | { payload_sha256: Uint8Array }
      | undefined;
    return row === undefined ? undefined : toBuffer(row.payload_sha256);
  }
}
