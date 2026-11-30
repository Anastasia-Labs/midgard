import type { DatabaseSync, StatementSync } from "node:sqlite";

import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import {
  decodeOutRefList,
  decodeUndoRows,
  HEAD_LEVEL_RANK,
  isReplicaHeadLevel,
  type LiveUtxoRow,
} from "./schema.js";
import {
  type LandedBlockRow,
  type ProjectedDepositRow,
  type ProjectedTxInclusion,
  type ProjectedTxStatusRow,
  type ProjectionTip,
  type RetainedDaPayloadRow,
  toBuffer,
  toLandedBlockRow,
} from "./types.js";

const toLiveUtxoRow = (raw: Record<string, unknown>): LiveUtxoRow => ({
  outref: toBuffer(raw.outref),
  address: String(raw.address),
  txId: toBuffer(raw.tx_id),
  outputCbor: toBuffer(raw.output_cbor),
  sourceEventId:
    raw.source_event_id === null ? null : toBuffer(raw.source_event_id),
});

export class MgNodeProjectionQueries {
  private readonly getMeta: StatementSync;
  private readonly selectUtxo: StatementSync;
  private readonly selectUtxosByAddressPage: StatementSync;
  private readonly selectUtxosByAddressAll: StatementSync;
  private readonly selectUndosAboveSeq: StatementSync;
  private readonly selectBlockByHash: StatementSync;
  private readonly selectLatestBlockAtRank: StatementSync;
  private readonly selectRecentBlocksFirst: StatementSync;
  private readonly selectRecentBlocksAfter: StatementSync;
  private readonly selectBlockTxHashes: StatementSync;
  private readonly selectTxByHash: StatementSync;
  private readonly selectTxStatusByHash: StatementSync;
  private readonly selectDepositByEventId: StatementSync;
  private readonly selectAddressHistory?: StatementSync;
  private readonly selectRetainedPayload?: StatementSync;
  private readonly selectRetainedPayloadSha256?: StatementSync;

  constructor(
    db: DatabaseSync,
    options: Readonly<{ indexHistory: boolean; retainDaPayloads: boolean }>,
  ) {
    this.getMeta = db.prepare(
      "SELECT value FROM projection_meta WHERE key = ?",
    );
    this.selectUtxo = db.prepare(
      "SELECT outref, address, tx_id, output_cbor, source_event_id FROM live_utxos WHERE outref = ?",
    );
    this.selectUtxosByAddressPage = db.prepare(
      `SELECT outref, address, tx_id, output_cbor, source_event_id
        FROM live_utxos WHERE address = ? AND outref > ? ORDER BY outref ASC LIMIT ?`,
    );
    this.selectUtxosByAddressAll = db.prepare(
      "SELECT outref, address, tx_id, output_cbor, source_event_id FROM live_utxos WHERE address = ?",
    );
    this.selectUndosAboveSeq = db.prepare(
      "SELECT spent_utxos, produced_outrefs FROM block_undo WHERE seq > ? ORDER BY seq DESC",
    );
    this.selectBlockByHash = db.prepare(
      "SELECT * FROM landed_blocks WHERE header_hash = ?",
    );
    this.selectLatestBlockAtRank = db.prepare(
      "SELECT * FROM landed_blocks WHERE head_rank >= ? ORDER BY seq DESC LIMIT 1",
    );
    this.selectRecentBlocksFirst = db.prepare(
      `SELECT * FROM landed_blocks WHERE head_rank >= ?
        ORDER BY end_time_ms DESC, header_hash DESC LIMIT ?`,
    );
    this.selectRecentBlocksAfter = db.prepare(
      `SELECT * FROM landed_blocks WHERE head_rank >= ? AND (end_time_ms, header_hash) < (?, ?)
        ORDER BY end_time_ms DESC, header_hash DESC LIMIT ?`,
    );
    this.selectBlockTxHashes = db.prepare(
      "SELECT tx_id FROM tx_inclusions WHERE header_hash = ? AND tx_id > ? ORDER BY tx_id ASC LIMIT ?",
    );
    this.selectTxByHash = db.prepare(
      `SELECT t.tx_id, t.header_hash, t.tx_cbor, b.head_level
        FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
        WHERE t.tx_id = ?`,
    );
    this.selectTxStatusByHash = db.prepare(
      `SELECT t.header_hash, b.head_level, b.head_rank
        FROM tx_inclusions t JOIN landed_blocks b ON b.header_hash = t.header_hash
        WHERE t.tx_id = ?`,
    );
    this.selectDepositByEventId = db.prepare(
      `SELECT d.header_hash, b.head_level
        FROM block_deposits d JOIN landed_blocks b ON b.header_hash = d.header_hash
        WHERE d.event_id = ?`,
    );
    if (options.indexHistory) {
      this.selectAddressHistory = db.prepare(
        `SELECT h.tx_id, t.tx_cbor FROM address_history h
          JOIN tx_inclusions t ON t.tx_id = h.tx_id
          WHERE h.address = ? AND h.tx_id > ? ORDER BY h.tx_id ASC LIMIT ?`,
      );
    }
    if (options.retainDaPayloads) {
      this.selectRetainedPayload = db.prepare(
        "SELECT header_hash, payload_sha256, payload_cbor FROM retained_da_payloads WHERE header_hash = ?",
      );
      this.selectRetainedPayloadSha256 = db.prepare(
        "SELECT payload_sha256 FROM retained_da_payloads WHERE header_hash = ?",
      );
    }
  }

  private meta(key: string): string | undefined {
    return (this.getMeta.get(key) as { value: string } | undefined)?.value;
  }

  tip(): ProjectionTip | undefined {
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

  anchorHeadLevel(): ReplicaHeadLevel | undefined {
    const raw = this.meta("anchor_head_level");
    return isReplicaHeadLevel(raw) ? raw : undefined;
  }

  headAt(minHeadLevel: ReplicaHeadLevel): ProjectionTip | undefined {
    const currentTip = this.tip();
    if (currentTip === undefined) return undefined;
    if (
      HEAD_LEVEL_RANK[currentTip.headLevel] >= HEAD_LEVEL_RANK[minHeadLevel]
    ) {
      return currentTip;
    }
    const row = this.selectLatestBlockAtRank.get(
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
    const anchorHash = this.meta("anchor_header_hash");
    const anchorRoot = this.meta("anchor_utxos_root");
    const anchorHead = this.anchorHeadLevel();
    return anchorHash !== undefined &&
      anchorRoot !== undefined &&
      anchorHead !== undefined &&
      HEAD_LEVEL_RANK[anchorHead] >= HEAD_LEVEL_RANK[minHeadLevel]
      ? {
          headerHash: anchorHash,
          utxosRoot: anchorRoot,
          headLevel: anchorHead,
          seq: 0,
        }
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
      const batch = this.selectUtxosByAddressPage.all(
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
    for (const raw of this.selectUtxosByAddressAll.all(address) as Record<
      string,
      unknown
    >[]) {
      const row = toLiveUtxoRow(raw);
      byOutRef.set(row.outref.toString("hex"), row);
    }
    const undos = this.selectUndosAboveSeq.all(targetSeq) as {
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
          rows.push({ outref: outRef, output: Buffer.from(entry.output) });
        }
      }
      return { rows, headLevel };
    }

    const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
    for (const outRef of input.outRefs) {
      if (exclude !== undefined && exclude.has(outRef.toString("hex")))
        continue;
      const raw = this.selectUtxo.get(outRef) as
        | { outref: Uint8Array; output_cbor: Uint8Array }
        | undefined;
      if (raw !== undefined) {
        rows.push({
          outref: toBuffer(raw.outref),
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
        ? (this.selectRecentBlocksFirst.all(minRank, input.limit + 1) as Record<
            string,
            unknown
          >[])
        : (this.selectRecentBlocksAfter.all(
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
    const block = this.selectBlockByHash.get(input.headerHash) as
      | { head_level: string }
      | undefined;
    const rows = this.selectBlockTxHashes.all(
      input.headerHash,
      input.cursor ?? Buffer.alloc(0),
      input.limit + 1,
    ) as { tx_id: Uint8Array }[];
    return {
      hashes: rows.map((row) => toBuffer(row.tx_id)),
      headLevel:
        block !== undefined && isReplicaHeadLevel(block.head_level)
          ? block.head_level
          : undefined,
    };
  }

  queryTxByHash(txId: Buffer): ProjectedTxInclusion | undefined {
    const row = this.selectTxByHash.get(txId) as
      | Record<string, unknown>
      | undefined;
    if (row === undefined) return undefined;
    return {
      txId: toBuffer(row.tx_id),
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
      const row = this.selectTxStatusByHash.get(txId) as
        | { header_hash: Uint8Array; head_level: string; head_rank: number }
        | undefined;
      if (row !== undefined && Number(row.head_rank) >= minRank) {
        result.set(hex, {
          txIdHex: hex,
          headerHashHex: toBuffer(row.header_hash).toString("hex"),
          headLevel: isReplicaHeadLevel(row.head_level)
            ? row.head_level
            : "landed",
        });
      }
    }
    return result;
  }

  queryDepositProjection(eventId: Buffer): ProjectedDepositRow | undefined {
    const row = this.selectDepositByEventId.get(eventId) as
      | { header_hash: Uint8Array; head_level: string }
      | undefined;
    return row === undefined
      ? undefined
      : {
          headerHashHex: toBuffer(row.header_hash).toString("hex"),
          headLevel: isReplicaHeadLevel(row.head_level)
            ? row.head_level
            : "landed",
        };
  }

  queryAddressHistory(
    input: Readonly<{
      address: string;
      cursor?: Buffer;
      limit: number;
    }>,
  ): readonly { readonly txId: Buffer; readonly txCbor: Buffer }[] {
    if (this.selectAddressHistory === undefined) return [];
    const rows = this.selectAddressHistory.all(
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
    if (this.selectRetainedPayload === undefined) return undefined;
    const row = this.selectRetainedPayload.get(headerHash) as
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

  queryRetainedDaPayloadSha256(headerHash: Buffer): Buffer | undefined {
    if (this.selectRetainedPayloadSha256 === undefined) return undefined;
    const row = this.selectRetainedPayloadSha256.get(headerHash) as
      | { payload_sha256: Uint8Array }
      | undefined;
    return row === undefined ? undefined : toBuffer(row.payload_sha256);
  }
}
