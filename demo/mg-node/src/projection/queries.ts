import type { DatabaseSync } from "node:sqlite";

import type { EventBlockProofJson } from "@al-ft/midgard-core/mmr";
import type { EventKind } from "@al-ft/midgard-l1-follower/events";
import type {
  ReplicaHeadLevel,
  ReplicaTrackedTip,
} from "@al-ft/midgard-replica";

import {
  MergedMmrProofCache,
  queryBlockWithdrawalEntryRows,
  queryDepositProjectionRow,
  queryWithdrawalProjectionRow,
} from "./event-proofs.js";
import type { OutputExclusion } from "./l1-events.js";
import { prepareReadStmts, type ProjectionReadStmts } from "./read-stmts.js";
import type { HistoricalLedgerStore } from "./reader.js";
import {
  HEAD_LEVEL_RANK,
  isReplicaHeadLevel,
  type LiveUtxoRow,
  type TxPosition,
} from "./schema.js";
import {
  type BlockEventEntryRow,
  type EventsPage,
  type IncludedEvent,
  type LandedBlockRow,
  type ListedTx,
  type ProjectedDepositRow,
  type ProjectedTxInclusion,
  type ProjectedTxStatusRow,
  type ProjectedWithdrawalRow,
  type ProjectionTip,
  toBlockPlace,
  toBuffer,
  toLandedBlockRow,
} from "./types.js";

export const toLiveUtxoRow = (raw: Record<string, unknown>): LiveUtxoRow => ({
  outref: toBuffer(raw.outref),
  address: String(raw.address),
  outputCbor: toBuffer(raw.output_cbor),
});

export class MgNodeProjectionQueries {
  private readonly stmts: ProjectionReadStmts;
  private readonly mergedMmrCache = new MergedMmrProofCache();
  private cachedTip: ProjectionTip | undefined;
  private cachedAnchor: ProjectionTip | undefined;

  constructor(db: DatabaseSync, options: Readonly<{ archive: boolean }>) {
    this.stmts = prepareReadStmts(db, options);
    this.cachedTip = this.loadTip();
    this.cachedAnchor = this.loadAnchor();
  }

  private meta(key: string): string | undefined {
    return (this.stmts.getMeta.get(key) as { value: string } | undefined)
      ?.value;
  }

  storedTipHeaderHash(): string | undefined {
    return this.meta("tip_header_hash");
  }

  private loadTip(): ProjectionTip | undefined {
    const headerHash = this.storedTipHeaderHash();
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

  reloadMeta(): void {
    this.cachedTip = this.loadTip();
    this.cachedAnchor = this.loadAnchor();
    this.mergedMmrCache.invalidate();
  }

  tip(): ProjectionTip | undefined {
    return this.cachedTip;
  }

  anchor(): ProjectionTip | undefined {
    return this.cachedAnchor;
  }

  persistedChain(): readonly ReplicaTrackedTip[] {
    const anchor = this.cachedAnchor;
    if (anchor === undefined) return [];
    const rows = this.stmts.selectTrackedBlocksAsc.all() as {
      header_hash: Uint8Array;
      parent_hash: Uint8Array;
      utxos_root: Uint8Array;
      head_level: string;
    }[];
    const chain: ReplicaTrackedTip[] = [];
    if (rows[0]?.head_level !== "final") {
      chain.push({
        headerHash: anchor.headerHash,
        prevHeaderHash: "",
        utxosRoot: anchor.utxosRoot,
        headLevel: anchor.headLevel,
      });
    }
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
      exclude?: OutputExclusion;
      head?: ReplicaHeadLevel;
    }>,
  ): Readonly<{ rows: readonly LiveUtxoRow[]; headLevel: ReplicaHeadLevel }> {
    const currentTip = this.tip();
    const { exclude } = input;
    const targetHead =
      input.head !== undefined && currentTip !== undefined
        ? this.headAt(input.head)
        : currentTip;
    const headLevel: ReplicaHeadLevel =
      targetHead?.headLevel ?? input.head ?? "landed";

    const olderSeq =
      currentTip !== undefined &&
      targetHead !== undefined &&
      targetHead.seq < currentTip.seq
        ? targetHead.seq
        : undefined;

    const need = input.limit + 1;
    const rows: LiveUtxoRow[] = [];
    let cursor = input.cursor ?? Buffer.alloc(0);
    const batchSize =
      exclude !== undefined && exclude.size > 0
        ? Math.min(need + Math.min(exclude.size, need), 200)
        : need;
    while (rows.length < need) {
      const page = [input.address, cursor, batchSize] as const;
      const batch: Record<string, unknown>[] =
        olderSeq === undefined
          ? this.stmts.selectUtxosByAddressPage.all(...page)
          : this.stmts.selectUtxosByAddressPageAtSeq.all(...page, olderSeq);
      if (batch.length === 0) break;
      for (const raw of batch) {
        const row = toLiveUtxoRow(raw);
        cursor = row.outref;
        if (exclude?.excludes(row.outref.toString("hex"), row.outputCbor))
          continue;
        rows.push(row);
        if (rows.length === need) break;
      }
      if (batch.length < batchSize) break;
    }
    return { rows, headLevel };
  }

  async querySpendableUtxosByOutRefs(
    input: Readonly<{
      outRefs: readonly Buffer[];
      exclude?: OutputExclusion;
      head?: ReplicaHeadLevel;
      ledgerStore?: HistoricalLedgerStore;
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
    const { exclude } = input;

    if (
      currentTip !== undefined &&
      targetHead !== undefined &&
      targetHead.seq < currentTip.seq &&
      input.ledgerStore !== undefined
    ) {
      const ledger = await input.ledgerStore.at(targetHead.utxosRoot);
      const readMap = await ledger.read(input.outRefs);
      const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
      for (const outRef of input.outRefs) {
        const outRefHex = outRef.toString("hex");
        const held = readMap.get(outRefHex)?.output;
        if (held === undefined) continue;
        const output = toBuffer(held);
        if (!exclude?.excludes(outRefHex, output))
          rows.push({ outref: outRef, output });
      }
      return { rows, headLevel };
    }

    const rows: { readonly outref: Buffer; readonly output: Buffer }[] = [];
    for (const outRef of input.outRefs) {
      const output = this.getLiveOutput(outRef);
      if (
        output !== undefined &&
        !exclude?.excludes(outRef.toString("hex"), output)
      )
        rows.push({ outref: outRef, output });
    }
    return { rows, headLevel };
  }

  getLiveOutput(outRef: Buffer): Buffer | undefined {
    const raw = this.stmts.selectUtxo.get(outRef) as
      | { output_cbor: Uint8Array }
      | undefined;
    return raw === undefined ? undefined : toBuffer(raw.output_cbor);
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

  queryBlock(headerHash: Buffer): LandedBlockRow | undefined {
    const row = this.stmts.selectBlockByHash.get(headerHash);
    return row === undefined ? undefined : toLandedBlockRow(row);
  }

  queryBlockTxHashes(
    input: Readonly<{ headerHash: Buffer; cursor?: Buffer; limit: number }>,
  ): readonly Buffer[] {
    return this.stmts.selectBlockTxHashes
      .all(input.headerHash, input.cursor ?? Buffer.alloc(0), input.limit + 1)
      .map((row) => toBuffer(row.tx_id));
  }

  queryTxByHash(txId: Buffer): ProjectedTxInclusion | undefined {
    const row = this.stmts.selectTxByHash.get(txId);
    return row === undefined
      ? undefined
      : {
          ...toBlockPlace(row),
          txCbor: row.tx_cbor === null ? undefined : toBuffer(row.tx_cbor),
        };
  }

  queryTxStatus(txId: Buffer): ProjectedTxStatusRow | undefined {
    const row = this.stmts.selectTxStatusByHash.get(txId);
    if (row === undefined) return undefined;
    return {
      headerHashHex: toBuffer(row.header_hash).toString("hex"),
      headLevel: isReplicaHeadLevel(row.head_level) ? row.head_level : "landed",
    };
  }

  /** Start of the oldest block whose transactions are all still on record. */
  queryTxRecordsFromMs(): number | undefined {
    const row = this.stmts.selectTxRecordsFrom.get();
    return row === undefined ? undefined : Number(row.start_time_ms);
  }

  queryDepositProjection = (eventId: Buffer): ProjectedDepositRow | undefined =>
    queryDepositProjectionRow(this.stmts, eventId);
  queryWithdrawalProjection = (
    eventId: Buffer,
  ): ProjectedWithdrawalRow | undefined =>
    queryWithdrawalProjectionRow(this.stmts, eventId);
  queryBlockWithdrawalEntries = (
    headerHash: Buffer,
  ): readonly BlockEventEntryRow[] =>
    queryBlockWithdrawalEntryRows(this.stmts, headerHash);
  queryMergedEventBlockProof = (
    headerHashHex: string,
  ): EventBlockProofJson | null =>
    this.mergedMmrCache.queryProof(
      this.stmts,
      this.cachedAnchor?.headerHash,
      headerHashHex,
    );
  invalidateMergedMmrCache = (): void => {
    this.mergedMmrCache.invalidate();
  };

  /**
   * Landed transactions, newest block first: every one, or those of one address.
   * Complete on an archive node only.
   */
  queryTxs(
    input: Readonly<{
      address?: string;
      before?: TxPosition;
      limit: number;
    }>,
  ): readonly ListedTx[] {
    const page = [
      input.before?.seq ?? Number.MAX_SAFE_INTEGER,
      input.before?.txId ?? Buffer.alloc(0),
      input.limit + 1,
    ] as const;
    const rows =
      input.address === undefined
        ? this.stmts.selectLatestTxs.all(...page)
        : (this.stmts.selectAddressTxs?.all(input.address, ...page) ?? []);
    return rows.map((row) => ({
      ...toBlockPlace(row),
      seq: Number(row.seq),
      txId: toBuffer(row.tx_id),
      txCbor: toBuffer(row.tx_cbor),
    }));
  }

  /** One owner's deposits or withdrawals that are in blocks, newest block first. */
  queryEventsOf(
    kind: EventKind,
    { owner, before, limit }: EventsPage,
  ): readonly IncludedEvent[] {
    const statement =
      kind === "deposit"
        ? this.stmts.selectDepositsByOwner
        : this.stmts.selectWithdrawalsByOwner;
    return statement
      .all(
        owner,
        before?.timeMs ?? Number.MAX_SAFE_INTEGER,
        before?.eventId ?? Buffer.alloc(0),
        limit + 1,
      )
      .map((row) => ({
        block: toBlockPlace(row),
        timeMs: Number(row.end_time_ms),
        eventId: toBuffer(row.event_id),
        content: row.content === null ? null : toBuffer(row.content),
      }));
  }

  queryRetainedManifest(headerHash: Buffer) {
    const rows = this.stmts.selectRetainedManifest.all(headerHash);
    const first = rows[0];
    return first === undefined
      ? undefined
      : {
          header: toBuffer(first.header_cbor),
          blobs: rows.map((row) => ({
            blobId: toBuffer(row.blob_id),
            byteLength: Number(row.byte_length),
          })),
        };
  }
  queryRetainedBlob(blobId: Buffer): Buffer | undefined {
    const row = this.stmts.selectRetainedBlob.get(blobId);
    return row === undefined ? undefined : toBuffer(row.blob);
  }
}
