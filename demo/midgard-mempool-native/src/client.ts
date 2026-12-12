import {
  loadNativeMempoolAddon,
  type NativeMempoolAddon,
  type NativeOpenConfig,
} from "./native-loader.js";
import type {
  AdmitBatchOptions,
  AdmitBatchResult,
  AdvanceWatermarkResult,
  CausalMempoolConfig,
  EvictionResult,
  ForeignBlockReconcileInput,
  ForeignBlockReconcileResult,
  MempoolDiagnostics,
  OpenSummary,
  PruneWalResult,
  SelectedTx,
  SelectionOptions,
  TxAdmissionInput,
  UtxoEntry,
  WalRangeOptions,
  WalRangeResult,
} from "./types.js";
import {
  packAdmitBatch,
  packForeignReconcile,
  packOutrefList,
  packUtxoList,
  unpackAdmitBatchResult,
  unpackEvictionResult,
  unpackForeignReconcileResult,
  unpackSelectedBatch,
} from "./wire.js";

const toOptionalBigInt = (
  value: bigint | number | undefined,
): bigint | undefined =>
  value === undefined
    ? undefined
    : typeof value === "bigint"
      ? value
      : BigInt(value);

export class CausalMempool {
  private readonly addon: NativeMempoolAddon;
  private readonly handle: number;
  private closed = false;
  public readonly openSummary: OpenSummary;

  private constructor(
    addon: NativeMempoolAddon,
    handle: number,
    openSummary: OpenSummary,
  ) {
    this.addon = addon;
    this.handle = handle;
    this.openSummary = openSummary;
  }

  public static open(
    config: CausalMempoolConfig,
    initialBaseUtxos?: readonly UtxoEntry[],
    addonPath?: string,
  ): CausalMempool {
    const addon = loadNativeMempoolAddon(addonPath);
    const nativeConfig: NativeOpenConfig = {
      walDir: config.walDir,
      segmentMaxBytes: toOptionalBigInt(config.segmentMaxBytes),
      groupCommitWindowUs: config.groupCommitWindowUs,
      groupCommitMaxBytes: config.groupCommitMaxBytes,
      groupCommitMaxRecords: config.groupCommitMaxRecords,
      syncMode: config.syncMode,
      requireBaseUtxos: config.requireBaseUtxos,
      weightPerByte: toOptionalBigInt(config.weightPerByte),
      memUnitsPerWeight: toOptionalBigInt(config.memUnitsPerWeight),
      stepsPerWeight: toOptionalBigInt(config.stepsPerWeight),
    };
    const packedBase =
      initialBaseUtxos && initialBaseUtxos.length > 0
        ? packUtxoList(initialBaseUtxos)
        : undefined;
    const opened = addon.open(nativeConfig, packedBase);
    const { handle, ...summary } = opened;
    return new CausalMempool(addon, handle, summary);
  }

  public async admitBatch(
    txs: readonly TxAdmissionInput[],
    options?: AdmitBatchOptions,
  ): Promise<AdmitBatchResult> {
    const packed = packAdmitBatch(txs, options);
    const raw = await this.addon.admitBatchAsync(this.handle, packed);
    return unpackAdmitBatchResult(raw);
  }

  public async advanceWatermark(
    walEndSeq: bigint,
    headerHash: Uint8Array,
  ): Promise<AdvanceWatermarkResult> {
    return this.addon.advanceWatermarkAsync(this.handle, walEndSeq, headerHash);
  }

  public reconcileForeignBlock(
    input: ForeignBlockReconcileInput,
  ): ForeignBlockReconcileResult {
    const packed = packForeignReconcile(input);
    const raw = this.addon.reconcileForeignBlock(this.handle, packed);
    return unpackForeignReconcileResult(raw);
  }

  public peekCausalBatch(options?: SelectionOptions): SelectedTx[] {
    const raw = this.addon.peekCausalBatch(this.handle, options);
    return unpackSelectedBatch(raw);
  }

  public drainOrdered(options?: SelectionOptions): SelectedTx[] {
    const raw = this.addon.drainOrdered(this.handle, options);
    return unpackSelectedBatch(raw);
  }

  public readWalRange(
    afterSeq: bigint,
    options?: WalRangeOptions,
  ): WalRangeResult {
    return this.addon.readWalRange(
      this.handle,
      afterSeq,
      options?.maxBytes ?? 2 * 1024 * 1024,
      options?.maxRecords ?? 4_096,
    );
  }

  public pruneWalThrough(throughSeq: bigint): PruneWalResult {
    return this.addon.pruneWalThrough(this.handle, throughSeq);
  }

  public evictLowestFee(
    maxTxCount: number,
    targetFreeBytes?: bigint,
  ): EvictionResult {
    const raw = this.addon.evictLowestFee(
      this.handle,
      maxTxCount,
      targetFreeBytes,
    );
    return unpackEvictionResult(raw);
  }

  public seedBaseUtxos(utxos: readonly UtxoEntry[]): number {
    return this.addon.seedBaseUtxos(this.handle, packUtxoList(utxos));
  }

  public applyBaseDelta(
    spent: readonly Uint8Array[],
    produced: readonly UtxoEntry[],
  ): void {
    this.addon.applyBaseDelta(
      this.handle,
      packOutrefList(spent),
      packUtxoList(produced),
    );
  }

  public hasTx(txId: Uint8Array): boolean {
    return this.addon.hasTx(this.handle, txId);
  }

  public getLiveUtxo(outref: Uint8Array): Uint8Array | undefined {
    return this.addon.getLiveUtxo(this.handle, outref) ?? undefined;
  }

  public diagnostics(): MempoolDiagnostics {
    return this.addon.diagnostics(this.handle);
  }

  public close(): void {
    if (this.closed) return;
    this.closed = true;
    this.addon.close(this.handle);
  }

  public [Symbol.dispose](): void {
    this.close();
  }
}
