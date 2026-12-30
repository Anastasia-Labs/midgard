import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import {
  layerMethod,
  type MethodLayer,
} from "@al-ft/midgard-test-support/method-layer";
import {
  CML,
  coreToTxOutput,
  Emulator,
  type UTxO,
  utxoToCore,
} from "@lucid-evolution/lucid";

import {
  computeFraudProofRawL1PointId,
  computeFraudProofRawL1RollbackCursor,
} from "../../src/workflow/raw-l1-snapshot.admit-fraud-proof-raw-l1-transaction.js";
import {
  FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY,
  FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
  type FraudProofRawL1Snapshot,
  type FraudProofRawL1SnapshotAuthority,
  type FraudProofRawL1Transaction,
  type FraudProofRawL1Utxo,
} from "../../src/workflow/raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";
import { layerEmulatorMempool } from "./emulator-pending.js";
// Emulator exposes no native header hash. This encoder belongs only to this
// mocked raw-authority test domain; height/slot come from its real public API.
export const syntheticEmulatorPoint = (blockHeight: number, slot: number) => {
  const value = {
    slot: String(slot),
    blockNo: String(blockHeight),
    blockHash: blockHeight.toString(16).padStart(64, "0"),
  };
  return { ...value, pointId: computeFraudProofRawL1PointId(value) };
};
const raw = (
  outRef: string,
  output: CML.TransactionOutput,
): FraudProofRawL1Utxo => ({
  outRef,
  outputCbor: output.to_canonical_cbor_hex(),
  datumCbor: output.datum()?.as_datum()?.to_canonical_cbor_hex() ?? null,
  referenceScriptCbor: output.script_ref()?.to_canonical_cbor_hex() ?? null,
});
/**
 * Layers a pass-through observer over `Emulator.prototype.submitTx`. It sees
 * each transaction the real emulator accepted, after any layer installed
 * before it (such as {@link recordCrossBlockRawEmulator}'s). Restore it before
 * the layers beneath it.
 */
export const observeEmulatorSubmissions = (
  observe: (txHash: string, cbor: string) => void,
): MethodLayer =>
  layerMethod(
    Emulator.prototype,
    "submitTx",
    (next) =>
      async function (this: Emulator, cbor: string) {
        const txHash = await next.call(this, cbor);
        observe(txHash, cbor);
        return txHash;
      },
  );

export const recordCrossBlockRawEmulator = (
  options: {
    /**
     * Records only this emulator's submissions, through layers on the
     * emulator itself that never need restoring. The submit layer dispatches
     * to the prototype's submitTx at each call, so a prototype layer
     * installed after it still sees every one.
     */
    readonly emulator?: Emulator;
    /**
     * The emulator mempool's transactions at each capture, in order, from an
     * `emulatorPending` the caller installed. When omitted, the recorder
     * layers the mempool over the provider reads itself, from the bytes it
     * records (`layerEmulatorMempool`): every read, as every capture, is the
     * ledger with the node's mempool applied.
     */
    readonly pending?: () => readonly PendingTransaction[];
  } = {},
) => {
  type BaseRow = Omit<
    FraudProofRawL1Transaction,
    "confirmationDepth" | "inclusionPoint"
  >;
  const rows: BaseRow[] = [];
  const rowsByHash = new Map<string, BaseRow>();
  const signedCbors = new Map<string, string>();
  // Submission coordinates are diagnostic metadata, separate from the raw
  // rows. Actual inclusion is read from Emulator.getTransactionStatus.
  type AcceptedTransaction = Readonly<{
    txHash: string;
    transactionCbor: string;
    slot: number;
    unixTimeMs: number;
  }>;
  const acceptedTransactions = new Map<string, AcceptedTransaction>();
  // A recorder bound to its emulator captures at that emulator's tip before
  // anything it records has landed, as a follower captures at its applied
  // tip; one on the prototype knows its emulator from the first submission.
  const recorded: { emulator?: Emulator } = { emulator: options.emulator };
  // Layers, not vi.spyOn: a caller may stack its own observer on submitTx
  // (see @al-ft/midgard-test-support/method-layer), and both must see every
  // real submission.
  const record = (next: Emulator["submitTx"]) =>
    async function (this: Emulator, cbor: string) {
      const tx = CML.Transaction.from_cbor_hex(cbor);
      const body = tx.body();
      const resolve = (inputs: CML.TransactionInputList | undefined) => {
        const result: FraudProofRawL1Utxo[] = [];
        for (let i = 0; i < (inputs?.len() ?? 0); i++) {
          const input = inputs!.get(i);
          const hash = input.transaction_id().to_hex();
          const index = Number(input.index());
          const key = hash + index;
          const found = this.ledger[key] ?? this.mempool[key];
          if (found === undefined)
            throw new Error(
              `recorded input ${hash}#${index} missing from emulator ledger`,
            );
          result.push(raw(`${hash}#${index}`, utxoToCore(found.utxo).output()));
        }
        return result;
      };
      const resolvedInputs = resolve(body.inputs());
      const resolvedReferenceInputs = resolve(body.reference_inputs());
      const acceptedSlot = this.slot;
      const acceptedTime = this.now();
      const hash = await next.call(this, cbor);
      recorded.emulator = this;
      // The same bytes sent again, after a mempool dropped them or a rollback
      // reverted them, invalidate cached confirmation status for this emulator.
      if (signedCbors.has(hash)) {
        const idx = captureIndices.get(this);
        if (idx !== undefined) idx.needsResync = true;
        return hash;
      }
      signedCbors.set(hash, cbor);
      acceptedTransactions.set(hash, {
        txHash: hash,
        transactionCbor: cbor,
        slot: acceptedSlot,
        unixTimeMs: acceptedTime,
      });
      const row: BaseRow = {
        txHash: hash,
        bodyCbor: body.to_cbor_hex(),
        witnessSetCbor: tx.witness_set().to_cbor_hex(),
        redeemersCbor:
          tx.witness_set().redeemers()?.to_canonical_cbor_hex() ?? null,
        isValid: true,
        resolvedInputs,
        resolvedReferenceInputs,
      };
      rows.push(row);
      rowsByHash.set(hash, row);
      return hash;
    };
  const submissions =
    options.emulator === undefined
      ? layerMethod(Emulator.prototype, "submitTx", record)
      : layerMethod(options.emulator, "submitTx", () =>
          record(function (this: Emulator, cbor: string) {
            return Emulator.prototype.submitTx.call(this, cbor);
          }),
        );
  const mempool =
    options.pending === undefined
      ? layerEmulatorMempool(options.emulator ?? Emulator.prototype, (txHash) =>
          signedCbors.get(txHash),
        )
      : undefined;
  // A recorded row's bytes never change, so each is decoded once, by its
  // hash: the units its inputs and outputs carry, and its outputs as raw
  // UTxOs. Decoding them again at every capture left cardano-multiplatform-lib
  // garbage that only a later GC frees, enough over a long file to exhaust
  // the worker's reserved wasm memory (see
  // midgard-test-support/cml-memory-reserve.js), after which every capture
  // paid for full GCs.
  const decoded = new Map<
    string,
    Readonly<{ units: ReadonlySet<string>; outputs: FraudProofRawL1Utxo[] }>
  >();
  const decodedOf = (
    row: Pick<
      FraudProofRawL1Transaction,
      "txHash" | "bodyCbor" | "resolvedInputs"
    >,
  ) => {
    const known = decoded.get(row.txHash);
    if (known !== undefined) return known;
    const units = new Set<string>();
    const carry = (output: CML.TransactionOutput) => {
      for (const [unit, quantity] of Object.entries(
        coreToTxOutput(output).assets,
      ))
        if (quantity !== 0n) units.add(unit);
    };
    for (const input of row.resolvedInputs)
      carry(CML.TransactionOutput.from_cbor_hex(input.outputCbor));
    const body = CML.TransactionBody.from_cbor_hex(row.bodyCbor).outputs();
    const outputs = Array.from({ length: body.len() }, (_, index) => {
      const output = body.get(index);
      carry(output);
      return raw(`${row.txHash}#${index}`, output);
    });
    const entry = { units, outputs };
    decoded.set(row.txHash, entry);
    return entry;
  };
  type ConfirmedMeta = Readonly<{
    order: number;
    row: BaseRow;
    blockHeight: number;
    inclusionPoint: ReturnType<typeof syntheticEmulatorPoint>;
  }>;
  // Incremental per-emulator confirmation & unit index. When a test never
  // mutates `emulator.transactionHistory`, rewinds `blockHeight`, or resubmits
  // a recorded hash, each capture only inspects new/unconfirmed rows; once a
  // rollback or history mutation is detected, every row is re-checked from
  // `getTransactionStatus` so reverted or re-included txs never stay stale.
  type CaptureIndex = {
    scanned: number;
    unconfirmed: number[];
    latest: ConfirmedMeta | undefined;
    byUnit: Map<string, ConfirmedMeta[]>;
    lastBlockHeight: number;
    history: "private" | "replaced" | "exposed";
    historyDescriptor?: PropertyDescriptor;
    needsResync: boolean;
  };
  const captureIndices = new Map<Emulator, CaptureIndex>();
  const watchTransactionHistory = (emulator: Emulator, idx: CaptureIndex) => {
    const desc = Object.getOwnPropertyDescriptor(
      emulator,
      "transactionHistory",
    );
    if (desc?.configurable !== true || desc.get === undefined) {
      idx.history = "exposed";
      return;
    }
    const origGet = desc.get;
    const origSet = desc.set;
    Object.defineProperty(emulator, "transactionHistory", {
      configurable: true,
      enumerable: desc.enumerable ?? true,
      get() {
        idx.history = "exposed";
        return origGet.call(this);
      },
      set(value) {
        idx.history = "replaced";
        origSet?.call(this, value);
      },
    });
    idx.historyDescriptor = desc;
  };
  const indexFor = (emulator: Emulator): CaptureIndex => {
    let idx = captureIndices.get(emulator);
    if (idx === undefined) {
      idx = {
        scanned: 0,
        unconfirmed: [],
        latest: undefined,
        byUnit: new Map(),
        lastBlockHeight: emulator.blockHeight,
        history: "private",
        needsResync: false,
      };
      captureIndices.set(emulator, idx);
      watchTransactionHistory(emulator, idx);
    }
    return idx;
  };
  if (options.emulator !== undefined) indexFor(options.emulator);
  const resetConfirmed = (idx: CaptureIndex) => {
    idx.scanned = 0;
    idx.unconfirmed.length = 0;
    idx.latest = undefined;
    idx.byUnit.clear();
    idx.needsResync = false;
  };

  /** Restore a detached recorder snapshot after replacing the emulator's
   * history. The caller hands off the replacement and keeps no mutable alias.
   * A history read through the getter can still change between captures. */
  const resetRecordedHistory = (seed: {
    readonly rows: readonly BaseRow[];
    readonly signedCbors: Iterable<readonly [string, string]>;
    readonly acceptedTransactions: Iterable<
      readonly [string, AcceptedTransaction]
    >;
  }) => {
    rows.length = 0;
    rowsByHash.clear();
    signedCbors.clear();
    acceptedTransactions.clear();
    for (const row of seed.rows) {
      rows.push(row);
      rowsByHash.set(row.txHash, row);
    }
    for (const [hash, cbor] of seed.signedCbors) signedCbors.set(hash, cbor);
    for (const [hash, tx] of seed.acceptedTransactions)
      acceptedTransactions.set(hash, tx);
    for (const hash of decoded.keys())
      if (!rowsByHash.has(hash)) decoded.delete(hash);
    for (const [emulator, idx] of captureIndices) {
      resetConfirmed(idx);
      if (emulator === recorded.emulator && idx.history === "replaced")
        idx.history = "private";
    }
  };

  const syncConfirmed = async (emulator: Emulator): Promise<CaptureIndex> => {
    const idx = indexFor(emulator);
    if (
      idx.history !== "private" ||
      idx.needsResync ||
      emulator.blockHeight < idx.lastBlockHeight
    )
      resetConfirmed(idx);
    idx.lastBlockHeight = emulator.blockHeight;
    while (idx.scanned < rows.length) {
      idx.unconfirmed.push(idx.scanned);
      idx.scanned += 1;
    }
    if (idx.unconfirmed.length === 0) return idx;
    const stillPending: number[] = [];
    const statuses = await Promise.all(
      idx.unconfirmed.map((order) =>
        emulator.getTransactionStatus(rows[order]!.txHash),
      ),
    );
    for (let i = 0; i < idx.unconfirmed.length; i += 1) {
      const order = idx.unconfirmed[i]!;
      const status = statuses[i]!;
      if (status.status !== "confirmed") {
        stillPending.push(order);
        continue;
      }
      const { blockHeight, slot, confirmations } = status.confirmation;
      if (
        blockHeight === undefined ||
        slot === undefined ||
        confirmations === undefined
      )
        throw new Error(
          "emulator confirmation lacks actual inclusion coordinates",
        );
      const row = rows[order]!;
      const meta: ConfirmedMeta = {
        order,
        row,
        blockHeight,
        inclusionPoint: syntheticEmulatorPoint(blockHeight, slot),
      };
      if (idx.latest === undefined || blockHeight > idx.latest.blockHeight)
        idx.latest = meta;
      for (const unit of decodedOf(row).units) {
        let list = idx.byUnit.get(unit);
        if (list === undefined) {
          list = [];
          idx.byUnit.set(unit, list);
        }
        list.push(meta);
      }
    }
    idx.unconfirmed = stillPending;
    return idx;
  };
  const authority: FraudProofRawL1SnapshotAuthority = {
    authorityVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_AUTHORITY,
    capture: async (request) => {
      const emulator = recorded.emulator;
      if (emulator === undefined)
        throw new Error("no emulator transactions captured");
      const tip = syntheticEmulatorPoint(emulator.blockHeight, emulator.slot);
      const sourceId = "local-emulator-recorded-cardano";
      const idx = await syncConfirmed(emulator);
      const { latest } = idx;
      if (latest === undefined && options.emulator === undefined)
        throw new Error("no confirmed emulator transactions captured");
      const boundary = latest?.inclusionPoint ?? tip;
      const toRawTx = (meta: ConfirmedMeta): FraudProofRawL1Transaction => ({
        ...meta.row,
        inclusionPoint: meta.inclusionPoint,
        confirmationDepth: emulator.blockHeight - meta.blockHeight + 1,
      });
      const matched = new Map<number, ConfirmedMeta>();
      for (const unit of request.historyUnits) {
        const list = idx.byUnit.get(unit);
        if (list === undefined) continue;
        for (const meta of list) matched.set(meta.order, meta);
      }
      const transactions = [...matched.values()]
        .sort((a, b) => a.order - b.order)
        .map(toRawTx);
      // Ledger entries are removed when their spending transaction is included.
      // A remaining `spent` flag only reserves an input for a mempool transaction;
      // it must not make an authenticated chain snapshot report a rollback.
      const utxosByAddress = new Map<string, UTxO[]>();
      for (const entry of Object.values(emulator.ledger)) {
        const list = utxosByAddress.get(entry.utxo.address);
        if (list === undefined)
          utxosByAddress.set(entry.utxo.address, [entry.utxo]);
        else list.push(entry.utxo);
      }
      const output = (utxo: UTxO) => {
        const created = rowsByHash.get(utxo.txHash);
        if (created === undefined)
          return raw(
            `${utxo.txHash}#${utxo.outputIndex}`,
            utxoToCore(utxo).output(),
          );
        const recordedOutput = decodedOf(created).outputs[utxo.outputIndex];
        if (recordedOutput === undefined)
          throw new Error(
            `recorded transaction ${utxo.txHash} has no output ${utxo.outputIndex}`,
          );
        return { ...recordedOutput };
      };
      const snapshot = {
        schemaVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
        hubOraclePolicyId: request.hubOraclePolicyId,
        blueprintHash: request.blueprintHash,
        finalityPolicyDigest: request.finalityPolicyDigest,
        headerHash: request.headerHash,
        provenance: {
          trustClass: "authenticated_cardano_l1",
          sourceId,
          grade: "security",
          sourceMode: "local_chain_follower",
          boundaryPoint: boundary,
          tipPoint: tip,
        },
        cursor: {
          point: boundary,
          tip,
          confirmationDepth:
            latest === undefined
              ? 1
              : emulator.blockHeight - latest.blockHeight + 1,
          rollbackCursor: computeFraudProofRawL1RollbackCursor({
            ...request,
            sourceId,
            pointId: boundary.pointId,
          }),
        },
        // An out-ref scope serves only its out-refs, as the follower does.
        scopes: request.scopes.map((scope) => {
          const atAddress = utxosByAddress.get(scope.address) ?? [];
          const outRefSet =
            scope.outRefs === undefined ? undefined : new Set(scope.outRefs);
          return {
            ...scope,
            utxos: (outRefSet === undefined
              ? atAddress
              : atAddress.filter((utxo) =>
                  outRefSet.has(
                    `${utxo.txHash}#${utxo.outputIndex.toString()}`,
                  ),
                )
            ).map(output),
          };
        }),
        historyUnits: request.historyUnits,
        history: request.historyUnits.map((unit) => ({
          unit,
          fromGenesis: true,
          completeThroughPointId: boundary.pointId,
          transactionHashes: (idx.byUnit.get(unit) ?? [])
            .sort((a, b) => a.order - b.order)
            .map((meta) => meta.row.txHash),
        })),
        transactions,
      } satisfies FraudProofRawL1Snapshot;
      return {
        snapshot,
        pending: options.pending?.() ?? mempool!.pending(emulator),
      };
    },
  };
  return {
    authority,
    resetRecordedHistory,
    restore: () => {
      for (const [emulator, { historyDescriptor }] of captureIndices)
        if (historyDescriptor)
          Object.defineProperty(
            emulator,
            "transactionHistory",
            historyDescriptor,
          );
      captureIndices.clear();
      mempool?.restore();
      submissions.restore();
    },
    rows,
    signedCbors,
    acceptedTransactions,
  };
};
