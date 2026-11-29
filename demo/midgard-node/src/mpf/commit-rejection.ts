/**
 * Commit-stage rejection codes and the resolution of per-transaction deltas for commit.
 */

import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/users";
import { SqlClient } from "@effect/sql";
import { Effect, Metric, Option } from "effect";

import * as DepositsDB from "../database/deposits.js";
import * as MempoolLedgerDB from "../database/mempoolLedger.js";
import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import * as TxRejectionsDB from "../database/txRejections.js";
import {
  DatabaseError,
  sqlErrorToDatabaseError,
} from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import {
  byteaArray,
  insertableParts,
} from "../database/utils/statement-size.js";
import * as Tx from "../database/utils/tx.js";
import { Database } from "../services/index.js";
import { findSpentAndProducedUTxOs } from "../utils.js";

export const COMMIT_REJECT_CODE_DECODE_FAILED = "E_COMMIT_CBOR_DESERIALIZATION";

export const COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT =
  "E_COMMIT_WITHDRAWN_REFERENCE_INPUT";

export const COMMIT_REJECT_CODE_SAME_BLOCK_DEPOSIT_INPUT =
  "E_COMMIT_SAME_BLOCK_DEPOSIT_INPUT";

export const COMMIT_REJECT_CODE_FORCED_TRANSACTION_INPUT =
  "E_COMMIT_FORCED_TRANSACTION_INPUT";

export const COMMIT_REJECT_CODE_SPENDS_REJECTED_OUTPUT =
  "E_COMMIT_SPENDS_REJECTED_OUTPUT";

/** A commit stage could not process this normal transaction. */
export const COMMIT_REJECT_CODE_TRACE_UNAVAILABLE =
  "E_COMMIT_TRACE_UNAVAILABLE";

/** Alone in a block, the transaction's DA payload exceeds the submit frame. */
export const COMMIT_REJECT_CODE_DA_OVERSIZE = "E_COMMIT_DA_OVERSIZE";

export type ResolvedTxDeltaForCommit =
  | {
      readonly _tag: "Decoded";
      readonly spent: readonly Buffer[];
      readonly produced: readonly Ledger.MinimalEntry[];
    }
  | {
      readonly _tag: "Rejected";
      readonly rejection: TxRejectionsDB.EntryNoTimestamp;
    };

export const commitTxDeltaCacheHitCounter = Metric.counter(
  "commit_tx_delta_cache_hit_total",
  {
    description:
      "Commit candidates resolved from the best-effort mempool tx-delta cache",
    bigint: true,
    incremental: true,
  },
);

export const commitTxDeltaFallbackDecodedCounter = Metric.counter(
  "commit_tx_delta_fallback_decoded_total",
  {
    description:
      "Commit candidates successfully decoded from canonical CBOR after a tx-delta cache miss",
    bigint: true,
    incremental: true,
  },
);

export const resolveTxDeltaForCommit = (
  entry: Tx.EntryWithTimeStamp,
  existingDelta: MempoolTxDeltasDB.TxDelta | undefined,
): Effect.Effect<ResolvedTxDeltaForCommit, never> =>
  Effect.gen(function* () {
    if (existingDelta !== undefined) {
      return {
        _tag: "Decoded",
        spent: existingDelta.spent.map((outRef) => Buffer.from(outRef)),
        produced: existingDelta.produced.map((deltaEntry) => ({
          [Ledger.Columns.OUTREF]: Buffer.from(
            deltaEntry[Ledger.Columns.OUTREF],
          ),
          [Ledger.Columns.OUTPUT]: Buffer.from(
            deltaEntry[Ledger.Columns.OUTPUT],
          ),
        })),
      };
    }

    const txId = entry[Tx.Columns.TX_ID];
    const txCbor = entry[Tx.Columns.TX];
    const decoded = yield* findSpentAndProducedUTxOs(txCbor, txId).pipe(
      Effect.either,
    );
    if (decoded._tag === "Left") {
      return {
        _tag: "Rejected",
        rejection: {
          [TxRejectionsDB.Columns.TX_ID]: Buffer.from(txId),
          [TxRejectionsDB.Columns.REJECT_CODE]:
            COMMIT_REJECT_CODE_DECODE_FAILED,
          [TxRejectionsDB.Columns.REJECT_DETAIL]: decoded.left.message,
        },
      };
    }

    return {
      _tag: "Decoded",
      spent: decoded.right.spent,
      produced: decoded.right.produced,
    };
  });

/** The admitted ledger effects of a pending transaction. */
export type CommitStageTxEffects = {
  readonly txId: Buffer;
  readonly spent: readonly Buffer[];
  readonly produced: readonly Ledger.MinimalEntry[];
};

/**
 * Resolves outrefs (hex) against the block post-state: each maps to its
 * output when it is still unspent after the block, to `null` when the block
 * consumes it, and is absent when the block's ledger never holds it.
 */
export type CommitStageInputPostState = (
  outRefHexes: readonly string[],
) => Effect.Effect<ReadonlyMap<string, Buffer | null>, DatabaseError>;

/**
 * The block post-state over its base ledger, read by key (`readBase`), and
 * the outputs it inserts. Every input of a commit-stage rejection closure
 * resolves here.
 */
export const commitStageInputPostState =
  ({
    readBase,
    insertedOutputs,
    spentOutRefHexes,
  }: {
    readonly readBase: (
      outRefHexes: readonly string[],
    ) => Effect.Effect<ReadonlyMap<string, Buffer>, DatabaseError>;
    readonly insertedOutputs: ReadonlyMap<string, Buffer>;
    readonly spentOutRefHexes: ReadonlySet<string>;
  }): CommitStageInputPostState =>
  (outRefHexes) =>
    Effect.gen(function* () {
      const resolved = new Map<string, Buffer | null>();
      const fromBase: string[] = [];
      for (const outRefHex of outRefHexes) {
        const inserted = insertedOutputs.get(outRefHex);
        if (spentOutRefHexes.has(outRefHex)) resolved.set(outRefHex, null);
        else if (inserted !== undefined) resolved.set(outRefHex, inserted);
        else fromBase.push(outRefHex);
      }
      if (fromBase.length > 0)
        for (const [outRefHex, output] of yield* readBase(fromBase))
          resolved.set(outRefHex, output);
      return resolved;
    });

const hex = (value: Buffer) => value.toString("hex");

const ledgerRow = (
  outRef: Buffer,
  output: Buffer,
): Effect.Effect<MempoolLedgerDB.EntryNoTimeStamp, DatabaseError> =>
  Effect.try({
    try: () => ({
      [MempoolLedgerDB.Columns.TX_ID]: Buffer.from(
        decodeMidgardSpendInputItem(outRef).txId,
      ),
      [MempoolLedgerDB.Columns.OUTREF]: Buffer.from(outRef),
      [MempoolLedgerDB.Columns.OUTPUT]: Buffer.from(output),
      [MempoolLedgerDB.Columns.ADDRESS]: encodeMidgardAddressText(
        decodeMidgardTxOutput(output).address,
      ),
      [MempoolLedgerDB.Columns.SOURCE_EVENT_ID]: null,
    }),
    catch: (cause) =>
      new DatabaseError({
        table: MempoolLedgerDB.tableName,
        message: "A restored ledger output is not canonical",
        cause: { outRef: hex(outRef), cause },
      }),
  });

/** A deposit output is restored as the deposit's own row, so a deposit
 * projected past the committed tip stays accounted to that deposit. A deposit's
 * ledger outref is its event id. The caller unconsumes the deposit. */
const withDepositOrigin = (row: MempoolLedgerDB.EntryNoTimeStamp) =>
  Effect.gen(function* () {
    const outRef = decodeMidgardSpendInputItem(
      row[MempoolLedgerDB.Columns.OUTREF],
    );
    const deposit = yield* DepositsDB.retrieveByEventId(
      Buffer.from(
        aikenSerialisedPlutusDataCbor(
          SDK.outputReferenceToPlutusDataCbor({
            txHash: Buffer.from(outRef.txId).toString("hex"),
            outputIndex: outRef.outputIndex,
          }),
        ),
        "hex",
      ),
    );
    if (Option.isNone(deposit)) return row;
    const entry = yield* DepositsDB.toMempoolLedgerEntry(deposit.value);
    if (
      !entry[Ledger.Columns.OUTREF].equals(
        row[MempoolLedgerDB.Columns.OUTREF],
      ) ||
      !entry[Ledger.Columns.OUTPUT].equals(row[MempoolLedgerDB.Columns.OUTPUT])
    )
      return row;
    return {
      [MempoolLedgerDB.Columns.TX_ID]: entry[Ledger.Columns.TX_ID],
      [MempoolLedgerDB.Columns.OUTREF]: entry[Ledger.Columns.OUTREF],
      [MempoolLedgerDB.Columns.OUTPUT]: entry[Ledger.Columns.OUTPUT],
      [MempoolLedgerDB.Columns.ADDRESS]: entry[Ledger.Columns.ADDRESS],
      [MempoolLedgerDB.Columns.SOURCE_EVENT_ID]: entry.source_event_id,
    };
  });

/**
 * Reverts the admitted `mempool_ledger` effects of the transactions a
 * commit-stage rejection closed over, inside the caller's transaction:
 * `reverted` is the rejection closure, `remaining` every other pending
 * transaction. Their outputs are deleted, and each input they spent from
 * outside the closure comes back when the block leaves it unspent, or when a
 * remaining transaction produced it. Returns the hex outrefs of the
 * `mempool_ledger` rows it deleted or inserted.
 */
export const revertCommitStageRejectedLedgerEffects = ({
  reverted,
  remaining,
  resolveInputPostState,
}: {
  readonly reverted: readonly CommitStageTxEffects[];
  readonly remaining: readonly CommitStageTxEffects[];
  readonly resolveInputPostState: CommitStageInputPostState;
}): Effect.Effect<readonly string[], DatabaseError, Database> =>
  Effect.gen(function* () {
    if (reverted.length === 0) return [];
    const sql = yield* SqlClient.SqlClient;
    const producerByOutRef = new Map(
      reverted.flatMap((tx) =>
        tx.produced.map(
          (entry) => [hex(entry[Ledger.Columns.OUTREF]), tx.txId] as const,
        ),
      ),
    );
    const spentByReverted = new Set(
      reverted.flatMap(({ spent }) => spent.map(hex)),
    );

    const produced = [...producerByOutRef.keys()].map((key) =>
      Buffer.from(key, "hex"),
    );
    const deleted =
      produced.length === 0
        ? []
        : yield* sql<{ readonly outref: Buffer }>`DELETE FROM ${sql(
            MempoolLedgerDB.tableName,
          )}
          WHERE ${sql(MempoolLedgerDB.Columns.OUTREF)} = ANY(${byteaArray(sql, produced)}::bytea[])
          RETURNING ${sql(MempoolLedgerDB.Columns.OUTREF)}`;

    const spentByRemaining = new Set(
      remaining.flatMap(({ spent }) => spent.map(hex)),
    );
    const producedByRemaining = new Map(
      remaining.flatMap(({ produced }) =>
        produced.map(
          (entry) =>
            [
              hex(entry[Ledger.Columns.OUTREF]),
              entry[Ledger.Columns.OUTPUT],
            ] as const,
        ),
      ),
    );
    const restorable = [...spentByReverted].filter(
      (key) => !producerByOutRef.has(key) && !spentByRemaining.has(key),
    );
    const postStates =
      restorable.length === 0
        ? new Map<string, Buffer | null>()
        : yield* resolveInputPostState(restorable);
    const restored: MempoolLedgerDB.EntryNoTimeStamp[] = [];
    for (const key of restorable) {
      const postState = postStates.get(key);
      const output =
        postState === undefined ? producedByRemaining.get(key) : postState;
      if (output === undefined || output === null) continue;
      restored.push(
        yield* withDepositOrigin(
          yield* ledgerRow(Buffer.from(key, "hex"), output),
        ),
      );
    }
    const inserted: { readonly outref: Buffer }[] = [];
    for (const part of insertableParts(restored))
      inserted.push(
        ...(yield* sql<{ readonly outref: Buffer }>`INSERT INTO ${sql(
          MempoolLedgerDB.tableName,
        )} ${sql.insert(part)}
          ON CONFLICT (${sql(MempoolLedgerDB.Columns.OUTREF)}) DO NOTHING
          RETURNING ${sql(MempoolLedgerDB.Columns.OUTREF)}`),
      );
    // Admission marked a spent deposit consumed; its output is back.
    yield* DepositsDB.unconsumeByEventIds(
      restored.flatMap((row) => {
        const eventId = row[MempoolLedgerDB.Columns.SOURCE_EVENT_ID];
        return eventId === null ? [] : [eventId];
      }),
    );

    return [...deleted, ...inserted].map((row) => hex(row.outref));
  }).pipe(
    sqlErrorToDatabaseError(
      MempoolLedgerDB.tableName,
      "Failed to revert commit-stage rejected ledger effects",
    ),
  );
