import {
  ledgerEd25519SignatureReady,
  ledgerSignatureVerifierUnavailable,
  type LedgerSignatureVerifierUnavailableError,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { Database } from "../services/database.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import { byteaArray } from "./utils/statement-size.js";
import {
  Columns,
  type Entry,
  Status,
  tableName,
  Validity,
} from "./withdrawals.insert-entries.js";

type PendingOrder = {
  readonly id: Buffer;
  /** The L1 output holding the order, which fixes the order's content. */
  readonly l1OutRef: string;
};

/** Undecided or valid withdrawal orders by the L2 outref (hex) they name. */
export type PendingWithdrawalOrders = ReadonlyMap<
  string,
  readonly PendingOrder[]
>;

/**
 * What each pending order would do to the output it was last judged against,
 * so that an order is read and judged once however often its output is spent
 * or listed. The output's bytes are kept because an L1 rollback can put
 * another output at a deposit's outref.
 */
const verdicts = new Map<
  string,
  { readonly output: Buffer; readonly reserves: boolean }
>();

/** An l2_outref that does not decode names no output and is not listed. */
export const retrievePendingWithdrawalOrders: Effect.Effect<
  PendingWithdrawalOrders,
  DatabaseError,
  Database
> = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql<
    Pick<
      Entry,
      | Columns.ID
      | Columns.WITHDRAWAL_L1_TX_HASH
      | Columns.WITHDRAWAL_L1_OUTPUT_INDEX
    > & { readonly [Columns.L2_LEDGER_OUTREF]: Buffer }
  >`SELECT ${sql(Columns.ID)}, ${sql(Columns.WITHDRAWAL_L1_TX_HASH)},
      ${sql(Columns.WITHDRAWAL_L1_OUTPUT_INDEX)}, ${sql(Columns.L2_LEDGER_OUTREF)}
    FROM ${sql(tableName)}
    WHERE ${sql(Columns.L2_LEDGER_OUTREF_STATE)} = 'decoded'
      AND ${sql(Columns.STATUS)} IN (${Status.Awaiting}, ${Status.Projected})
      AND (${sql(Columns.VALIDITY)} IS NULL
        OR ${sql(Columns.VALIDITY)} = ${Validity.WithdrawalIsValid})`;
  const orders = new Map<string, PendingOrder[]>();
  const pending = new Set<string>();
  for (const row of rows) {
    const outRefHex = row[Columns.L2_LEDGER_OUTREF].toString("hex");
    const l1OutRef = `${row[Columns.WITHDRAWAL_L1_TX_HASH].toString("hex")}#${row[Columns.WITHDRAWAL_L1_OUTPUT_INDEX].toString()}`;
    const order = { id: row[Columns.ID], l1OutRef };
    const named = orders.get(outRefHex);
    if (named === undefined) orders.set(outRefHex, [order]);
    else named.push(order);
    pending.add(l1OutRef);
  }
  for (const l1OutRef of verdicts.keys())
    if (!pending.has(l1OutRef)) verdicts.delete(l1OutRef);
  return orders;
}).pipe(
  Effect.withLogSpan(`retrievePendingWithdrawalOrders ${tableName}`),
  sqlErrorToDatabaseError(tableName, "Failed to retrieve pending withdrawals"),
);

/**
 * The outrefs among `outputs` (hex outref to output bytes) that a pending
 * order would really take. Anyone can name anyone's output in an L1 order, so
 * naming one is not enough to stop its owner from spending it.
 */
export const reservedOutRefs = (
  orders: PendingWithdrawalOrders,
  outputs: Iterable<readonly [string, Buffer]>,
): Effect.Effect<
  ReadonlySet<string>,
  DatabaseError | LedgerSignatureVerifierUnavailableError,
  Database
> =>
  Effect.gen(function* () {
    const reserved = new Set<string>();
    if (orders.size === 0) return reserved;
    const unjudged = new Map<
      string,
      PendingOrder & { readonly outRefHex: string; readonly output: Buffer }
    >();
    for (const [outRefHex, output] of outputs)
      for (const order of orders.get(outRefHex) ?? []) {
        const verdict = verdicts.get(order.l1OutRef);
        if (verdict === undefined || !verdict.output.equals(output))
          unjudged.set(order.id.toString("hex"), {
            ...order,
            outRefHex,
            output,
          });
        else if (verdict.reserves) reserved.add(outRefHex);
      }
    if (unjudged.size === 0) return reserved;
    yield* Effect.tryPromise({
      try: () => ledgerEd25519SignatureReady(),
      catch: ledgerSignatureVerifierUnavailable,
    });
    const sql = yield* SqlClient.SqlClient;
    const rows = yield* sql<
      Pick<
        Entry,
        | Columns.ID
        | Columns.L2_OWNER
        | Columns.L2_VALUE
        | Columns.RAW_EVENT_INFO
      >
    >`SELECT ${sql(Columns.ID)}, ${sql(Columns.L2_OWNER)},
        ${sql(Columns.L2_VALUE)}, ${sql(Columns.RAW_EVENT_INFO)}
      FROM ${sql(tableName)}
      WHERE ${sql(Columns.ID)} = ANY(${byteaArray([...unjudged.values()].map(({ id }) => id))}::bytea[])`.pipe(
      sqlErrorToDatabaseError(tableName, "Failed to read pending withdrawals"),
    );
    for (const row of rows) {
      const { l1OutRef, outRefHex, output } = unjudged.get(
        row[Columns.ID].toString("hex"),
      )!;
      const reserves = yield* Effect.try({
        try: () =>
          SDK.withdrawalReservesOutput({
            l2Owner: row[Columns.L2_OWNER].toString("hex"),
            l2ValueCbor: row[Columns.L2_VALUE].toString("hex"),
            eventInfoCbor: row[Columns.RAW_EVENT_INFO].toString("hex"),
            ledgerOutRef: Buffer.from(outRefHex, "hex"),
            ledgerOutput: output,
          }),
        catch: ledgerSignatureVerifierUnavailable,
      });
      verdicts.set(l1OutRef, { output, reserves });
      if (reserves) reserved.add(outRefHex);
    }
    return reserved;
  });
