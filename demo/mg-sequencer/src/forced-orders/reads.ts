/**
 * Reads of the forced-order projection at a point: each live order with its
 * row and its order output (and, on request, each order spent since), in
 * one transaction after checking the point is canonical in the follower
 * store. An `unreadable` order is never a live order; the admitted orders
 * report it as such.
 */
import {
  changedUtxosIn,
  decodeOutRef,
  type FactStore,
  liveUtxosIn,
  OUT_REF_BYTES,
  type OutRef,
  type Point,
  type PointRefusal,
  pointStatusIn,
  type StoredOutput,
} from "@al-ft/midgard-l1-follower";
import { lucidUtxo } from "@al-ft/midgard-l1-follower/events";
import type * as SDK from "@al-ft/midgard-sdk/users";
import type { UTxO } from "@lucid-evolution/lucid";

import type { ForcedOrderConfig } from "./config.js";
import { outRefLabel, readForcedOrder } from "./derive.js";
import { FORCED_ORDER_UNREADABLE, FORCED_ORDERS_TABLE } from "./schema.js";

export type ForcedOrderStatus = "resolved" | "carriage_pending" | "malformed";

/** One forced order at a point: live, or spent since (`spent`). */
export type ForcedOrderRow = Readonly<{
  outRef: OutRef;
  utxo: UTxO;
  /** Its order output is spent at the point. */
  spent: boolean;
  status: ForcedOrderStatus;
  /** The point before the order's block. */
  parent: Point;
  inclusionTime: bigint;
  referenceInputs: readonly OutRef[];
  mintRedeemer: Buffer | null;
  /** Datums of carriage outputs the order's block created, by outref label. */
  blockDatums: Readonly<Record<string, string | null>>;
  fieldPreimages: Buffer | null;
  detail: string | null;
}>;

export type ForcedOrdersRead =
  | Readonly<{
      kind: "ok";
      orders: readonly ForcedOrderRow[];
    }>
  | PointRefusal
  | Readonly<{ kind: "unhealthy"; detail: string }>;

const buf = (value: unknown): Buffer => Buffer.from(value as Uint8Array);
const num = (value: unknown): number => Number(value as number | string);

const decodeReferenceInputs = (bytes: Buffer): OutRef[] => {
  if (bytes.length % OUT_REF_BYTES !== 0)
    throw new Error("stored reference inputs are not whole outrefs");
  const out: OutRef[] = [];
  for (let at = 0; at < bytes.length; at += OUT_REF_BYTES)
    out.push(decodeOutRef(bytes.subarray(at, at + OUT_REF_BYTES)));
  return out;
};

const STATUSES = new Set<string>(["resolved", "carriage_pending", "malformed"]);

/**
 * Every live forced order at `at`, unreadable ones aside; with `spent`, the
 * retained orders spent since too, from their retained outputs.
 */
export const forcedOrdersAt = (
  store: FactStore,
  at: Point,
  spent = false,
): Promise<ForcedOrdersRead> =>
  store.transaction("read", async (tx): Promise<ForcedOrdersRead> => {
    const status = await pointStatusIn(tx, store.dialect, at);
    if (status.kind !== "canonical") return status;
    const rows = await tx.query(
      `SELECT order_tx_hash, order_output_index, parent_slot, parent_hash, inclusion_time, status,
         reference_inputs, mint_redeemer, block_datums, field_preimages, detail, spent_slot
       FROM ${FORCED_ORDERS_TABLE}
       WHERE order_slot <= ?${spent ? "" : " AND (spent_slot IS NULL OR spent_slot > ?)"}
         AND status <> ?
       ORDER BY order_slot, order_tx_hash, order_output_index`,
      spent
        ? [at.slot, FORCED_ORDER_UNREADABLE]
        : [at.slot, at.slot, FORCED_ORDER_UNREADABLE],
    );
    const outRefs = rows.map((row) => ({
      txHash: buf(row.order_tx_hash),
      index: num(row.order_output_index),
    }));
    const outputs = new Map<string, StoredOutput>();
    if (outRefs.length > 0) {
      const filter = { by: "outref", outRefs } as const;
      const read = spent
        ? await changedUtxosIn(tx, store.dialect, filter, null)
        : await liveUtxosIn(tx, store.dialect, filter, at);
      if (read.kind !== "ok") return read;
      for (const utxo of read.utxos)
        outputs.set(outRefLabel(utxo.outRef), utxo);
    }
    const orders: ForcedOrderRow[] = [];
    for (const [index, row] of rows.entries()) {
      const outRef = outRefs[index]!;
      const output = outputs.get(outRefLabel(outRef));
      const rowStatus = String(row.status);
      const spentAt = row.spent_slot != null && num(row.spent_slot) <= at.slot;
      // A spent order whose output the prune passed is no longer known.
      if (output === undefined && spentAt) continue;
      if (output === undefined || !STATUSES.has(rowStatus))
        return {
          kind: "unhealthy",
          detail: `forced order ${outRefLabel(outRef)} has ${output === undefined ? "no live output" : `status ${rowStatus}`}`,
        };
      orders.push({
        outRef,
        utxo: lucidUtxo(outRef, output.output),
        spent: spentAt,
        status: rowStatus as ForcedOrderStatus,
        parent: { slot: num(row.parent_slot), hash: buf(row.parent_hash) },
        inclusionTime: BigInt(row.inclusion_time as number | string),
        referenceInputs: decodeReferenceInputs(buf(row.reference_inputs)),
        mintRedeemer: row.mint_redeemer == null ? null : buf(row.mint_redeemer),
        blockDatums: JSON.parse(String(row.block_datums)) as Record<
          string,
          string | null
        >,
        fieldPreimages:
          row.field_preimages == null ? null : buf(row.field_preimages),
        detail: row.detail == null ? null : (row.detail as string),
      });
    }
    return { kind: "ok", orders };
  });

/**
 * One forced order the projection admitted at or before a point, live or
 * spent since: its inclusion time and what its order output reads as
 * (`readForcedOrder`): an order with its id and raw datum, or an unreadable
 * one with its id and why. Null when that output cannot be read or
 * authenticated there, which a reader treats as not yet known, never as
 * absent.
 */
export type AdmittedForcedOrder = Readonly<{
  outRef: OutRef;
  inclusionTime: bigint;
  read:
    | Readonly<{
        kind: "order";
        idCbor: Buffer;
        datum: Buffer;
        order: SDK.TxOrderUTxOV1;
      }>
    | Readonly<{ kind: "unreadable"; idCbor: Buffer; detail: string }>
    | null;
}>;

const admittedRead = (
  output: StoredOutput | undefined,
  outRef: OutRef,
  policyId: string,
): AdmittedForcedOrder["read"] => {
  const reading =
    output === undefined
      ? null
      : readForcedOrder(lucidUtxo(outRef, output.output), policyId);
  if (reading === null) return null;
  if (reading.kind === "unreadable")
    return {
      kind: "unreadable",
      idCbor: reading.idCbor,
      detail: reading.detail,
    };
  const datum = reading.order.utxo.datum;
  return datum == null
    ? null
    : {
        kind: "order",
        idCbor: Buffer.from(reading.order.idCbor),
        datum: Buffer.from(datum, "hex"),
        order: reading.order,
      };
};

export type AdmittedForcedOrdersRead =
  | Readonly<{ kind: "ok"; orders: readonly AdmittedForcedOrder[] }>
  | PointRefusal;

/**
 * Every forced order admitted at or before `at`, whatever its resolution
 * status and whether or not it is spent since, from the projection's rows
 * and the retained order outputs, in one transaction after checking the
 * point is canonical. A row the follower rewound is gone; a spent row stays
 * until the prune passes it.
 */
export const forcedOrdersAdmittedAt = (
  store: FactStore,
  config: ForcedOrderConfig,
  at: Point,
): Promise<AdmittedForcedOrdersRead> =>
  store.transaction("read", async (tx): Promise<AdmittedForcedOrdersRead> => {
    const status = await pointStatusIn(tx, store.dialect, at);
    if (status.kind !== "canonical") return status;
    const rows = await tx.query(
      `SELECT order_tx_hash, order_output_index, inclusion_time
       FROM ${FORCED_ORDERS_TABLE}
       WHERE order_slot <= ?
       ORDER BY order_slot, order_tx_hash, order_output_index`,
      [at.slot],
    );
    const outRefs = rows.map((row) => ({
      txHash: buf(row.order_tx_hash),
      index: num(row.order_output_index),
    }));
    const outputs = new Map<string, StoredOutput>();
    if (outRefs.length > 0) {
      const read = await changedUtxosIn(
        tx,
        store.dialect,
        { by: "outref", outRefs },
        null,
      );
      if (read.kind !== "ok") return read;
      for (const utxo of read.utxos)
        outputs.set(outRefLabel(utxo.outRef), utxo);
    }
    return {
      kind: "ok",
      orders: rows.map((row, index) => {
        const outRef = outRefs[index]!;
        return {
          outRef,
          inclusionTime: BigInt(row.inclusion_time as number | string),
          read: admittedRead(
            outputs.get(outRefLabel(outRef)),
            outRef,
            config.policyId,
          ),
        };
      }),
    };
  });
