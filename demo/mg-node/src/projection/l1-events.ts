import {
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import type { FactStore } from "@al-ft/midgard-l1-follower";
import {
  BRIDGED_POLICIES_TABLE,
  eventKeyOfId,
  EVENTS_TABLE,
  RETIREMENTS_TABLE,
} from "@al-ft/midgard-l1-follower/events";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { deriveCanonicalOriginalDepositTransitionEffect } from "@al-ft/midgard-validation/transition-effect";
import { Data, type Network } from "@lucid-evolution/lucid";

import { toBuffer } from "./types.js";

export type FollowerDepositRecord = Readonly<{
  eventIdHex: string;
  eventInfoHex: string;
  inclusionTimeMs: number;
  cardanoTxHashHex: string;
  ledgerTxIdHex: string;
  ledgerOutputHex: string;
  ledgerAddress: string;
  retiredReason: "absorbed" | "settled" | "refunded" | null;
}>;

export type FollowerWithdrawalRecord = Readonly<{
  eventIdHex: string;
  inclusionTimeMs: number;
  cardanoTxHashHex: string;
  retiredReason: "settled" | "refunded" | null;
}>;

export type EventLookupQuery = Readonly<{
  eventId?: Buffer;
  cardanoTxHash?: Buffer;
}>;
export type DepositLookupQuery = EventLookupQuery;
export type WithdrawalLookupQuery = EventLookupQuery;

export type DepositLookupResult =
  | Readonly<{ kind: "found"; deposit: FollowerDepositRecord }>
  | Readonly<{ kind: "not_found"; message: string }>
  | Readonly<{ kind: "conflict"; message: string }>;

export type WithdrawalLookupResult =
  | Readonly<{ kind: "found"; withdrawal: FollowerWithdrawalRecord }>
  | Readonly<{ kind: "not_found"; message: string }>
  | Readonly<{ kind: "conflict"; message: string }>;

/**
 * Keyless L1 user-event facts consumed by `mg-node` for spendable-UTxO
 * pending-withdrawal filtering, `GET /deposit-status`, and `GET /withdrawal-status`.
 */
export type L1EventsReader = Readonly<{
  /** Canonical 38-byte ledger outref hexes named by unretired L1 withdrawal orders. */
  pendingWithdrawalOutRefs(): Promise<ReadonlySet<string>>;
  /** Resolves one L1 deposit by `eventId` and/or `cardanoTxHash`. */
  lookupDeposit(query: DepositLookupQuery): Promise<DepositLookupResult>;
  /** Resolves one L1 withdrawal by `eventId` and/or `cardanoTxHash`. */
  lookupWithdrawal(
    query: WithdrawalLookupQuery,
  ): Promise<WithdrawalLookupResult>;
  /** Maps derived L2 bridged policy IDs (56-char lowercase hex) back to their L1 policy IDs. */
  bridgedPolicies(
    l2PolicyIds: readonly string[],
  ): Promise<Readonly<Record<string, string>>>;
}>;

const NONE_CBOR = "d87a80";
const CONSTR_0_OPEN = "d8799f";

const normalised = (cbor: string, path: readonly number[]): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    plutusConstrFieldCbor(cbor, path),
  );

const optionalFieldCbor = (cbor: string): Buffer | null => {
  if (cbor === NONE_CBOR) return null;
  if (!cbor.startsWith(CONSTR_0_OPEN)) {
    throw new Error("optional field is neither Some nor None");
  }
  const value = plutusConstrFieldCbor(cbor, [0]);
  if (cbor !== `${CONSTR_0_OPEN}${value}ff`) {
    throw new Error("optional field carries more than one value");
  }
  return Buffer.from(value, "hex");
};

const decodeDepositRow = (
  row: Record<string, unknown>,
  network: Network,
): FollowerDepositRecord => {
  const eventIdBuf = toBuffer(row.event_id);
  const eventIdHex = eventIdBuf.toString("hex");
  const payloadCbor = toBuffer(row.payload_cbor).toString("hex");
  const originalAssetsCbor = toBuffer(row.original_assets_cbor).toString("hex");
  const cardanoTxHashHex = toBuffer(row.admission_tx_hash).toString("hex");
  const inclusionTimeMs = Number(
    row.inclusion_time as string | number | bigint,
  );
  const infoCbor = normalised(payloadCbor, [0, 1]);
  const [addressCbor, networkIdCbor, datumCbor] = [0, 1, 2].map((field) =>
    plutusConstrFieldCbor(infoCbor, [field]),
  ) as [string, string, string];
  const l2NetworkId = Data.from<Data>(networkIdCbor);
  if (typeof l2NetworkId !== "bigint") {
    throw new Error("deposit network id is not an integer");
  }
  const effect = deriveCanonicalOriginalDepositTransitionEffect({
    configuredNetwork: network,
    eventId: Data.from(eventIdHex, SDK.OutputReference),
    l2NetworkId,
    l2Address: Data.from(addressCbor, SDK.AddressData),
    l2DatumCbor: optionalFieldCbor(datumCbor),
    originalAssets: SDKUsers.valueToAssets(
      Data.from(originalAssetsCbor, SDK.Value),
    ),
  });
  const operation = effect.operations[0];
  if (operation === undefined || operation.type !== "insert") {
    throw new Error("canonical deposit projection did not produce an insert");
  }
  const output = Buffer.from(operation.outputCbor);
  const retiredReason =
    row.reason === "absorbed" ||
    row.reason === "settled" ||
    row.reason === "refunded"
      ? row.reason
      : null;
  return {
    eventIdHex,
    eventInfoHex: infoCbor,
    inclusionTimeMs,
    cardanoTxHashHex,
    ledgerTxIdHex: computeHash32(eventIdBuf).toString("hex"),
    ledgerOutputHex: output.toString("hex"),
    ledgerAddress: encodeMidgardAddressText(
      decodeMidgardTxOutput(output).address,
    ),
    retiredReason,
  };
};

const decodeWithdrawalOutRefHex = (payloadCborHex: string): string | null => {
  try {
    const infoCbor = plutusConstrFieldCbor(payloadCborHex, [0, 1]);
    const { body } = Data.from(infoCbor, SDK.WithdrawalInfo);
    return encodeMidgardSpendInputItem({
      txId: Buffer.from(body.l2_outref.transactionId, "hex"),
      outputIndex: Number(body.l2_outref.outputIndex),
    }).toString("hex");
  } catch {
    return null;
  }
};

const lookupEventRow = async (
  store: Pick<FactStore, "transaction">,
  kind: "deposit" | "withdrawal",
  selectCols: string,
  query: EventLookupQuery,
): Promise<
  | Readonly<{ kind: "found"; row: Record<string, unknown> }>
  | Readonly<{ kind: "not_found"; message: string }>
  | Readonly<{ kind: "conflict"; message: string }>
> => {
  const label = kind === "deposit" ? "Deposit" : "Withdrawal";
  const plural = kind === "deposit" ? "deposits" : "withdrawals";
  if (query.eventId !== undefined) {
    const key = eventKeyOfId(query.eventId);
    const rows = await store.transaction("read", (tx) =>
      tx.query(
        `SELECT ${selectCols}
          FROM ${EVENTS_TABLE} e
          LEFT JOIN ${RETIREMENTS_TABLE} r
            ON r.kind = e.kind AND r.event_key = e.event_key
          WHERE e.kind = ? AND e.event_key = ?`,
        [kind, key],
      ),
    );
    const row = rows[0];
    if (row === undefined || !toBuffer(row.event_id).equals(query.eventId)) {
      return {
        kind: "not_found",
        message: `${label} not found for eventId ${query.eventId.toString("hex")}`,
      };
    }
    if (
      query.cardanoTxHash !== undefined &&
      !toBuffer(row.admission_tx_hash).equals(query.cardanoTxHash)
    ) {
      return {
        kind: "conflict",
        message: `Provided eventId and cardanoTxHash do not refer to the same ${kind}.`,
      };
    }
    return { kind: "found", row };
  }
  if (query.cardanoTxHash === undefined) {
    return { kind: "not_found", message: `${label} not found` };
  }
  const cardanoTxHash = query.cardanoTxHash;
  const rows = await store.transaction("read", (tx) =>
    tx.query(
      `SELECT ${selectCols}
        FROM ${EVENTS_TABLE} e
        LEFT JOIN ${RETIREMENTS_TABLE} r
          ON r.kind = e.kind AND r.event_key = e.event_key
        WHERE e.kind = ? AND e.admission_tx_hash = ?
        ORDER BY e.admission_output_index ASC`,
      [kind, cardanoTxHash],
    ),
  );
  if (rows.length === 0) {
    return {
      kind: "not_found",
      message: `${label} not found for cardanoTxHash ${cardanoTxHash.toString("hex")}`,
    };
  }
  if (rows.length > 1) {
    return {
      kind: "conflict",
      message: `Multiple ${plural} found for the provided cardanoTxHash; query by eventId to disambiguate.`,
    };
  }
  return { kind: "found", row: rows[0]! };
};

/**
 * Reads live pending withdrawals and deposit records directly from
 * `mg-node`'s own `@al-ft/midgard-l1-follower` event tables (`node_l1_events`,
 * `node_l1_event_retirements`).
 */
export const createFollowerL1EventsReader = (
  input: Readonly<{
    store: Pick<FactStore, "transaction" | "cursor">;
    network: Network;
  }>,
): L1EventsReader => {
  const { store, network } = input;
  let cachedWithdrawals:
    | Readonly<{ key: string; outRefs: ReadonlySet<string> }>
    | undefined;

  return Object.freeze({
    pendingWithdrawalOutRefs: async (): Promise<ReadonlySet<string>> => {
      const cursor = await store.cursor();
      const key =
        cursor === null
          ? "empty"
          : `${cursor.generation.toString()}:${cursor.point.slot.toString()}:${cursor.point.hash.toString("hex")}`;
      if (cachedWithdrawals !== undefined && cachedWithdrawals.key === key) {
        return cachedWithdrawals.outRefs;
      }
      const rows = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT payload_cbor FROM ${EVENTS_TABLE}
            WHERE kind = 'withdrawal' AND retired_slot IS NULL`,
          [],
        ),
      );
      const outRefs = new Set<string>();
      for (const row of rows) {
        const outRefHex = decodeWithdrawalOutRefHex(
          toBuffer(row.payload_cbor).toString("hex"),
        );
        if (outRefHex !== null) outRefs.add(outRefHex);
      }
      cachedWithdrawals = { key, outRefs };
      return outRefs;
    },

    lookupDeposit: async (
      query: DepositLookupQuery,
    ): Promise<DepositLookupResult> => {
      const found = await lookupEventRow(
        store,
        "deposit",
        "e.event_id, e.inclusion_time, e.payload_cbor, e.original_assets_cbor, e.admission_tx_hash, r.reason",
        query,
      );
      return found.kind === "found"
        ? { kind: "found", deposit: decodeDepositRow(found.row, network) }
        : found;
    },

    lookupWithdrawal: async (
      query: WithdrawalLookupQuery,
    ): Promise<WithdrawalLookupResult> => {
      const found = await lookupEventRow(
        store,
        "withdrawal",
        "e.event_id, e.inclusion_time, e.admission_tx_hash, r.reason",
        query,
      );
      if (found.kind !== "found") return found;
      const row = found.row;
      return {
        kind: "found",
        withdrawal: {
          eventIdHex: toBuffer(row.event_id).toString("hex"),
          inclusionTimeMs: Number(
            row.inclusion_time as string | number | bigint,
          ),
          cardanoTxHashHex: toBuffer(row.admission_tx_hash).toString("hex"),
          retiredReason:
            row.reason === "settled" || row.reason === "refunded"
              ? row.reason
              : null,
        },
      };
    },

    bridgedPolicies: async (
      l2PolicyIds: readonly string[],
    ): Promise<Readonly<Record<string, string>>> => {
      const unique = [...new Set(l2PolicyIds)];
      if (unique.length === 0) {
        return {};
      }
      const rows = await store.transaction("read", (tx) => {
        const placeholders = unique.map(() => "?").join(", ");
        return tx.query(
          `SELECT l2_policy_id, l1_policy_id FROM ${BRIDGED_POLICIES_TABLE} WHERE l2_policy_id IN (${placeholders}) ORDER BY l2_policy_id ASC`,
          unique,
        );
      });
      const policies: Record<string, string> = {};
      for (const row of rows) {
        policies[String(row.l2_policy_id)] = String(row.l1_policy_id);
      }
      return policies;
    },
  });
};

export const emptyL1EventsReader: L1EventsReader = Object.freeze({
  pendingWithdrawalOutRefs: async (): Promise<ReadonlySet<string>> =>
    new Set<string>(),
  lookupDeposit: async (): Promise<DepositLookupResult> => ({
    kind: "not_found",
    message: "Deposit not found",
  }),
  lookupWithdrawal: async (): Promise<WithdrawalLookupResult> => ({
    kind: "not_found",
    message: "Withdrawal not found",
  }),
  bridgedPolicies: async (): Promise<Readonly<Record<string, string>>> => ({}),
});
