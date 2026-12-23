import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import {
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import type { FactStore, SqlRow } from "@al-ft/midgard-l1-follower";
import {
  BRIDGED_POLICIES_TABLE,
  eventKeyOfId,
  type EventKind,
  EVENTS_TABLE,
  RETIREMENTS_TABLE,
} from "@al-ft/midgard-l1-follower/events";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { deriveCanonicalOriginalDepositTransitionEffect } from "@al-ft/midgard-validation/transition-effect";
import { Data, type Network } from "@lucid-evolution/lucid";

import { decodeWithdrawalValidityFields } from "./event-proofs.js";
import { readForcedOrderTxHashes } from "./forced-txs.js";
import type { MgNodeProjectionReader } from "./reader.js";
import { type EventEntry, type EventsPage, toBuffer } from "./types.js";

/** What L1 says of an event. */
export type FollowedEvent = Readonly<{
  inclusionTimeMs: number;
  cardanoTxHashHex: string;
  retiredReason: "absorbed" | "settled" | "refunded" | null;
}>;

export type PendingEvent = EventEntry & FollowedEvent;

export type FollowerDepositRecord = FollowedEvent &
  Readonly<{
    eventIdHex: string;
    eventInfoHex: string;
    ledgerTxIdHex: string;
    ledgerOutputHex: string;
    ledgerAddress: string;
  }>;

export type FollowerWithdrawalRecord = FollowedEvent &
  Readonly<{ eventIdHex: string }>;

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

/** Outputs a read leaves out: decided from the outref (hex) and the output held there. */
export type OutputExclusion = Readonly<{
  /** How many outputs it could leave out, for sizing a page. */
  size: number;
  excludes(outRefHex: string, output: Buffer): boolean;
}>;

/**
 * Keyless L1 user-event facts consumed by `mg-node` for spendable-UTxO
 * pending-withdrawal filtering, `GET /deposit-status`, and `GET /withdrawal-status`.
 */
export type L1EventsReader = Readonly<{
  /**
   * The outputs that unretired L1 withdrawal orders would really take. An
   * order that only names someone else's output leaves it in the reads.
   */
  pendingWithdrawals(): Promise<OutputExclusion>;
  /** Resolves one L1 deposit by `eventId` and/or `cardanoTxHash`. */
  lookupDeposit(query: DepositLookupQuery): Promise<DepositLookupResult>;
  /** Resolves one L1 withdrawal by `eventId` and/or `cardanoTxHash`. */
  lookupWithdrawal(
    query: WithdrawalLookupQuery,
  ): Promise<WithdrawalLookupResult>;
  /** The events due after `afterMs`, latest first. */
  pendingEvents(
    kind: EventKind,
    page: EventsPage & Readonly<{ afterMs: number }>,
  ): Promise<readonly PendingEvent[]>;
  /** What L1 says of these events, by event id (hex); an event long retired is absent. */
  followedEvents(
    kind: EventKind,
    eventIds: readonly Buffer[],
  ): Promise<ReadonlyMap<string, FollowedEvent>>;
  /** The Cardano transaction that posted each forced order, by order id (hex). */
  forcedOrderTxHashes(
    orderIds: readonly Buffer[],
  ): Promise<ReadonlyMap<string, string>>;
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

const RETIRED_REASONS = ["absorbed", "settled", "refunded"] as const;

const followedEvent = (row: SqlRow): FollowedEvent => ({
  inclusionTimeMs: Number(row.inclusion_time as string | number | bigint),
  cardanoTxHashHex: toBuffer(row.admission_tx_hash).toString("hex"),
  retiredReason:
    RETIRED_REASONS.find((reason) => reason === row.reason) ?? null,
});

const pendingContent = (
  kind: EventKind,
  row: SqlRow,
  network: Network,
): Buffer | null => {
  try {
    return Buffer.from(
      kind === "deposit"
        ? decodeDepositRow(row, network).ledgerOutputHex
        : normalised(toBuffer(row.payload_cbor).toString("hex"), [0, 1]),
      "hex",
    );
  } catch {
    // Anyone can post an event that names this owner and cannot be read.
    return null;
  }
};

const decodeDepositRow = (
  row: Record<string, unknown>,
  network: Network,
): FollowerDepositRecord => {
  const eventIdBuf = toBuffer(row.event_id);
  const eventIdHex = eventIdBuf.toString("hex");
  const payloadCbor = toBuffer(row.payload_cbor).toString("hex");
  const originalAssetsCbor = toBuffer(row.original_assets_cbor).toString("hex");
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
  return {
    eventIdHex,
    eventInfoHex: infoCbor,
    ...followedEvent(row),
    ledgerTxIdHex: computeHash32(eventIdBuf).toString("hex"),
    ledgerOutputHex: output.toString("hex"),
    ledgerAddress: encodeMidgardAddressText(
      decodeMidgardTxOutput(output).address,
    ),
  };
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

/** A pending withdrawal and the event id the projection knows it by. */
type FollowedWithdrawal = SDK.PendingWithdrawal & { readonly eventId: Buffer };

/** `null` for an order that cannot be read. */
const followedWithdrawal = (row: SqlRow): FollowedWithdrawal | null => {
  try {
    const payloadCbor = toBuffer(row.payload_cbor).toString("hex");
    return {
      eventId: toBuffer(row.event_id),
      order: SDK.withdrawalOrderOfEventInfo(normalised(payloadCbor, [0, 1])),
    };
  } catch {
    return null;
  }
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
    forcedOrderPolicyId: string;
    /** Holds the verdict of the block that decided an order. */
    projection: Pick<MgNodeProjectionReader, "queryWithdrawalProjection">;
  }>,
): L1EventsReader => {
  const { store, network, forcedOrderPolicyId, projection } = input;
  // An order a block refused takes nothing, though L1 holds it until its refund.
  const isUnrefused = ({ eventId }: FollowedWithdrawal): boolean => {
    const { validity } = decodeWithdrawalValidityFields(
      projection.queryWithdrawalProjection(eventId)?.withdrawalInfoCborHex ??
        null,
    );
    return validity === null || validity === "WithdrawalIsValid";
  };
  let cachedWithdrawals:
    | Readonly<{
        key: string;
        /** By the L1 output that admitted the order, which fixes its content. */
        pending: ReadonlyMap<string, FollowedWithdrawal | null>;
        exclusion: OutputExclusion;
      }>
    | undefined;

  return Object.freeze({
    pendingWithdrawals: async (): Promise<OutputExclusion> => {
      const cursor = await store.cursor();
      const key =
        cursor === null
          ? "empty"
          : `${cursor.generation.toString()}:${cursor.point.slot.toString()}:${cursor.point.hash.toString("hex")}`;
      if (cachedWithdrawals?.key === key) return cachedWithdrawals.exclusion;
      const known = cachedWithdrawals?.pending;
      const [pending] = await Promise.all([
        store.transaction("read", async (tx) => {
          const live = await tx.query(
            `SELECT event_key, admission_tx_hash, admission_output_index
              FROM ${EVENTS_TABLE}
              WHERE kind = 'withdrawal' AND retired_slot IS NULL`,
            [],
          );
          const orders = new Map<string, FollowedWithdrawal | null>();
          for (const row of live) {
            const admission = `${toBuffer(row.admission_tx_hash).toString("hex")}#${String(row.admission_output_index)}`;
            let order = known?.get(admission);
            if (order === undefined) {
              const [event] = await tx.query(
                `SELECT event_id, payload_cbor FROM ${EVENTS_TABLE}
                  WHERE kind = 'withdrawal' AND event_key = ?`,
                [toBuffer(row.event_key)],
              );
              order = followedWithdrawal(event!);
            }
            orders.set(admission, order);
          }
          return orders;
        }),
        ledgerEd25519SignatureReady(),
      ]);
      const { size, reserves } = SDK.withdrawalReservations(
        pending.values(),
        isUnrefused,
      );
      const exclusion = { size, excludes: reserves };
      cachedWithdrawals = { key, pending, exclusion };
      return exclusion;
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
          ...followedEvent(row),
        },
      };
    },

    pendingEvents: async (kind, { owner, afterMs, before, limit }) => {
      const rows = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT e.event_id, e.inclusion_time, e.payload_cbor, e.original_assets_cbor, e.admission_tx_hash, r.reason
            FROM ${EVENTS_TABLE} e
            LEFT JOIN ${RETIREMENTS_TABLE} r
              ON r.kind = e.kind AND r.event_key = e.event_key
            WHERE e.kind = ? ${owner === undefined ? "" : "AND e.owner = ?"} AND e.inclusion_time > ?
              AND (e.inclusion_time, e.event_id) < (?, ?)
            ORDER BY e.inclusion_time DESC, e.event_id DESC LIMIT ?`,
          [
            kind,
            ...(owner === undefined ? [] : [owner]),
            afterMs,
            before?.timeMs ?? Number.MAX_SAFE_INTEGER,
            before?.eventId ?? Buffer.alloc(0),
            limit + 1,
          ],
        ),
      );
      return rows.map((row) => {
        const followed = followedEvent(row);
        return {
          ...followed,
          timeMs: followed.inclusionTimeMs,
          eventId: toBuffer(row.event_id),
          content: pendingContent(kind, row, network),
        };
      });
    },

    followedEvents: async (kind, eventIds) => {
      if (eventIds.length === 0) return new Map();
      const rows = await store.transaction("read", (tx) =>
        tx.query(
          `SELECT e.event_id, e.inclusion_time, e.admission_tx_hash, r.reason
            FROM ${EVENTS_TABLE} e
            LEFT JOIN ${RETIREMENTS_TABLE} r
              ON r.kind = e.kind AND r.event_key = e.event_key
            WHERE e.kind = ? AND e.event_key IN (${eventIds.map(() => "?").join(", ")})`,
          [kind, ...eventIds.map((eventId) => eventKeyOfId(eventId))],
        ),
      );
      return new Map(
        rows.map((row) => [
          toBuffer(row.event_id).toString("hex"),
          followedEvent(row),
        ]),
      );
    },

    forcedOrderTxHashes: (orderIds) =>
      readForcedOrderTxHashes(store, forcedOrderPolicyId, orderIds),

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
  pendingWithdrawals: async (): Promise<OutputExclusion> => ({
    size: 0,
    excludes: () => false,
  }),
  lookupDeposit: async (): Promise<DepositLookupResult> => ({
    kind: "not_found",
    message: "Deposit not found",
  }),
  lookupWithdrawal: async (): Promise<WithdrawalLookupResult> => ({
    kind: "not_found",
    message: "Withdrawal not found",
  }),
  pendingEvents: async () => [],
  followedEvents: async () => new Map(),
  forcedOrderTxHashes: async () => new Map(),
  bridgedPolicies: async (): Promise<Readonly<Record<string, string>>> => ({}),
});
