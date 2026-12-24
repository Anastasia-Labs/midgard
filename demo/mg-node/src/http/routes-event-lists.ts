import type { ServerResponse } from "node:http";

import {
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import {
  type EventKind,
  eventOwnerOfAddress,
} from "@al-ft/midgard-l1-follower/events";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data, type Network } from "@lucid-evolution/lucid";

import type { ListedEventKind } from "../projection/event-lists.js";
import {
  decodeWithdrawalValidityFields,
  withdrawnOutRef,
} from "../projection/event-proofs.js";
import { decodeForcedVerdict } from "../projection/forced-txs.js";
import type { FollowedEvent } from "../projection/l1-events.js";
import type {
  BlockPlace,
  EventEntry,
  EventPosition,
} from "../projection/types.js";
import {
  encodeReadPage,
  parseAddressParam,
  parseFixedHexParam,
  parseReadPage,
  type ReadPage,
} from "./params.js";
import { depositStatus, withdrawalStatus } from "./routes-event-status.js";
import type { ReadRouteContext } from "./routes-utxo.js";

const TIME_BYTES = 8;
/** An output reference as Plutus data, its index being one byte or eight. */
const EVENT_ID_BYTES = [39, 47] as const;

/** Set in the cursor of an event that no block held yet. */
const PENDING_RANK = 1n << 63n;

type EventCursor = EventPosition & Readonly<{ pending: boolean }>;

const encodeEventCursor = ({
  timeMs,
  eventId,
  block,
}: EventPosition & Readonly<{ block?: BlockPlace }>): Buffer => {
  const time = Buffer.allocUnsafe(TIME_BYTES);
  time.writeBigUInt64BE(
    (block === undefined ? PENDING_RANK : 0n) | BigInt(timeMs),
  );
  return Buffer.concat([time, eventId]);
};

const decodeEventCursor = (cursor: Buffer): EventCursor => {
  const rank = cursor.readBigUInt64BE(0);
  const timeMs = Number(rank & ~PENDING_RANK);
  if (!Number.isSafeInteger(timeMs)) throw new Error("Invalid event cursor");
  return {
    pending: rank >= PENDING_RANK,
    timeMs,
    eventId: cursor.subarray(TIME_BYTES),
  };
};

type ListedEvent = EventEntry &
  Readonly<{
    followed?: FollowedEvent;
    block?: BlockPlace;
    withdrawnFrom: string | null;
  }>;

/** `owner` is null for an address that can have no such event. */
type EventFilter = Readonly<{ owner?: Buffer | null; headerHash?: Buffer }>;

const addressOf = (output: Buffer): string =>
  encodeMidgardAddressText(decodeMidgardTxOutput(output).address);

/** The address that holds the output a waiting withdrawal names. */
const withdrawnFrom = (
  projection: ReadRouteContext["projection"],
  content: Buffer | null,
): string | null => {
  const outRef =
    content === null ? null : withdrawnOutRef(content.toString("hex"));
  const output =
    outRef === null
      ? undefined
      : projection.readAtTip(undefined, (base) => base.getLiveOutput(outRef));
  return output === undefined ? null : addressOf(output);
};

/** Newest first: the events no block holds yet by when they are due, then the rest by block. */
const listEvents = async (
  { projection, l1Events }: ReadRouteContext,
  kind: EventKind,
  { owner, headerHash }: EventFilter,
  { limit, cursor }: ReadPage,
): Promise<readonly ListedEvent[]> => {
  if (owner === null) return [];
  const before = cursor === undefined ? undefined : decodeEventCursor(cursor);
  // A block takes every event due by its end.
  const landedUntil = () =>
    projection.queryRecentBlocks({ limit: 1 })[0]?.endTimeMs ?? 0;
  const pending =
    headerHash === undefined && before?.pending !== false
      ? await l1Events.pendingEvents(kind, {
          owner,
          limit,
          before,
          afterMs: landedUntil(),
        })
      : [];
  // A block that landed while the follower answered lists its events itself.
  const until = landedUntil();
  const included = projection.queryEvents(kind, {
    owner,
    headerHash,
    limit,
    // A block may have taken events this list was still to show as pending.
    before: before?.pending === true ? undefined : before,
  });
  const events: readonly ListedEvent[] = [
    ...pending
      .filter(({ timeMs }) => timeMs > until)
      .map((event) => ({
        ...event,
        followed: event,
        withdrawnFrom:
          kind === "withdrawal"
            ? withdrawnFrom(projection, event.content)
            : null,
      })),
    ...included,
  ].slice(0, limit + 1);
  const followed = await l1Events.followedEvents(
    kind,
    events.flatMap(({ block, eventId }) =>
      block === undefined ? [] : [eventId],
    ),
  );
  return events.map((event) => ({
    ...event,
    followed: event.followed ?? followed.get(event.eventId.toString("hex")),
  }));
};

const depositFields = ({ content, followed, block }: ListedEvent) => {
  const assets: Record<string, string> = {};
  if (content !== null) {
    const { value } = decodeMidgardTxOutput(content);
    assets.lovelace = value.lovelace.toString();
    for (const [policyId, names] of value.assets)
      for (const [name, quantity] of names)
        assets[`${policyId}${name}`] = quantity.toString();
  }
  return {
    status: depositStatus(followed, block),
    owner: content === null ? null : addressOf(content),
    assets: content === null ? null : assets,
  };
};

// Anyone can post an order that cannot be read.
const UNREADABLE_ORDER = { assets: null, l2OutRef: null, l1Address: null };

const withdrawalOrder = (content: Buffer | null, network: Network) => {
  if (content === null) return UNREADABLE_ORDER;
  try {
    const { body } = Data.from(content.toString("hex"), SDK.WithdrawalInfo);
    const { transactionId, outputIndex } = body.l2_outref;
    let l1Address: string | null = null;
    try {
      l1Address = SDKUsers.addressDataToBech32(network, body.l1_address);
    } catch {
      // A pointer address has no bech32 form here.
    }
    return {
      assets: Object.fromEntries(
        Object.entries(SDKUsers.valueToAssets(body.l2_value)).map(
          ([unit, quantity]) => [unit, quantity.toString()],
        ),
      ),
      l2OutRef: `${transactionId}#${outputIndex.toString()}`,
      l1Address,
    };
  } catch {
    return UNREADABLE_ORDER;
  }
};

const withdrawalFields = (
  { content, followed, block, withdrawnFrom }: ListedEvent,
  network: Network,
) => {
  // Until a block decides an order, the validity it carries is its sender's claim.
  const validity =
    block === undefined
      ? null
      : decodeWithdrawalValidityFields(content!.toString("hex")).validity;
  return {
    status: withdrawalStatus(followed, block, validity),
    owner: withdrawnFrom,
    validity,
    ...withdrawalOrder(content, network),
  };
};

/** The orders that blocks have judged, newest block first. */
const listForcedTxs = async (
  { projection, l1Events }: ReadRouteContext,
  headerHash: Buffer | undefined,
  page: ReadPage,
) => {
  const orders = projection.queryEvents("forcedTransaction", {
    headerHash,
    limit: page.limit,
    before:
      page.cursor === undefined ? undefined : decodeEventCursor(page.cursor),
  });
  const cardanoTxHashes = await l1Events.forcedOrderTxHashes(
    orders.map(({ eventId }) => eventId),
  );
  return encodeReadPage(orders, page, encodeEventCursor, (order) => {
    const orderId = order.eventId.toString("hex");
    const { txId, rejection } = decodeForcedVerdict(order.content!);
    return {
      orderId,
      txId,
      verdict: rejection === null ? "applied" : "rejected",
      reason: rejection?.code ?? null,
      reasonDetail: rejection?.detail ?? null,
      cardanoTxHash: cardanoTxHashes.get(orderId) ?? null,
      headerHash: order.block.headerHash.toString("hex"),
      blockTime: new Date(order.block.blockTimeMs).toISOString(),
      headLevel: order.block.headLevel,
    };
  });
};

const LISTS: Readonly<Record<string, ListedEventKind>> = {
  "/deposits": "deposit",
  "/withdrawals": "withdrawal",
  "/forced-transactions": "forcedTransaction",
};

const parseEventFilter = (
  kind: ListedEventKind,
  params: URLSearchParams,
): EventFilter => {
  const rawHash = params.get("header_hash");
  const headerHash = parseFixedHexParam(rawHash, 28);
  if (rawHash !== null && headerHash === null)
    throw new Error("Invalid header_hash");
  const block = headerHash === null ? {} : { headerHash };
  const address = params.get("address");
  if (address === null || kind === "forcedTransaction") return block;
  return {
    ...block,
    owner: eventOwnerOfAddress(kind, parseAddressParam(address)),
  };
};

/**
 * `GET /deposits` and `GET /withdrawals`: moves from and to L1, those still
 * waiting for a block included. `GET /forced-transactions`: the L1 orders to
 * include a transaction that blocks have judged.
 */
export const handleEventListRoute = async (
  method: string,
  pathname: string,
  params: URLSearchParams,
  res: ServerResponse,
  ctx: ReadRouteContext,
): Promise<boolean> => {
  const kind = LISTS[pathname];
  if (method !== "GET" || kind === undefined) return false;
  let page: ReadPage;
  let filter: EventFilter;
  try {
    page = parseReadPage(
      params,
      TIME_BYTES + EVENT_ID_BYTES[0],
      TIME_BYTES + EVENT_ID_BYTES[1],
    );
    if (page.cursor !== undefined) decodeEventCursor(page.cursor);
    filter = parseEventFilter(kind, params);
  } catch {
    ctx.sendJson(res, 400, { error: "Invalid address, block hash or page" });
    return true;
  }
  const { entriesArrayJson, nextCursor } =
    kind === "forcedTransaction"
      ? await listForcedTxs(ctx, filter.headerHash, page)
      : encodeReadPage(
          await listEvents(ctx, kind, filter, page),
          page,
          encodeEventCursor,
          (event) => ({
            eventId: event.eventId.toString("hex"),
            inclusionTime:
              event.followed === undefined
                ? null
                : new Date(event.followed.inclusionTimeMs).toISOString(),
            cardanoTxHash: event.followed?.cardanoTxHashHex ?? null,
            headerHash: event.block?.headerHash.toString("hex") ?? null,
            blockTime:
              event.block === undefined
                ? null
                : new Date(event.block.blockTimeMs).toISOString(),
            headLevel: event.block?.headLevel ?? null,
            ...(kind === "deposit"
              ? depositFields(event)
              : withdrawalFields(event, ctx.network)),
          }),
        );
  ctx.sendRawJson(
    res,
    200,
    `{"${kind}s":${entriesArrayJson},"nextCursor":${JSON.stringify(nextCursor)}}`,
  );
  return true;
};
