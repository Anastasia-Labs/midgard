import type { ServerResponse } from "node:http";

import { decodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  type EventKind,
  eventOwnerOfAddress,
} from "@al-ft/midgard-l1-follower/events";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data, type Network } from "@lucid-evolution/lucid";

import { decodeWithdrawalValidityFields } from "../projection/event-proofs.js";
import type { FollowedEvent } from "../projection/l1-events.js";
import type {
  BlockPlace,
  EventPosition,
  OwnedEvent,
} from "../projection/types.js";
import {
  encodeReadPage,
  parseAddressParam,
  parseReadPage,
  type ReadPage,
} from "./params.js";
import { depositStatus, withdrawalStatus } from "./routes-event-status.js";
import type { ReadRouteContext } from "./routes-utxo.js";

const TIME_BYTES = 8;
/** An output reference as Plutus data, its index being one byte or eight. */
const EVENT_ID_BYTES = [39, 47] as const;

const encodeEventCursor = ({ timeMs, eventId }: EventPosition): Buffer => {
  const time = Buffer.allocUnsafe(TIME_BYTES);
  time.writeBigUInt64BE(BigInt(timeMs));
  return Buffer.concat([time, eventId]);
};

const decodeEventCursor = (cursor: Buffer): EventPosition => {
  const timeMs = Number(cursor.readBigUInt64BE(0));
  if (!Number.isSafeInteger(timeMs)) throw new Error("Invalid event cursor");
  return { timeMs, eventId: cursor.subarray(TIME_BYTES) };
};

type ListedEvent = OwnedEvent &
  Readonly<{ followed?: FollowedEvent; block?: BlockPlace }>;

/** Newest first: the events no block holds yet by when they are due, then the rest by block. */
const listEvents = async (
  { projection, l1Events }: ReadRouteContext,
  kind: EventKind,
  owner: Buffer,
  { limit, cursor }: ReadPage,
): Promise<readonly ListedEvent[]> => {
  const page = {
    owner,
    limit,
    before: cursor === undefined ? undefined : decodeEventCursor(cursor),
  };
  // A block takes every event due by its end.
  const landedUntil = () =>
    projection.queryRecentBlocks({ limit: 1 })[0]?.endTimeMs ?? 0;
  const pending = await l1Events.pendingEventsOf(kind, {
    ...page,
    afterMs: landedUntil(),
  });
  // A block that landed while the follower answered lists its events itself.
  const until = landedUntil();
  const included = projection.queryEventsOf(kind, page);
  const events: readonly ListedEvent[] = [
    ...pending
      .filter(({ timeMs }) => timeMs > until)
      .map((event) => ({ ...event, followed: event })),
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
    assets: content === null ? null : assets,
  };
};

const withdrawalFields = (
  { content, followed, block }: ListedEvent,
  network: Network,
) => {
  const infoCbor = content!.toString("hex");
  const { body } = Data.from(infoCbor, SDK.WithdrawalInfo);
  // Until a block decides an order, the validity it carries is its sender's claim.
  const validity =
    block === undefined
      ? null
      : decodeWithdrawalValidityFields(infoCbor).validity;
  const { transactionId, outputIndex } = body.l2_outref;
  let l1Address: string | null = null;
  try {
    l1Address = SDKUsers.addressDataToBech32(network, body.l1_address);
  } catch {
    // A pointer address has no bech32 form here.
  }
  return {
    status: withdrawalStatus(followed, block, validity),
    assets: Object.fromEntries(
      Object.entries(SDKUsers.valueToAssets(body.l2_value)).map(
        ([unit, quantity]) => [unit, quantity.toString()],
      ),
    ),
    validity,
    l2OutRef: `${transactionId}#${outputIndex.toString()}`,
    l1Address,
  };
};

/**
 * `GET /deposits` and `GET /withdrawals`: one L2 address's moves from and to
 * L1, those still waiting for a block included.
 */
export const handleAddressEventsRoute = async (
  method: string,
  pathname: string,
  params: URLSearchParams,
  res: ServerResponse,
  ctx: ReadRouteContext,
): Promise<boolean> => {
  const kind =
    pathname === "/deposits"
      ? "deposit"
      : pathname === "/withdrawals"
        ? "withdrawal"
        : undefined;
  if (method !== "GET" || kind === undefined) return false;
  let page: ReadPage;
  let owner: Buffer | null;
  try {
    page = parseReadPage(
      params,
      TIME_BYTES + EVENT_ID_BYTES[0],
      TIME_BYTES + EVENT_ID_BYTES[1],
    );
    if (page.cursor !== undefined) decodeEventCursor(page.cursor);
    owner = eventOwnerOfAddress(kind, parseAddressParam(params.get("address")));
  } catch {
    ctx.sendJson(res, 400, { error: "Invalid address or page" });
    return true;
  }
  const events = owner === null ? [] : await listEvents(ctx, kind, owner, page);
  const { entriesArrayJson, nextCursor } = encodeReadPage(
    events,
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
