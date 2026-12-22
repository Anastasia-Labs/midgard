import {
  decodeMidgardSpendInputItem,
  encodeMidgardSpendInputItem,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";
import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { DepositLookupQuery } from "../projection/l1-events.js";
import type { MgNodeProjectionReadView } from "../projection/reader.js";
import {
  decodeRecentBlockCursor,
  isReplicaHeadLevel,
  RECENT_BLOCK_CURSOR_BYTES,
} from "../projection/schema.js";
import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";

export const HTTP_RESPONSE_MAX_BYTES = 4 * 1024 * 1024;

export class PublicReadDataLimitError extends Error {
  constructor() {
    super("E_HTTP_READ_DATA_LIMIT");
    this.name = "PublicReadDataLimitError";
  }
}

export type ReadPage = Readonly<{
  limit: number;
  cursor: Buffer | undefined;
}>;

export const parseReadPage = (
  params: URLSearchParams,
  cursorBytes = 32,
  maxCursorBytes = cursorBytes,
): ReadPage => {
  const rawLimit = params.get("limit") ?? "25";
  const rawCursor = params.get("cursor") ?? undefined;
  if (!/^[1-9][0-9]{0,2}$/u.test(rawLimit) || Number(rawLimit) > 100) {
    throw new Error("limit must be an integer from 1 to 100");
  }
  if (
    rawCursor !== undefined &&
    (rawCursor.length < cursorBytes * 2 ||
      rawCursor.length > maxCursorBytes * 2 ||
      !/^(?:[0-9a-f]{2}){1,80}$/u.test(rawCursor))
  ) {
    throw new Error("cursor must be a bounded lowercase hex key");
  }
  return {
    limit: Number(rawLimit),
    cursor: rawCursor === undefined ? undefined : Buffer.from(rawCursor, "hex"),
  };
};

export const encodeReadPage = <A>(
  rows: readonly A[],
  page: ReadPage,
  key: (row: A) => Buffer,
  encode: (row: A) => unknown,
): Readonly<{ entriesArrayJson: string; nextCursor: string | null }> => {
  const serialized: string[] = [];
  let bytes = 256;
  let last: Buffer | undefined;
  for (const row of rows.slice(0, page.limit)) {
    const json = JSON.stringify(encode(row));
    const size = Buffer.byteLength(json) + 1;
    if (bytes + size > HTTP_RESPONSE_MAX_BYTES) {
      if (serialized.length === 0) {
        throw new PublicReadDataLimitError();
      }
      break;
    }
    serialized.push(json);
    bytes += size;
    last = key(row);
  }
  const hasMore = serialized.length < rows.length;
  return {
    entriesArrayJson: `[${serialized.join(",")}]`,
    nextCursor: hasMore ? last!.toString("hex") : null,
  };
};

export type MgNodeHeadParam = "soft" | ReplicaHeadLevel;

export type ResolvedHeadMode = Readonly<{
  ok: true;
  soft?: Readonly<{ overlay: MgNodeSoftOverlay; parent: string }>;
  baseHead: ReplicaHeadLevel | undefined;
}>;

export const resolveHeadMode = (
  head: MgNodeHeadParam | undefined,
  softOverlay: MgNodeSoftOverlay | undefined,
  projection?: MgNodeProjectionReadView,
):
  | ResolvedHeadMode
  | Readonly<{ ok: false; status: 409; body: { error: string } }> => {
  if (head === "soft" && !softOverlay) {
    return {
      ok: false,
      status: 409,
      body: { error: "Soft-confirmation feed is not enabled on this mg-node" },
    };
  }
  // The soft head is the last view the operator signed over the landed tip,
  // however old, and the landed tip itself when there is none: a silent feed
  // never refuses a read. `X-Midgard-Soft-Head` carries the view's state.
  const overlay =
    head === undefined || head === "soft" ? softOverlay : undefined;
  const parent = overlay?.currentParent;
  const baseHead = head === "soft" ? "landed" : head;
  if (
    baseHead &&
    projection?.tip() !== undefined &&
    projection.headAt(baseHead) === undefined
  ) {
    return {
      ok: false,
      status: 409,
      body: {
        error: `Requested head level '${baseHead}' is not yet available`,
      },
    };
  }
  return {
    ok: true,
    soft: overlay && parent !== undefined ? { overlay, parent } : undefined,
    baseHead,
  };
};

export const parseHexBytes = (value: unknown, field: string): Buffer => {
  if (
    typeof value !== "string" ||
    value.length === 0 ||
    value.length % 2 !== 0 ||
    !/^[0-9a-fA-F]+$/u.test(value)
  ) {
    throw new Error(`${field} must be non-empty hex`);
  }
  return Buffer.from(value, "hex");
};

export const parseHeadParam = (
  params: URLSearchParams,
): MgNodeHeadParam | undefined => {
  const raw = params.get("head");
  if (raw === null || raw === "") return undefined;
  if (raw === "soft" || isReplicaHeadLevel(raw)) return raw;
  throw new Error("head must be one of soft, landed, safe, merged, final");
};

export const parseFixedHexParam = (
  raw: string | null,
  expectedBytes: number,
): Buffer | null => {
  if (raw === null) return null;
  const lower = raw.toLowerCase();
  if (lower.length !== expectedBytes * 2 || !/^[0-9a-f]+$/u.test(lower)) {
    return null;
  }
  return Buffer.from(lower, "hex");
};

export const parseAddressParam = (raw: string | null): string => {
  if (raw === null || raw.trim().length === 0) {
    throw new Error("Invalid address");
  }
  const trimmed = raw.trim();
  midgardAddressFromText(trimmed);
  return trimmed;
};

export const parseTxOutRefCborHex = (raw: string | null): Buffer => {
  const bytes = parseFixedHexParam(raw, 38);
  if (bytes === null) throw new Error("Invalid txOutRef");
  decodeMidgardSpendInputItem(bytes);
  return bytes;
};

export const parseTxOutRefLabel = (raw: unknown): Buffer => {
  if (typeof raw !== "string") throw new Error("Invalid txOutRef label");
  const match = /^([0-9a-fA-F]{64})#(0|[1-9][0-9]*)$/u.exec(raw.trim());
  if (match === null) throw new Error("Invalid txOutRef label");
  const outputIndex = Number(match[2]);
  if (!Number.isSafeInteger(outputIndex) || outputIndex > 0xffff) {
    throw new Error("Invalid txOutRef output index");
  }
  return encodeMidgardSpendInputItem({
    txId: Buffer.from(match[1]!.toLowerCase(), "hex"),
    outputIndex,
  });
};

export const parseTxOutRefsBody = (body: unknown): readonly Buffer[] => {
  if (!Array.isArray(body) || body.length === 0 || body.length > 100) {
    throw new Error("txOutRefs must contain 1 to 100 references");
  }
  const seen = new Set<string>();
  return body.map((item) => {
    const outRef = parseTxOutRefLabel(item);
    const hex = outRef.toString("hex");
    if (seen.has(hex)) throw new Error("Duplicate txOutRef");
    seen.add(hex);
    return outRef;
  });
};

export const parseRecentBlocksPage = (params: URLSearchParams) => {
  const page = parseReadPage(params, RECENT_BLOCK_CURSOR_BYTES);
  const decodedCursor =
    page.cursor === undefined
      ? undefined
      : decodeRecentBlockCursor(page.cursor);
  return { page, decodedCursor };
};

export const parseEventStatusLookup = (
  params: URLSearchParams,
): DepositLookupQuery => {
  const eventIdParam = params.get("event_id") ?? params.get("eventId");
  const cardanoTxHashParam =
    params.get("cardano_tx_hash") ?? params.get("cardanoTxHash");
  if (eventIdParam === null && cardanoTxHashParam === null) {
    throw new Error(
      "Event status lookup requires event_id (or eventId) or cardanoTxHash.",
    );
  }
  let eventId: Buffer | undefined;
  if (eventIdParam !== null) {
    const normalized = eventIdParam.trim().toLowerCase();
    if (
      normalized.length === 0 ||
      normalized.length % 2 !== 0 ||
      !/^[0-9a-f]+$/u.test(normalized)
    ) {
      throw new Error("Invalid eventId");
    }
    Data.from(normalized, SDK.OutputReference);
    eventId = Buffer.from(normalized, "hex");
  }
  let cardanoTxHash: Buffer | undefined;
  if (cardanoTxHashParam !== null) {
    const parsed = parseFixedHexParam(cardanoTxHashParam.trim(), 32);
    if (parsed === null) throw new Error("Invalid cardanoTxHash");
    cardanoTxHash = parsed;
  }
  return {
    ...(eventId === undefined ? {} : { eventId }),
    ...(cardanoTxHash === undefined ? {} : { cardanoTxHash }),
  };
};

export const requestMediaType = (header: string | undefined): string =>
  (header ?? "").split(";", 1)[0]!.trim().toLowerCase();
