import type { IncomingMessage, ServerResponse } from "node:http";

import type { L1EventsReader } from "../projection/l1-events.js";
import type {
  HistoricalLedgerStore,
  MgNodeProjectionReadView,
} from "../projection/reader.js";
import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";
import {
  encodeReadPage,
  type MgNodeHeadParam,
  parseAddressParam,
  parseHeadParam,
  parseReadPage,
  parseTxOutRefCborHex,
  parseTxOutRefsBody,
  resolveHeadMode,
  SOFT_FEED_DISABLED_ERROR,
} from "./params.js";

export type ReadRouteContext = Readonly<{
  projection: MgNodeProjectionReadView;
  softOverlay?: MgNodeSoftOverlay;
  ledgerStore?: HistoricalLedgerStore;
  l1Events: L1EventsReader;
  readBoundedJson: (req: IncomingMessage) => Promise<unknown>;
  sendJson: (
    res: ServerResponse,
    status: number,
    body: unknown,
    extraHeaders?: Readonly<Record<string, string>>,
  ) => void;
  sendRawJson: (res: ServerResponse, status: number, bodyJson: string) => void;
  isBodyTooLarge: (error: unknown) => boolean;
}>;

const mergeExcludes = (
  a: ReadonlySet<string>,
  b: ReadonlySet<string>,
): ReadonlySet<string> => {
  if (a.size === 0) return b;
  if (b.size === 0) return a;
  // O(1) union view avoids copying 300k+ soft-spent outrefs per HTTP request.
  const iterate = function* (): SetIterator<string> {
    yield* a;
    for (const item of b) {
      if (!a.has(item)) yield item;
    }
  };
  return {
    get size() {
      return a.size + b.size;
    },
    has: (value: string) => a.has(value) || b.has(value),
    forEach: (cb, thisArg) => {
      for (const v of iterate()) cb.call(thisArg, v, v, b);
    },
    entries: function* (): SetIterator<[string, string]> {
      for (const v of iterate()) yield [v, v];
    },
    keys: iterate,
    values: iterate,
    [Symbol.iterator]: iterate,
  };
};

/** Handles `GET /utxos`, `GET /utxo`, and `POST /utxos?by-outrefs`. */
export const handleUtxoReadRoute = async (
  method: string,
  pathname: string,
  params: URLSearchParams,
  req: IncomingMessage,
  res: ServerResponse,
  ctx: ReadRouteContext,
): Promise<boolean> => {
  const {
    projection,
    softOverlay,
    ledgerStore,
    l1Events,
    sendJson,
    sendRawJson,
  } = ctx;

  if (method === "GET" && pathname === "/utxos") {
    let address: string;
    try {
      address = parseAddressParam(params.get("address"));
    } catch {
      sendJson(res, 400, { error: "Invalid address" });
      return true;
    }
    let page;
    let head: MgNodeHeadParam | undefined;
    try {
      page = parseReadPage(params, 38);
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid page or head parameter" });
      return true;
    }
    const mode = resolveHeadMode(head, softOverlay);
    if (!mode.ok) {
      sendJson(res, 409, { error: SOFT_FEED_DISABLED_ERROR });
      return true;
    }
    if (
      mode.baseHead !== undefined &&
      projection.tip() !== undefined &&
      projection.headAt(mode.baseHead) === undefined
    ) {
      sendJson(res, 409, {
        error: `Requested head level '${mode.baseHead}' is not yet available`,
      });
      return true;
    }
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    const excludeOutRefs =
      mode.useSoft && softOverlay !== undefined
        ? mergeExcludes(pendingWithdrawals, softOverlay.spentOutRefs)
        : pendingWithdrawals;
    const base = projection.querySpendableUtxosByAddress({
      address,
      cursor: page.cursor,
      limit: page.limit,
      excludeOutRefs,
      head: mode.baseHead,
    });
    const rows =
      mode.useSoft &&
      softOverlay !== undefined &&
      softOverlay.hasProducedForAddress(address)
        ? softOverlay.overlayAddressUtxos(address, base.rows, {
            cursor: page.cursor,
            limit: page.limit,
            excludeOutRefs: pendingWithdrawals,
          })
        : base.rows;
    const encoded = encodeReadPage(
      rows,
      page,
      (row) => row.outref,
      (row) => ({
        outref: row.outref.toString("hex"),
        outputCbor: row.outputCbor.toString("hex"),
      }),
    );
    const headLevel = mode.useSoft ? "soft" : base.headLevel;
    sendRawJson(
      res,
      200,
      `{"utxos":${encoded.entriesArrayJson},"nextCursor":${JSON.stringify(encoded.nextCursor)},"headLevel":${JSON.stringify(headLevel)}}`,
    );
    return true;
  }

  if (method === "GET" && pathname === "/utxo") {
    let txOutRef: Buffer;
    let head: MgNodeHeadParam | undefined;
    try {
      txOutRef = parseTxOutRefCborHex(params.get("txOutRef"));
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const mode = resolveHeadMode(head, softOverlay);
    if (!mode.ok) {
      sendJson(res, 409, { error: SOFT_FEED_DISABLED_ERROR });
      return true;
    }
    if (
      mode.baseHead !== undefined &&
      projection.tip() !== undefined &&
      projection.headAt(mode.baseHead) === undefined
    ) {
      sendJson(res, 409, {
        error: `Requested head level '${mode.baseHead}' is not yet available`,
      });
      return true;
    }
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    const hex = txOutRef.toString("hex");
    if (mode.useSoft && softOverlay !== undefined) {
      if (pendingWithdrawals.has(hex) || softOverlay.isSpent(hex)) {
        sendJson(res, 404, { error: "UTxO not found" });
        return true;
      }
      const softOut = softOverlay.getProduced(hex);
      if (softOut !== undefined) {
        sendJson(res, 200, {
          utxo: {
            outref: hex,
            outputCbor: softOut.outputCbor.toString("hex"),
          },
          headLevel: "soft",
        });
        return true;
      }
    }
    const { rows, headLevel } = await projection.querySpendableUtxosByOutRefs({
      outRefs: [txOutRef],
      excludeOutRefs: pendingWithdrawals,
      head: mode.baseHead,
      ledgerStore,
    });
    if (rows.length === 0) {
      sendJson(res, 404, { error: "UTxO not found" });
      return true;
    }
    sendJson(res, 200, {
      utxo: {
        outref: rows[0]!.outref.toString("hex"),
        outputCbor: rows[0]!.output.toString("hex"),
      },
      headLevel: mode.useSoft ? "soft" : headLevel,
    });
    return true;
  }

  if (method === "POST" && pathname === "/utxos") {
    if (!params.has("by-outrefs")) {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    let head: MgNodeHeadParam | undefined;
    try {
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid head parameter" });
      return true;
    }
    const mode = resolveHeadMode(head, softOverlay);
    if (!mode.ok) {
      sendJson(res, 409, { error: SOFT_FEED_DISABLED_ERROR });
      return true;
    }
    if (
      mode.baseHead !== undefined &&
      projection.tip() !== undefined &&
      projection.headAt(mode.baseHead) === undefined
    ) {
      sendJson(res, 409, {
        error: `Requested head level '${mode.baseHead}' is not yet available`,
      });
      return true;
    }
    let parsedBody: unknown;
    try {
      parsedBody = await ctx.readBoundedJson(req);
    } catch (error) {
      sendJson(res, ctx.isBodyTooLarge(error) ? 413 : 400, {
        error: "Request body must be valid JSON.",
      });
      return true;
    }
    let outRefs: readonly Buffer[];
    try {
      outRefs = parseTxOutRefsBody(parsedBody);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    if (mode.useSoft && softOverlay !== undefined) {
      const hexByIndex = outRefs.map((ref) => ref.toString("hex"));
      const toLookup: Buffer[] = [];
      for (let i = 0; i < outRefs.length; i += 1) {
        const hex = hexByIndex[i]!;
        if (
          !pendingWithdrawals.has(hex) &&
          !softOverlay.isSpent(hex) &&
          softOverlay.getProduced(hex) === undefined
        ) {
          toLookup.push(outRefs[i]!);
        }
      }
      const baseMap = new Map<string, Buffer>();
      if (toLookup.length > 0) {
        const base = await projection.querySpendableUtxosByOutRefs({
          outRefs: toLookup,
          excludeOutRefs: pendingWithdrawals,
          head: mode.baseHead,
          ledgerStore,
        });
        for (const row of base.rows) {
          baseMap.set(row.outref.toString("hex"), row.output);
        }
      }
      const utxos: { outref: string; outputCbor: string }[] = [];
      for (let i = 0; i < outRefs.length; i += 1) {
        const hex = hexByIndex[i]!;
        if (pendingWithdrawals.has(hex) || softOverlay.isSpent(hex)) continue;
        const softOut = softOverlay.getProduced(hex);
        if (softOut !== undefined) {
          utxos.push({
            outref: hex,
            outputCbor: softOut.outputCbor.toString("hex"),
          });
          continue;
        }
        const baseOut = baseMap.get(hex);
        if (baseOut !== undefined) {
          utxos.push({ outref: hex, outputCbor: baseOut.toString("hex") });
        }
      }
      sendJson(res, 200, { utxos, headLevel: "soft" });
      return true;
    }
    const { rows, headLevel } = await projection.querySpendableUtxosByOutRefs({
      outRefs,
      excludeOutRefs: pendingWithdrawals,
      head: mode.baseHead,
      ledgerStore,
    });
    sendJson(res, 200, {
      utxos: rows.map((row) => ({
        outref: row.outref.toString("hex"),
        outputCbor: row.output.toString("hex"),
      })),
      headLevel,
    });
    return true;
  }

  return false;
};
