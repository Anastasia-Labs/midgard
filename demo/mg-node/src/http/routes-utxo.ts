import type { IncomingMessage, ServerResponse } from "node:http";

import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import type { L1EventsReader } from "../projection/l1-events.js";
import type { MgNodeProjectionStore } from "../projection/store.js";
import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";
import {
  encodeReadPage,
  type MgNodeHeadParam,
  parseAddressParam,
  parseHeadParam,
  parseReadPage,
  parseTxOutRefCborHex,
  parseTxOutRefsBody,
} from "./params.js";

export type ReadRouteContext = Readonly<{
  projection: MgNodeProjectionStore;
  softOverlay?: MgNodeSoftOverlay;
  ledgerStore?: LedgerStore;
  l1Events: L1EventsReader;
  readBoundedJson: (req: IncomingMessage) => Promise<unknown>;
  sendJson: (
    res: ServerResponse,
    status: number,
    body: unknown,
    extraHeaders?: Readonly<Record<string, string>>,
  ) => void;
  isBodyTooLarge: (error: unknown) => boolean;
}>;

export const SOFT_FEED_DISABLED_ERROR =
  "Soft-confirmation feed is not enabled on this mg-node";

export const resolveHeadMode = (
  head: MgNodeHeadParam | undefined,
  softOverlay: MgNodeSoftOverlay | undefined,
):
  | Readonly<{ ok: false }>
  | Readonly<{
      ok: true;
      useSoft: boolean;
      baseHead: ReplicaHeadLevel | undefined;
    }> => {
  if (head === "soft" && softOverlay === undefined) return { ok: false };
  const useSoft =
    softOverlay !== undefined &&
    (head === "soft" || (head === undefined && softOverlay.active));
  const baseHead: ReplicaHeadLevel | undefined =
    head === "soft" ? "landed" : head;
  return { ok: true, useSoft, baseHead };
};

const mergeExcludes = (
  a: ReadonlySet<string>,
  b: ReadonlySet<string>,
): ReadonlySet<string> => {
  if (a.size === 0) return b;
  if (b.size === 0) return a;
  const merged = new Set<string>(a);
  for (const item of b) merged.add(item);
  return merged;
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
  const { projection, softOverlay, ledgerStore, l1Events, sendJson } = ctx;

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
      mode.useSoft && softOverlay !== undefined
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
    sendJson(res, 200, {
      utxos: encoded.entries,
      nextCursor: encoded.nextCursor,
      headLevel: mode.useSoft ? "soft" : base.headLevel,
    });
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
      const toLookup = outRefs.filter((ref) => {
        const hex = ref.toString("hex");
        return (
          !pendingWithdrawals.has(hex) &&
          !softOverlay.isSpent(hex) &&
          softOverlay.getProduced(hex) === undefined
        );
      });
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
      const rows = softOverlay.overlayOutRefs(
        outRefs,
        baseMap,
        pendingWithdrawals,
      );
      sendJson(res, 200, {
        utxos: rows.map((row) => ({
          outref: row.outref.toString("hex"),
          outputCbor: row.output.toString("hex"),
        })),
        headLevel: "soft",
      });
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
