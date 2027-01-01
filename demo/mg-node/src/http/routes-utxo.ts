import type { IncomingMessage, ServerResponse } from "node:http";

import type { Network } from "@lucid-evolution/lucid";

import type {
  L1EventsReader,
  OutputExclusion,
} from "../projection/l1-events.js";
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
  type ResolvedHeadMode,
  resolveHeadMode,
} from "./params.js";

export type ReadRouteContext = Readonly<{
  projection: MgNodeProjectionReadView;
  softOverlay?: MgNodeSoftOverlay;
  ledgerStore?: HistoricalLedgerStore;
  l1Events: L1EventsReader;
  network: Network;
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

export const queryOutputs = (
  {
    projection,
    ledgerStore,
  }: Pick<ReadRouteContext, "projection" | "ledgerStore">,
  mode: ResolvedHeadMode,
  outRefs: readonly Buffer[],
  exclude?: OutputExclusion,
) => {
  const { soft } = mode;
  if (!soft) {
    return projection.querySpendableUtxosByOutRefs({
      outRefs,
      exclude,
      head: mode.baseHead,
      ledgerStore,
    });
  }
  return projection.readAtTip(soft.parent, (base) => {
    const rows: { outref: Buffer; output: Buffer }[] = [];
    for (const outref of outRefs) {
      if (soft.overlay.isSpent(outref)) continue;
      const output =
        soft.overlay.getProduced(outref) ?? base.getLiveOutput(outref);
      if (output === undefined) continue;
      if (exclude?.excludes(outref.toString("hex"), output)) continue;
      rows.push({ outref, output });
    }
    return { rows, headLevel: "soft" as const };
  });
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
  const { projection, softOverlay, l1Events, sendJson, sendRawJson } = ctx;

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
    const pendingWithdrawals = await l1Events.pendingWithdrawals();
    const mode = resolveHeadMode(head, softOverlay, projection);
    if (!mode.ok) {
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const overlay = mode.soft?.overlay;
    const exclude: OutputExclusion = overlay
      ? {
          size: pendingWithdrawals.size + overlay.spentCount,
          excludes: (ref, output) =>
            overlay.isSpent(Buffer.from(ref, "hex")) ||
            pendingWithdrawals.excludes(ref, output),
        }
      : pendingWithdrawals;
    const base = projection.readAtTip(mode.soft?.parent, (view) =>
      view.querySpendableUtxosByAddress({
        address,
        cursor: page.cursor,
        limit: page.limit,
        exclude,
        head: mode.baseHead,
      }),
    );
    const rows = overlay
      ? overlay.overlayAddressUtxos(address, base.rows, {
          cursor: page.cursor,
          limit: page.limit,
          exclude: pendingWithdrawals,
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
    const headLevel = overlay ? "soft" : base.headLevel;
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
    const pendingWithdrawals = await l1Events.pendingWithdrawals();
    const mode = resolveHeadMode(head, softOverlay, projection);
    if (!mode.ok) {
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const { rows, headLevel } = await queryOutputs(
      ctx,
      mode,
      [txOutRef],
      pendingWithdrawals,
    );
    if (rows.length === 0) {
      sendJson(res, 404, { error: "UTxO not found" });
      return true;
    }
    sendJson(res, 200, {
      utxo: {
        outref: rows[0]!.outref.toString("hex"),
        outputCbor: rows[0]!.output.toString("hex"),
      },
      headLevel,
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
    const pendingWithdrawals = await l1Events.pendingWithdrawals();
    const mode = resolveHeadMode(head, softOverlay, projection);
    if (!mode.ok) {
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const { rows, headLevel } = await queryOutputs(
      ctx,
      mode,
      outRefs,
      pendingWithdrawals,
    );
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
