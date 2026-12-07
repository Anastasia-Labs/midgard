import type { IncomingMessage, ServerResponse } from "node:http";

import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import {
  encodeRecentBlockCursor,
  HEAD_LEVEL_RANK,
} from "../projection/schema.js";
import type { SoftTxEntry } from "../soft-feed/overlay.js";
import {
  encodeReadPage,
  type MgNodeHeadParam,
  parseAddressParam,
  parseDepositStatusLookup,
  parseFixedHexParam,
  parseHeadParam,
  parseReadPage,
  parseRecentBlocksPage,
  resolveHeadMode,
  SOFT_FEED_DISABLED_ERROR,
} from "./params.js";
import { handleUtxoReadRoute, type ReadRouteContext } from "./routes-utxo.js";

const txStatusEntry = (
  txIdHex: string,
  found:
    | Readonly<{ headerHashHex: string; headLevel: ReplicaHeadLevel }>
    | undefined,
  soft?: SoftTxEntry,
) => {
  if (found !== undefined) {
    return {
      txId: txIdHex,
      status: "committed",
      committedMeaning: "landed_block_inclusion_not_confirmed_ledger_merge",
      headerHash: found.headerHashHex,
      headLevel: found.headLevel,
      confirmedLedgerFinalized:
        found.headLevel === "merged" || found.headLevel === "final",
    };
  }
  if (soft !== undefined) {
    return {
      txId: txIdHex,
      status: "accepted",
      headLevel: "soft" as const,
      parentHeaderHash: soft.parentHeaderHash,
      confirmedLedgerFinalized: false,
    };
  }
  return { txId: txIdHex, status: "not_found" };
};

/**
 * Handles all public read/query routes on `mg-node`.
 * Returns `true` if the route was handled, `false` to fall through.
 */
export const handleReadRoute = async (
  method: string,
  pathname: string,
  params: URLSearchParams,
  req: IncomingMessage,
  res: ServerResponse,
  ctx: ReadRouteContext,
): Promise<boolean> => {
  if (await handleUtxoReadRoute(method, pathname, params, req, res, ctx)) {
    return true;
  }

  const { projection, softOverlay, l1Events, sendJson, sendRawJson } = ctx;

  if (method === "GET" && pathname === "/blocks") {
    let parsed: ReturnType<typeof parseRecentBlocksPage>;
    let head: MgNodeHeadParam | undefined;
    try {
      parsed = parseRecentBlocksPage(params);
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid page" });
      return true;
    }
    const mode = resolveHeadMode(head, softOverlay);
    if (!mode.ok) {
      sendJson(res, 409, { error: SOFT_FEED_DISABLED_ERROR });
      return true;
    }
    const rows = projection.queryRecentBlocks({
      cursor: parsed.decodedCursor,
      limit: parsed.page.limit,
      minHeadLevel: mode.baseHead,
    });
    const encoded = encodeReadPage(
      rows,
      parsed.page,
      (row) => encodeRecentBlockCursor(row),
      (row) => ({
        headerHash: row.headerHash.toString("hex"),
        blockStartTime: new Date(row.startTimeMs).toISOString(),
        blockEndTime: new Date(row.endTimeMs).toISOString(),
        blockTime: new Date(row.blockTimeMs).toISOString(),
        l2TransactionCount: row.l2TransactionCount,
        depositCount: row.depositCount,
        withdrawalCount: row.withdrawalCount,
        forcedTransactionCount: row.forcedTransactionCount,
        totalEventCount: row.totalEventCount,
        headLevel: row.headLevel,
      }),
    );
    sendRawJson(
      res,
      200,
      `{"blocks":${encoded.entriesArrayJson},"nextCursor":${JSON.stringify(encoded.nextCursor)}}`,
    );
    return true;
  }

  if (method === "GET" && pathname === "/block") {
    const headerHash = parseFixedHexParam(params.get("header_hash"), 28);
    if (headerHash === null) {
      sendJson(res, 400, { error: "Invalid block hash" });
      return true;
    }
    let page;
    try {
      page = parseReadPage(params, 32);
    } catch {
      sendJson(res, 400, { error: "Invalid page" });
      return true;
    }
    const { hashes, headLevel } = projection.queryBlockTxHashes({
      headerHash,
      cursor: page.cursor,
      limit: page.limit,
    });
    const encoded = encodeReadPage(
      hashes,
      page,
      (h) => h,
      (h) => h.toString("hex"),
    );
    const headField =
      headLevel === undefined
        ? ""
        : `,"headLevel":${JSON.stringify(headLevel)}`;
    sendRawJson(
      res,
      200,
      `{"hashes":${encoded.entriesArrayJson},"nextCursor":${JSON.stringify(encoded.nextCursor)}${headField}}`,
    );
    return true;
  }

  if (method === "GET" && pathname === "/tx") {
    const txHash = parseFixedHexParam(params.get("tx_hash"), 32);
    if (txHash === null) {
      sendJson(res, 404, { error: "Invalid transaction hash" });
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
    const found = projection.queryTxByHash(txHash);
    if (
      found !== undefined &&
      (mode.baseHead === undefined ||
        HEAD_LEVEL_RANK[found.headLevel] >= HEAD_LEVEL_RANK[mode.baseHead])
    ) {
      sendJson(res, 200, {
        tx: found.txCbor.toString("hex"),
        headerHash: found.headerHash.toString("hex"),
        headLevel: found.headLevel,
      });
      return true;
    }
    if (mode.useSoft && softOverlay !== undefined) {
      const soft = softOverlay.getSoftTx(txHash.toString("hex"));
      if (soft !== undefined) {
        sendJson(res, 200, {
          tx: soft.txCbor.toString("hex"),
          headerHash: null,
          parentHeaderHash: soft.parentHeaderHash,
          headLevel: "soft",
        });
        return true;
      }
    }
    sendJson(res, 404, { error: "Transaction not found" });
    return true;
  }

  if (method === "GET" && pathname === "/tx-status") {
    const txHash = parseFixedHexParam(params.get("tx_hash"), 32);
    if (txHash === null) {
      sendJson(res, 400, { error: "Invalid transaction hash" });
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
    const txIdHex = txHash.toString("hex");
    const found = projection
      .queryTxStatuses([txHash], mode.baseHead)
      .get(txIdHex);
    const soft =
      found === undefined && mode.useSoft && softOverlay !== undefined
        ? softOverlay.getSoftTx(txIdHex)
        : undefined;
    sendJson(
      res,
      found === undefined && soft === undefined ? 404 : 200,
      txStatusEntry(txIdHex, found, soft),
    );
    return true;
  }

  if (method === "POST" && pathname === "/tx-status") {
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
    const txHashes =
      typeof parsedBody === "object" &&
      parsedBody !== null &&
      !Array.isArray(parsedBody)
        ? (parsedBody as { txHashes?: unknown }).txHashes
        : undefined;
    if (
      !Array.isArray(txHashes) ||
      txHashes.some((entry) => typeof entry !== "string")
    ) {
      sendJson(res, 400, {
        error: "Request body must include txHashes: string[].",
      });
      return true;
    }
    if (txHashes.length === 0 || txHashes.length > 100) {
      sendJson(res, 400, {
        error: "txHashes must contain 1 to 100 transaction hashes.",
      });
      return true;
    }
    const normalized = txHashes.map((h) => h.toLowerCase());
    const buffers = normalized.map((h) => parseFixedHexParam(h, 32));
    if (buffers.some((b) => b === null)) {
      sendJson(res, 400, { error: "Invalid transaction hash" });
      return true;
    }
    const foundMap = projection.queryTxStatuses(
      buffers as Buffer[],
      mode.baseHead,
    );
    sendJson(res, 200, {
      results: normalized.map((txIdHex) => {
        const found = foundMap.get(txIdHex);
        const soft =
          found === undefined && mode.useSoft && softOverlay !== undefined
            ? softOverlay.getSoftTx(txIdHex)
            : undefined;
        return txStatusEntry(txIdHex, found, soft);
      }),
    });
    return true;
  }

  if (method === "GET" && pathname === "/deposit-status") {
    let lookup;
    try {
      lookup = parseDepositStatusLookup(params);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const result = await l1Events.lookupDeposit(lookup);
    if (result.kind === "not_found") {
      sendJson(res, 404, { error: result.message });
      return true;
    }
    if (result.kind === "conflict") {
      sendJson(res, 409, { error: result.message });
      return true;
    }
    const dep = result.deposit;
    const projected = projection.queryDepositProjection(
      Buffer.from(dep.eventIdHex, "hex"),
    );
    const status =
      dep.retiredReason !== null
        ? "consumed"
        : projected !== undefined
          ? "projected"
          : "awaiting";
    sendJson(res, 200, {
      eventId: dep.eventIdHex,
      eventInfo: dep.eventInfoHex,
      inclusionTime: new Date(dep.inclusionTimeMs).toISOString(),
      cardanoTxHash: dep.cardanoTxHashHex,
      ledgerTxId: dep.ledgerTxIdHex,
      ledgerOutput: dep.ledgerOutputHex,
      ledgerAddress: dep.ledgerAddress,
      projectedHeaderHash: projected?.headerHashHex ?? null,
      status,
      ...(projected === undefined ? {} : { headLevel: projected.headLevel }),
    });
    return true;
  }

  if (method === "GET" && pathname === "/bridged-policies") {
    const rawValues = params.getAll("l2_policy_id");
    if (rawValues.length === 0) {
      sendJson(res, 400, { error: "Missing l2_policy_id" });
      return true;
    }
    const requested = rawValues.flatMap((entry) => entry.split(","));
    if (requested.length > 100) {
      sendJson(res, 400, {
        error: "At most 100 l2_policy_id values may be requested.",
      });
      return true;
    }
    const unique = new Set<string>();
    for (const entry of requested) {
      const parsed = parseFixedHexParam(entry, 28);
      if (parsed === null) {
        sendJson(res, 400, { error: "Invalid l2_policy_id" });
        return true;
      }
      unique.add(parsed.toString("hex"));
    }
    const policies = await l1Events.bridgedPolicies([...unique]);
    sendJson(res, 200, { policies });
    return true;
  }

  if (method === "GET" && pathname === "/txs") {
    if (!projection.indexHistory) {
      sendJson(res, 501, {
        error:
          "Address history indexing is disabled; start mg-node with --index-history or --archive",
      });
      return true;
    }
    let address: string;
    let page;
    try {
      address = parseAddressParam(params.get("address"));
      page = parseReadPage(params, 32);
    } catch {
      sendJson(res, 400, { error: "Invalid address" });
      return true;
    }
    const rows = projection.queryAddressHistory({
      address,
      cursor: page.cursor,
      limit: page.limit,
    });
    const encoded = encodeReadPage(
      rows,
      page,
      (row) => row.txId,
      (row) => row.txCbor.toString("hex"),
    );
    sendRawJson(
      res,
      200,
      `{"txs":${encoded.entriesArrayJson},"nextCursor":${JSON.stringify(encoded.nextCursor)}}`,
    );
    return true;
  }

  return false;
};
