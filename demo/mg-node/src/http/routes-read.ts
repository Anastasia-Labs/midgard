import type { IncomingMessage, ServerResponse } from "node:http";

import type { LedgerStore } from "@al-ft/midgard-fault-proofs/ledger-store";
import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import type { L1EventsReader } from "../projection/l1-events.js";
import { encodeRecentBlockCursor } from "../projection/schema.js";
import type { MgNodeProjectionStore } from "../projection/store.js";
import {
  encodeReadPage,
  parseAddressParam,
  parseDepositStatusLookup,
  parseFixedHexParam,
  parseHeadParam,
  parseReadPage,
  parseRecentBlocksPage,
  parseTxOutRefCborHex,
  parseTxOutRefsBody,
} from "./params.js";

export type ReadRouteContext = Readonly<{
  projection: MgNodeProjectionStore;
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

const txStatusEntry = (
  txIdHex: string,
  found:
    | Readonly<{ headerHashHex: string; headLevel: ReplicaHeadLevel }>
    | undefined,
) =>
  found === undefined
    ? { txId: txIdHex, status: "not_found" }
    : {
        txId: txIdHex,
        status: "committed",
        committedMeaning: "landed_block_inclusion_not_confirmed_ledger_merge",
        headerHash: found.headerHashHex,
        headLevel: found.headLevel,
        confirmedLedgerFinalized:
          found.headLevel === "merged" || found.headLevel === "final",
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
  const { projection, ledgerStore, l1Events, sendJson } = ctx;

  if (method === "GET" && pathname === "/utxos") {
    let address: string;
    try {
      address = parseAddressParam(params.get("address"));
    } catch {
      sendJson(res, 400, { error: "Invalid address" });
      return true;
    }
    let page;
    let head: ReplicaHeadLevel | undefined;
    try {
      page = parseReadPage(params, 38);
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid page or head parameter" });
      return true;
    }
    if (
      head !== undefined &&
      projection.tip() !== undefined &&
      projection.headAt(head) === undefined
    ) {
      sendJson(res, 409, {
        error: `Requested head level '${head}' is not yet available`,
      });
      return true;
    }
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    const { rows, headLevel } = projection.querySpendableUtxosByAddress({
      address,
      cursor: page.cursor,
      limit: page.limit,
      excludeOutRefs: pendingWithdrawals,
      head,
    });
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
      headLevel,
    });
    return true;
  }

  if (method === "GET" && pathname === "/utxo") {
    let txOutRef: Buffer;
    let head: ReplicaHeadLevel | undefined;
    try {
      txOutRef = parseTxOutRefCborHex(params.get("txOutRef"));
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    const { rows, headLevel } = await projection.querySpendableUtxosByOutRefs({
      outRefs: [txOutRef],
      excludeOutRefs: pendingWithdrawals,
      head,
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
      headLevel,
    });
    return true;
  }

  if (method === "POST" && pathname === "/utxos") {
    if (!params.has("by-outrefs")) {
      sendJson(res, 400, { error: "Invalid request" });
      return true;
    }
    let head: ReplicaHeadLevel | undefined;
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
    const pendingWithdrawals = await l1Events.pendingWithdrawalOutRefs();
    const { rows, headLevel } = await projection.querySpendableUtxosByOutRefs({
      outRefs,
      excludeOutRefs: pendingWithdrawals,
      head,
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

  if (method === "GET" && pathname === "/blocks") {
    let parsed: ReturnType<typeof parseRecentBlocksPage>;
    let head: ReplicaHeadLevel | undefined;
    try {
      parsed = parseRecentBlocksPage(params);
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid page" });
      return true;
    }
    const rows = projection.queryRecentBlocks({
      cursor: parsed.decodedCursor,
      limit: parsed.page.limit,
      minHeadLevel: head,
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
    sendJson(res, 200, {
      blocks: encoded.entries,
      nextCursor: encoded.nextCursor,
    });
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
    sendJson(res, 200, {
      hashes: encoded.entries,
      nextCursor: encoded.nextCursor,
      ...(headLevel === undefined ? {} : { headLevel }),
    });
    return true;
  }

  if (method === "GET" && pathname === "/tx") {
    const txHash = parseFixedHexParam(params.get("tx_hash"), 32);
    if (txHash === null) {
      sendJson(res, 404, { error: "Invalid transaction hash" });
      return true;
    }
    const found = projection.queryTxByHash(txHash);
    if (found === undefined) {
      sendJson(res, 404, { error: "Transaction not found" });
      return true;
    }
    sendJson(res, 200, {
      tx: found.txCbor.toString("hex"),
      headerHash: found.headerHash.toString("hex"),
      headLevel: found.headLevel,
    });
    return true;
  }

  if (method === "GET" && pathname === "/tx-status") {
    const txHash = parseFixedHexParam(params.get("tx_hash"), 32);
    if (txHash === null) {
      sendJson(res, 400, { error: "Invalid transaction hash" });
      return true;
    }
    let head: ReplicaHeadLevel | undefined;
    try {
      head = parseHeadParam(params);
    } catch {
      sendJson(res, 400, { error: "Invalid head parameter" });
      return true;
    }
    const txIdHex = txHash.toString("hex");
    const found = projection.queryTxStatuses([txHash], head).get(txIdHex);
    sendJson(
      res,
      found === undefined ? 404 : 200,
      txStatusEntry(txIdHex, found),
    );
    return true;
  }

  if (method === "POST" && pathname === "/tx-status") {
    let head: ReplicaHeadLevel | undefined;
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
    const foundMap = projection.queryTxStatuses(buffers as Buffer[], head);
    sendJson(res, 200, {
      results: normalized.map((txIdHex) =>
        txStatusEntry(txIdHex, foundMap.get(txIdHex)),
      ),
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
    sendJson(res, 200, {
      txs: encoded.entries,
      nextCursor: encoded.nextCursor,
    });
    return true;
  }

  return false;
};
