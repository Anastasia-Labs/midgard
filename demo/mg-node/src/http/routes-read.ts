import type { IncomingMessage, ServerResponse } from "node:http";

import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";

import { decodeForcedVerdict } from "../projection/forced-txs.js";
import type { LiveProjection } from "../projection/reader.js";
import {
  decodeTxCursor,
  encodeRecentBlockCursor,
  encodeTxCursor,
  HEAD_LEVEL_RANK,
  TX_CURSOR_BYTES,
  type TxCursor,
} from "../projection/schema.js";
import type { BlockPlace, LandedBlockRow } from "../projection/types.js";
import {
  encodeReadPage,
  type MgNodeHeadParam,
  parseAddressParam,
  parseFixedHexParam,
  parseHeadParam,
  parseReadPage,
  parseRecentBlocksPage,
  type ReadPage,
  type ResolvedHeadMode,
  resolveHeadMode,
} from "./params.js";
import { handleEventListRoute } from "./routes-event-lists.js";
import { handleEventStatusRoute } from "./routes-event-status.js";
import { handleUtxoReadRoute, type ReadRouteContext } from "./routes-utxo.js";

const atOrAbove = (
  headLevel: ReplicaHeadLevel,
  minimum: ReplicaHeadLevel | undefined,
): boolean =>
  minimum === undefined ||
  HEAD_LEVEL_RANK[headLevel] >= HEAD_LEVEL_RANK[minimum];

const txStatusEntries = (
  base: LiveProjection,
  mode: ResolvedHeadMode,
  softOverlay: ReadRouteContext["softOverlay"],
  txIds: readonly Buffer[],
) => {
  const recordsFromMs = base.queryTxRecordsFromMs();
  // A transaction in an older block would also be reported as not found.
  const recordsFrom =
    recordsFromMs === undefined ? null : new Date(recordsFromMs).toISOString();
  return txIds.map((txId) => {
    const txIdHex = txId.toString("hex");
    const found = base.queryTxStatus(txId);
    if (found !== undefined && atOrAbove(found.headLevel, mode.baseHead)) {
      return {
        txId: txIdHex,
        status: "committed",
        committedMeaning: "landed_block_inclusion_not_confirmed_ledger_merge",
        headerHash: found.headerHashHex,
        headLevel: found.headLevel,
        confirmedLedgerFinalized: atOrAbove(found.headLevel, "merged"),
      };
    }
    if (mode.soft?.overlay.hasTx(txId)) {
      return {
        txId: txIdHex,
        status: "accepted",
        headLevel: "soft" as const,
        parentHeaderHash: mode.soft.parent,
        confirmedLedgerFinalized: false,
      };
    }
    // An inclusion or the soft view overrides every rejection, even when the
    // requested head shows neither.
    if (found === undefined && !softOverlay?.hasTx(txId)) {
      const judged = base.queryForcedRejection(txId, mode.baseHead);
      if (judged !== undefined) {
        const { rejection } = decodeForcedVerdict(judged.inclusionCbor);
        return {
          txId: txIdHex,
          status: "rejected",
          reasonCode: rejection!.code,
          reasonDetail: rejection!.detail,
          headerHash: judged.headerHash.toString("hex"),
          headLevel: judged.headLevel,
          recordsFrom,
        };
      }
      const refused = softOverlay?.refusals.get(txId);
      if (refused !== undefined) {
        return {
          txId: txIdHex,
          status: "rejected",
          reasonCode: refused.code,
          reasonDetail: refused.detail,
        };
      }
    }
    return { txId: txIdHex, status: "not_found", recordsFrom };
  });
};

const blockSummary = (row: LandedBlockRow) => ({
  headerHash: row.headerHash.toString("hex"),
  parentHash: row.parentHash.toString("hex"),
  cardanoTxHash: row.cardanoTxHash?.toString("hex") ?? null,
  utxosRoot: row.utxosRoot.toString("hex"),
  depositsRoot: row.depositsRoot.toString("hex"),
  withdrawalsRoot: row.withdrawalsRoot.toString("hex"),
  forcedTransactionsRoot: row.forcedTransactionsRoot.toString("hex"),
  blockStartTime: new Date(row.startTimeMs).toISOString(),
  blockEndTime: new Date(row.endTimeMs).toISOString(),
  blockTime: new Date(row.blockTimeMs).toISOString(),
  l2TransactionCount: row.l2TransactionCount,
  depositCount: row.depositCount,
  withdrawalCount: row.withdrawalCount,
  forcedTransactionCount: row.forcedTransactionCount,
  totalEventCount: row.totalEventCount,
  headLevel: row.headLevel,
});

type TxListEntry = TxCursor &
  Readonly<{
    txCbor: Buffer;
    forced: boolean;
    /** Absent while the transaction is accepted but in no block yet. */
    block?: BlockPlace;
  }>;

/** Newest first: the accepted transactions no block holds yet, unless one block is asked for, then the rest. */
const listTxs = (
  { projection, softOverlay }: ReadRouteContext,
  of: Parameters<LiveProjection["queryTxs"]>[0]["of"],
  after: TxCursor | undefined,
  limit: number,
): readonly TxListEntry[] => {
  const address = of !== undefined && "address" in of ? of.address : undefined;
  const overlay =
    (of === undefined || address !== undefined) &&
    (after === undefined || after.soft)
      ? softOverlay
      : undefined;
  const parent = overlay?.currentParent;
  return projection.readAtTip(parent, (base) => {
    const soft: readonly TxListEntry[] =
      overlay === undefined || parent === undefined
        ? []
        : overlay
            .latestTxs(after?.seq, limit + 1, address)
            .map((tx) => ({ ...tx, soft: true, forced: false }));
    if (soft.length > limit) return soft;
    const landed = base.queryTxs({
      of,
      before: after?.soft ? undefined : after,
      limit: limit - soft.length,
    });
    return [
      ...soft,
      ...landed.map((tx) => ({ ...tx, soft: false, block: tx })),
    ];
  });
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
  if (
    (await handleEventStatusRoute(method, pathname, params, res, ctx)) ||
    (await handleEventListRoute(method, pathname, params, res, ctx))
  ) {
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
    const mode = resolveHeadMode(
      head,
      head === undefined ? undefined : softOverlay,
    );
    if (!mode.ok) {
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const rows = projection.readAtTip(mode.soft?.parent, (base) =>
      base.queryRecentBlocks({
        cursor: parsed.decodedCursor,
        limit: parsed.page.limit,
        minHeadLevel: mode.baseHead,
      }),
    );
    const encoded = encodeReadPage(
      rows,
      parsed.page,
      (row) => encodeRecentBlockCursor(row),
      blockSummary,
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
    let page: ReadPage;
    try {
      page = parseReadPage(params);
    } catch {
      sendJson(res, 400, { error: "Invalid page" });
      return true;
    }
    const block = projection.queryBlock(headerHash);
    if (block === undefined) {
      sendJson(res, 404, { error: "Block not found" });
      return true;
    }
    const { entriesArrayJson, nextCursor } = encodeReadPage(
      projection.queryBlockTxHashes({
        headerHash,
        cursor: page.cursor,
        limit: page.limit,
      }),
      page,
      (hash) => hash,
      (hash) => hash.toString("hex"),
    );
    const summary = JSON.stringify(blockSummary(block)).slice(1, -1);
    sendRawJson(
      res,
      200,
      `{${summary},"hashes":${entriesArrayJson},"nextCursor":${JSON.stringify(nextCursor)}}`,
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
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const found = projection.readAtTip(mode.soft?.parent, (base) =>
      base.queryTxByHash(txHash),
    );
    if (found !== undefined && atOrAbove(found.headLevel, mode.baseHead)) {
      if (found.txCbor === undefined) {
        sendJson(res, 410, {
          error: "Transaction is final and its body is no longer kept",
          headerHash: found.headerHash.toString("hex"),
          blockTime: new Date(found.blockTimeMs).toISOString(),
          headLevel: found.headLevel,
        });
        return true;
      }
      sendJson(res, 200, {
        tx: found.txCbor.toString("hex"),
        headerHash: found.headerHash.toString("hex"),
        blockTime: new Date(found.blockTimeMs).toISOString(),
        headLevel: found.headLevel,
      });
      return true;
    }
    if (mode.soft) {
      const soft = mode.soft.overlay.getSoftTx(txHash);
      if (soft !== undefined) {
        sendJson(res, 200, {
          tx: soft.txCbor.toString("hex"),
          headerHash: null,
          blockTime: null,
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
      sendJson(res, mode.status, mode.body);
      return true;
    }
    const [entry] = projection.readAtTip(mode.soft?.parent, (base) =>
      txStatusEntries(base, mode, softOverlay, [txHash]),
    );
    sendJson(res, entry!.status === "not_found" ? 404 : 200, entry);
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
    let parsedBody: unknown;
    try {
      parsedBody = await ctx.readBoundedJson(req);
    } catch (error) {
      sendJson(res, ctx.isBodyTooLarge(error) ? 413 : 400, {
        error: "Request body must be valid JSON.",
      });
      return true;
    }
    const mode = resolveHeadMode(head, softOverlay);
    if (!mode.ok) {
      sendJson(res, mode.status, mode.body);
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
    const hashes: Buffer[] = [];
    for (const hash of txHashes) {
      const parsed = parseFixedHexParam(hash, 32);
      if (!parsed) {
        sendJson(res, 400, { error: "Invalid transaction hash" });
        return true;
      }
      hashes.push(parsed);
    }
    const results = projection.readAtTip(mode.soft?.parent, (base) =>
      txStatusEntries(base, mode, softOverlay, hashes),
    );
    sendJson(res, 200, { results });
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
    if (!projection.archive) {
      sendJson(res, 501, {
        error:
          "This node keeps no transaction history; start it with --archive",
      });
      return true;
    }
    const rawAddress = params.get("address");
    const rawHash = params.get("header_hash");
    if (rawAddress !== null && rawHash !== null) {
      sendJson(res, 400, {
        error: "Ask for the transactions of an address or of a block, not both",
      });
      return true;
    }
    const headerHash = parseFixedHexParam(rawHash, 28);
    if (rawHash !== null && headerHash === null) {
      sendJson(res, 400, { error: "Invalid block hash" });
      return true;
    }
    let address: string | undefined;
    let page: ReadPage;
    let after: TxCursor | undefined;
    try {
      address = rawAddress === null ? undefined : parseAddressParam(rawAddress);
      page = parseReadPage(params, TX_CURSOR_BYTES);
      after =
        page.cursor === undefined ? undefined : decodeTxCursor(page.cursor);
    } catch {
      sendJson(res, 400, { error: "Invalid address or page" });
      return true;
    }
    const encoded = encodeReadPage(
      listTxs(
        ctx,
        headerHash !== null
          ? { headerHash }
          : address === undefined
            ? undefined
            : { address },
        after,
        page.limit,
      ),
      page,
      encodeTxCursor,
      ({ txId, txCbor, forced, block }) => ({
        txId: txId.toString("hex"),
        tx: txCbor.toString("hex"),
        forced,
        headerHash: block?.headerHash.toString("hex") ?? null,
        blockTime:
          block === undefined
            ? null
            : new Date(block.blockTimeMs).toISOString(),
        headLevel: block?.headLevel ?? "soft",
      }),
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
