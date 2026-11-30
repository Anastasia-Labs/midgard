import * as SDK from "@al-ft/midgard-sdk/core";
import { HttpServerRequest, HttpServerResponse } from "@effect/platform";
import { ParsedSearchParams } from "@effect/platform/HttpServerRequest";
import { Effect, Option } from "effect";

import { publicTxCborByHash } from "../../database/http-read-lookups.js";
import {
  type HttpTxStatusFacts,
  readHttpTxStatusFactsBatch,
} from "../../database/http-tx-status-facts.js";
import { AdmissionWriter } from "../../services/admission-writer.validate-options.js";
import { publicReadDataLimitResponse } from "../listen-http-read.js";
import {
  includePrivateHttpDiagnosticDetails,
  publicTxStatusPresentation,
} from "../listen-public-error-presentation.js";
import { failWith500 } from "../listen-response.js";
import { resolveTxStatus } from "../tx-status.js";
import {
  readTxStatusMergeEvidence,
  type TxStatusMergeEvidence,
} from "../tx-status-merge-evidence.js";
import { parseFixedHexParam } from "./parameters.js";
import { TX_ENDPOINT, TX_STATUS_ENDPOINT } from "./routes.js";

const needsMergeEvidence = (facts: HttpTxStatusFacts): boolean =>
  facts.in_immutable ||
  facts.mempool_included_by_not_null ||
  facts.processed_mempool_included_by_not_null ||
  facts.in_foreign_inclusions;

const resolveFromFacts = (
  txIdHex: string,
  facts: HttpTxStatusFacts,
  admissionFallback: "queued" | null,
  headerEvidence?: TxStatusMergeEvidence,
) =>
  resolveTxStatus({
    txIdHex,
    ...(headerEvidence === undefined ? {} : headerEvidence),
    rejection:
      facts.reject_code !== null && facts.created_at !== null
        ? {
            rejectCode: facts.reject_code,
            rejectDetail: facts.reject_detail,
            createdAtIso: facts.created_at.toISOString(),
          }
        : null,
    admissionStatus: facts.admission_status ?? admissionFallback,
    inImmutable: facts.in_immutable,
    inMempool: facts.in_mempool,
    inProcessedMempool: facts.in_processed_mempool,
  });

/**
 * `GET /tx`: returns the CBOR for a known tx hash from mempool or immutable
 * storage.
 */
export const getTxHandler = Effect.gen(function* () {
  const params = yield* ParsedSearchParams;
  const txHashParam = params["tx_hash"];
  const txHashBytes = parseFixedHexParam(txHashParam, 32);
  if (txHashBytes === null) {
    yield* Effect.logInfo(`GET /${TX_ENDPOINT} - Invalid transaction hash`);
    return yield* HttpServerResponse.json(
      { error: "Invalid transaction hash" },
      { status: 404 },
    );
  }
  const foundCbor = yield* publicTxCborByHash(txHashBytes);
  yield* Effect.logInfo(`GET /${TX_ENDPOINT} - Transaction found`);
  return yield* HttpServerResponse.json({
    tx: SDK.bufferToHex(foundCbor),
  });
}).pipe(
  Effect.catchTag("PublicHttpReadLimitError", publicReadDataLimitResponse),
  Effect.catchTag("HttpBodyError", (e) => failWith500("GET", TX_ENDPOINT, e)),
  Effect.catchTag("DatabaseError", (e) =>
    failWith500(
      "GET",
      TX_ENDPOINT,
      e.cause,
      `db failure with table ${e.table}`,
    ),
  ),
);

/**
 * `GET /tx-status`: resolves the node's canonical status for a tx hash.
 */
export const getTxStatusHandler = Effect.gen(function* () {
  const params = yield* ParsedSearchParams;
  const txHashParam = params["tx_hash"];
  const txHashBytes = parseFixedHexParam(txHashParam, 32);
  if (txHashBytes === null) {
    return yield* HttpServerResponse.json(
      { error: "Invalid transaction hash" },
      { status: 400 },
    );
  }

  // A tx the admission writer still holds has no row yet: it is queued.
  // Checked before the database read, so an acknowledged tx never reads as
  // not_found while its write is pending.
  const writer = yield* Effect.serviceOption(AdmissionWriter);
  if (
    Option.isSome(writer) &&
    writer.value.pendingSince(txHashBytes) !== undefined
  ) {
    return yield* HttpServerResponse.json(
      publicTxStatusPresentation(
        resolveTxStatus({
          txIdHex: txHashParam as string,
          rejection: null,
          admissionStatus: "queued",
          inImmutable: false,
          inMempool: false,
          inProcessedMempool: false,
        }),
      ),
    );
  }
  const [facts] = yield* readHttpTxStatusFactsBatch(
    [txHashBytes],
    includePrivateHttpDiagnosticDetails(),
  );
  const headerEvidence = needsMergeEvidence(facts!)
    ? (yield* readTxStatusMergeEvidence([txHashBytes])).get(
        txHashBytes.toString("hex"),
      )
    : undefined;
  const resolved = resolveFromFacts(
    txHashParam as string,
    facts!,
    null,
    headerEvidence,
  );

  if (resolved.status === "not_found") {
    return yield* HttpServerResponse.json(
      publicTxStatusPresentation(resolved),
      { status: 404 },
    );
  }

  return yield* HttpServerResponse.json(publicTxStatusPresentation(resolved));
}).pipe(
  Effect.catchTag("HttpBodyError", (e) =>
    failWith500("GET", TX_STATUS_ENDPOINT, e),
  ),
  Effect.catchTag("SqlError", (e) =>
    failWith500(
      "GET",
      TX_STATUS_ENDPOINT,
      e.cause,
      "merge evidence query failed",
    ),
  ),
);

export const postTxStatusBatchHandler = Effect.gen(function* () {
  const request = yield* HttpServerRequest.HttpServerRequest;
  const parsedBody = yield* Effect.either(request.json);
  if (parsedBody._tag === "Left") {
    return yield* HttpServerResponse.json(
      { error: "Request body must be valid JSON." },
      { status: 400 },
    );
  }
  const txHashes = (parsedBody.right as { readonly txHashes?: unknown })
    .txHashes;
  if (
    !Array.isArray(txHashes) ||
    txHashes.some((entry) => typeof entry !== "string")
  ) {
    return yield* HttpServerResponse.json(
      { error: "Request body must include txHashes: string[]." },
      { status: 400 },
    );
  }
  if (txHashes.length === 0 || txHashes.length > 100) {
    return yield* HttpServerResponse.json(
      { error: "txHashes must contain 1 to 100 transaction hashes." },
      { status: 400 },
    );
  }
  const normalized = txHashes.map((txHash) => txHash.toLowerCase());
  const txIdBytes = normalized.map((txHash) => parseFixedHexParam(txHash, 32));
  const invalidIndex = txIdBytes.findIndex((txId) => txId === null);
  if (invalidIndex >= 0) {
    return yield* HttpServerResponse.json(
      { error: "Invalid transaction hash" },
      { status: 400 },
    );
  }
  const txIds = txIdBytes as Buffer[];
  const writer = yield* Effect.serviceOption(AdmissionWriter);
  const pendingTxIds = new Set(
    Option.isSome(writer)
      ? normalized.filter(
          (_, index) => writer.value.pendingSince(txIds[index]!) !== undefined,
        )
      : [],
  );
  const txIdByHex = new Map<string, Buffer>();
  for (let index = 0; index < normalized.length; index += 1) {
    const txHash = normalized[index]!;
    if (!txIdByHex.has(txHash)) txIdByHex.set(txHash, txIds[index]!);
  }
  const factsRows = yield* readHttpTxStatusFactsBatch(
    [...txIdByHex.values()],
    includePrivateHttpDiagnosticDetails(),
  );
  const evidenceIds = factsRows
    .filter(needsMergeEvidence)
    .map((row) => txIdByHex.get(row.tx_hash)!);
  const headerEvidenceByTxId =
    evidenceIds.length > 0
      ? yield* readTxStatusMergeEvidence(evidenceIds)
      : undefined;
  const factsByTxId = new Map(factsRows.map((row) => [row.tx_hash, row]));
  const results = normalized.map((txHash) =>
    resolveFromFacts(
      txHash,
      factsByTxId.get(txHash)!,
      pendingTxIds.has(txHash) ? "queued" : null,
      headerEvidenceByTxId?.get(txHash),
    ),
  );
  return yield* HttpServerResponse.json({
    results: results.map((status) => publicTxStatusPresentation(status)),
  });
}).pipe(
  Effect.catchTag("HttpBodyError", (e) =>
    failWith500("POST", TX_STATUS_ENDPOINT, e),
  ),
  Effect.catchTag("SqlError", (e) =>
    failWith500(
      "POST",
      TX_STATUS_ENDPOINT,
      e.cause,
      "batched transaction status query failed",
    ),
  ),
);
