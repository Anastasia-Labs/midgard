import { createHash } from "node:crypto";

import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { HttpServerResponse } from "@effect/platform";
import { ParsedSearchParams } from "@effect/platform/HttpServerRequest";
import { Effect, Ref } from "effect";

import { MempoolDB } from "../../database/index.js";
import { l1NowUnixTimeMs } from "../../l1-heads.js";
import { Globals } from "../../services/globals.globals.js";
import { readLandedStateQueuePage } from "../../services/landed-state-queue.js";
import { Lucid } from "../../services/lucid.js";
import { MidgardContracts } from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
import { PendingPool } from "../../services/pending-pool.js";
import {
  operatorStatusCommand,
  parseOperatorKeyHashOption,
} from "../../transactions/operators/commands.js";
import {
  classifyOldestQueuedBlockReadiness,
  mergeMaturityWindow,
  planMergePreflight,
} from "../../transactions/state-queue/merge-readiness.js";
import { canSignForPaymentKeyHash } from "../../transactions/utils.wallet-view.js";
import { SerializedStateQueueUTxO } from "../../workers/utils/commit-block-header.js";
import {
  internalError500,
  stateQueueUnavailable500,
} from "../listen-response.js";
import { parseReadPage } from "../listen-state-queue-page.js";
import { OPERATOR_STATUS_ENDPOINT } from "./routes.js";

/**
 * `GET /stateQueue`: logs and returns the current ordered state-queue headers.
 */
export const getStateQueueHandler = Effect.gen(function* () {
  const params = yield* ParsedSearchParams;
  const requestPage = yield* Effect.try(() => parseReadPage(params, 60)).pipe(
    Effect.either,
  );
  if (requestPage._tag === "Left")
    return yield* HttpServerResponse.json(
      { error: "Invalid page" },
      { status: 400 },
    );
  const lucid = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const page = requestPage.right;
  const cursorDigest = page.cursor?.subarray(0, 32);
  const cursorHeaderHex = page.cursor?.subarray(32).toString("hex");
  // The landed queue, paged in O(limit) over `node_l1_state_queue_outputs`.
  // An unhealthy queue is still drawn, as far as its walk reached, with its
  // reason: reads keep serving.
  const read = yield* readLandedStateQueuePage(contracts.stateQueue, {
    limit: page.limit,
    ...(cursorHeaderHex === undefined ? {} : { cursorHeaderHex }),
  });
  if (read.kind === "cursor_stale") {
    return yield* HttpServerResponse.json(
      {
        error: "State queue cursor is invalid or its view changed",
        error_code: "E_HTTP_CURSOR_STALE",
      },
      { status: 409 },
    );
  }
  if (read.kind !== "ok") {
    return yield* Effect.fail(
      new SDKStateQueue.StateQueueError({
        message: "The landed state queue is unavailable",
        cause: `${read.kind}: ${read.detail}`,
      }),
    );
  }
  const viewDigest = createHash("sha256")
    .update(
      JSON.stringify({
        generation: read.view.generation,
        point: read.view.point,
      }),
    )
    .digest();
  if (cursorDigest !== undefined && !cursorDigest.equals(viewDigest)) {
    return yield* HttpServerResponse.json(
      {
        error: "State queue cursor is invalid or its view changed",
        error_code: "E_HTTP_CURSOR_STALE",
      },
      { status: 409 },
    );
  }
  const nextCursor =
    read.hasMore && read.headers.length > 0
      ? Buffer.concat([
          viewDigest,
          Buffer.from(read.headers.at(-1)!, "hex"),
        ]).toString("hex")
      : null;
  const pendingPoolTxs = BigInt((yield* PendingPool).size().txs);
  const mempoolTxCount = yield* MempoolDB.retrieveTxCount;
  const mergeReadiness = planMergePreflight({
    queueLength: read.headerCount,
  });
  const oldestBlock = read.oldestBlock;
  const oldestBlockReadiness =
    oldestBlock === null
      ? null
      : yield* Effect.gen(function* () {
          const stateQueueNode =
            yield* SDK.getStateQueueNodeFromStateQueueDatum(
              oldestBlock.element.datum,
            );
          const mergeLucid = lucid.mergeApi ?? lucid.api;
          const isBlockProducer = yield* canSignForPaymentKeyHash(
            mergeLucid,
            stateQueueNode.header.operatorVkey,
          );
          const maturity = mergeMaturityWindow(
            lucid.api,
            Number(stateQueueNode.block_time),
            { isBlockProducer },
          );
          return classifyOldestQueuedBlockReadiness({
            headerHash: oldestBlock.headerHash,
            currentDaChallenge: stateQueueNode.availability_challenge,
            provenFraud: stateQueueNode.proven_fraud,
            readyAfterUnixTime: maturity.readyAfterUnixTime,
            // Maturity at the L1 `slotNow`, as the merge fiber judges it.
            nowUnixTime: yield* l1NowUnixTimeMs(lucid.api),
          });
        });
  yield* Effect.logInfo("State queue read", {
    headerCount: read.headerCount,
    returnedCount: read.headers.length,
  });
  return yield* HttpServerResponse.json({
    headers: read.headers,
    nextCursor,
    headerCount: read.headerCount,
    landedQueue: {
      healthy: read.healthy,
      reason: read.reason,
      detail: read.detail,
      generation: read.view.generation,
      slot: read.view.point.slot,
    },
    mergeReadiness: {
      ...mergeReadiness,
      pendingPoolTxs: pendingPoolTxs.toString(),
      mempoolTxCount: mempoolTxCount.toString(),
      oldestBlock: oldestBlockReadiness,
    },
  });
}).pipe(
  Effect.catchTags({
    HttpBodyError: () => internalError500,
    DataCoercionError: () => internalError500,
    DatabaseError: () => internalError500,
    StateQueueError: () => stateQueueUnavailable500,
  }),
);

/**
 * `GET /operator/status[?operatorKeyHash=<hex>]` (admin): the same report as
 * the `operator-status` CLI verb, for the operator wallet's key by default.
 */
export const getOperatorStatusHandler = Effect.gen(function* () {
  const params = yield* ParsedSearchParams;
  const rawKey = params["operatorKeyHash"];
  let operatorKeyHash: string | undefined;
  if (rawKey !== undefined) {
    if (typeof rawKey !== "string") {
      return yield* HttpServerResponse.json(
        { error: "operatorKeyHash must be a single hex string" },
        { status: 400 },
      );
    }
    try {
      operatorKeyHash = parseOperatorKeyHashOption(rawKey);
    } catch {
      return yield* HttpServerResponse.json(
        { error: "Invalid request" },
        { status: 400 },
      );
    }
  }
  const report = yield* operatorStatusCommand({ operatorKeyHash }).pipe(
    Effect.either,
  );
  if (report._tag === "Left") {
    yield* Effect.logWarning(
      `GET /${OPERATOR_STATUS_ENDPOINT} failed: ${"Operator status is unavailable"}`,
    );
    return yield* HttpServerResponse.json(
      { error: "Operator status is unavailable" },
      { status: 500 },
    );
  }
  return yield* HttpServerResponse.json(report.right);
});

export const getLogGlobalsHandler = Effect.gen(function* () {
  yield* Effect.logInfo(`✍  Logging global variables...`);
  const globals = yield* Globals;
  const BLOCKS_IN_QUEUE: number = yield* Ref.get(globals.BLOCKS_IN_QUEUE);
  const COMMIT_WORKER_ACTIVE: boolean = yield* Ref.get(
    globals.COMMIT_WORKER_ACTIVE,
  );
  const COMMIT_PIPELINE_PHASE: string = yield* Ref.get(
    globals.COMMIT_PIPELINE_PHASE,
  );
  const AVAILABLE_CONFIRMED_BLOCK: "" | SerializedStateQueueUTxO =
    yield* Ref.get(globals.AVAILABLE_CONFIRMED_BLOCK);
  const PROCESSED_UNSUBMITTED_TXS_COUNT: number = yield* Ref.get(
    globals.PROCESSED_UNSUBMITTED_TXS_COUNT,
  );
  const PROCESSED_UNSUBMITTED_TXS_SIZE: number = yield* Ref.get(
    globals.PROCESSED_UNSUBMITTED_TXS_SIZE,
  );
  const UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH: string = yield* Ref.get(
    globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH,
  );
  const UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS: number = yield* Ref.get(
    globals.UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS,
  );
  const unconfirmedSubmittedBlockAgeMs =
    UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH === "" ||
    UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS <= 0
      ? 0
      : Date.now() - UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS;
  const HEARTBEAT_BLOCK_COMMITMENT: number = yield* Ref.get(
    globals.HEARTBEAT_BLOCK_COMMITMENT,
  );
  const HEARTBEAT_MERGE: number = yield* Ref.get(globals.HEARTBEAT_MERGE);
  const HEARTBEAT_TX_QUEUE_PROCESSOR: number = yield* Ref.get(
    globals.HEARTBEAT_TX_QUEUE_PROCESSOR,
  );

  yield* Effect.logInfo(`
  BLOCKS_IN_QUEUE ⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅ ${BLOCKS_IN_QUEUE}
  COMMIT_WORKER_ACTIVE ⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅ ${COMMIT_WORKER_ACTIVE}
  COMMIT_PIPELINE_PHASE ⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅ ${COMMIT_PIPELINE_PHASE}
  AVAILABLE_CONFIRMED_BLOCK ⋅⋅⋅⋅⋅⋅⋅⋅⋅ ${AVAILABLE_CONFIRMED_BLOCK === "" ? "unavailable" : "available"}
  PROCESSED_UNSUBMITTED_TXS_COUNT ⋅⋅⋅ ${PROCESSED_UNSUBMITTED_TXS_COUNT}
  PROCESSED_UNSUBMITTED_TXS_SIZE ⋅⋅⋅⋅ ${PROCESSED_UNSUBMITTED_TXS_SIZE}
  UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH ⋅⋅⋅⋅⋅⋅⋅ ${UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH}
  UNCONFIRMED_SUBMITTED_BLOCK_SINCE ⋅⋅⋅⋅⋅⋅⋅ ${UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS > 0 ? new Date(Number(UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS)).toLocaleString() : "N/A"} (${unconfirmedSubmittedBlockAgeMs}ms)
  HEARTBEAT_BLOCK_COMMITMENT ⋅⋅ ${new Date(Number(HEARTBEAT_BLOCK_COMMITMENT)).toLocaleString()}
  HEARTBEAT_MERGE ⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅⋅ ${new Date(Number(HEARTBEAT_MERGE)).toLocaleString()}
  HEARTBEAT_TX_QUEUE_PROCESSOR ⋅ ${new Date(Number(HEARTBEAT_TX_QUEUE_PROCESSOR)).toLocaleString()}
`);
  return yield* HttpServerResponse.json({
    message: `Global variables logged!`,
  });
}).pipe(Effect.catchTag("HttpBodyError", () => internalError500));
