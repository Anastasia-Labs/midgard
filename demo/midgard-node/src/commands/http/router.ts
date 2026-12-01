import {
  HttpRouter,
  HttpServerRequest,
  HttpServerResponse,
} from "@effect/platform";
import { type HttpBodyError } from "@effect/platform/HttpBody";
import { SqlClient } from "@effect/sql/SqlClient";
import { Effect, Option } from "effect";

import { AdmissionWriter } from "../../services/admission-writer.validate-options.js";
import { BatchSql } from "../../services/database.js";
import { Globals } from "../../services/globals.globals.js";
import { Database, NodeConfig } from "../../services/index.js";
import { type IntentJournal } from "../../services/intent-journal.js";
import { Lucid } from "../../services/lucid.js";
import { MempoolLedgerCache } from "../../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
import { ValidationPool } from "../../services/validation-pool.bundled-worker-exec-argv.js";
import { WriteBehind } from "../../services/write-behind.summarize-write-behind-telemetry.js";
import {
  getAdminSessionHandler,
  withAdminAccess,
} from "../listen-admin-access.js";
import { withHttpIngress } from "../listen-http-ingress.js";
import { failWith500 } from "../listen-response.js";
import { READINESS_ENDPOINT } from "../readiness.js";
import { getCommitEndpoint, getInitHandler } from "./operator-actions.js";
import {
  getLogBlocksDBHandler,
  getLogGlobalsHandler,
  getOperatorStatusHandler,
  getStateQueueHandler,
} from "./operator-inspection.js";
import { getPipelineStatusHandler } from "./pipeline-status.js";
import { getHealthHandler, getProtocolInfoHandler } from "./public-info.js";
import { getReadinessHandler } from "./readiness.js";
import {
  COMMIT_ENDPOINT,
  HEALTH_ENDPOINT,
  INIT_ENDPOINT,
  OPERATOR_STATUS_ENDPOINT,
  PIPELINE_STATUS_ENDPOINT,
  PROTOCOL_INFO_ENDPOINT,
  STATE_QUEUE_ENDPOINT,
} from "./routes.js";

const withOperatorSqlTimeout = <E, R>(
  handler: Effect.Effect<HttpServerResponse.HttpServerResponse, E, R>,
  timeoutMs = 2_000,
): Effect.Effect<HttpServerResponse.HttpServerResponse, E | HttpBodyError, R> =>
  handler.pipe(
    Effect.timeoutOption(timeoutMs),
    Effect.flatMap((result) =>
      Option.isSome(result)
        ? Effect.succeed(result.value)
        : HttpServerResponse.json(
            {
              error: "Operator read capacity is unavailable",
              error_code: "E_HTTP_READ_UNAVAILABLE",
            },
            {
              status: 503,
              headers: { "retry-after": "5", connection: "close" },
            },
          ),
    ),
  );

/**
 * Builds the HTTP router for the `mg-sequencer` command server: every route
 * except `POST /submit`, which the raw handler in `submit.ts` answers.
 */
export const buildListenRouter = (): Effect.Effect<
  HttpServerResponse.HttpServerResponse,
  HttpBodyError,
  | Database
  | AdmissionWriter
  | BatchSql
  | WriteBehind
  | ValidationPool
  | MempoolLedgerCache
  | Lucid
  | NodeConfig
  | MidgardContracts
  | ContractDeploymentIdentity
  | SqlClient
  | HttpServerRequest.HttpServerRequest
  | Globals
  | IntentJournal
> =>
  HttpRouter.empty
    .pipe(
      HttpRouter.get(`/${HEALTH_ENDPOINT}`, getHealthHandler),
      HttpRouter.get(
        `/${READINESS_ENDPOINT}`,
        withOperatorSqlTimeout(getReadinessHandler, 2_000),
      ),
      HttpRouter.get(
        `/${PIPELINE_STATUS_ENDPOINT}`,
        withOperatorSqlTimeout(getPipelineStatusHandler, 2_000),
      ),
      HttpRouter.get(`/${PROTOCOL_INFO_ENDPOINT}`, getProtocolInfoHandler),
    )
    .pipe(
      HttpRouter.post(
        `/${INIT_ENDPOINT}`,
        withAdminAccess(INIT_ENDPOINT, getInitHandler),
      ),
      HttpRouter.post(
        `/${COMMIT_ENDPOINT}`,
        withAdminAccess(COMMIT_ENDPOINT, getCommitEndpoint),
      ),
      HttpRouter.get(
        "/admin/session",
        withAdminAccess("admin/session", getAdminSessionHandler),
      ),
      HttpRouter.get(
        `/${STATE_QUEUE_ENDPOINT}`,
        withAdminAccess(
          STATE_QUEUE_ENDPOINT,
          withOperatorSqlTimeout(getStateQueueHandler, 2_000),
        ),
      ),
      HttpRouter.post(
        `/logBlocksDB`,
        withAdminAccess(
          "logBlocksDB",
          withOperatorSqlTimeout(getLogBlocksDBHandler, 2_000),
        ),
      ),
      HttpRouter.post(
        `/logGlobals`,
        withAdminAccess("logGlobals", getLogGlobalsHandler),
      ),
      HttpRouter.get(
        `/${OPERATOR_STATUS_ENDPOINT}`,
        withAdminAccess(
          OPERATOR_STATUS_ENDPOINT,
          withOperatorSqlTimeout(getOperatorStatusHandler, 10_000),
        ),
      ),
    )
    .pipe(
      Effect.catchAllCause((cause) => failWith500("GET", "router", cause)),
      withHttpIngress,
    );
