import { chmodSync, lstatSync, unlinkSync } from "node:fs";
import http, {
  type IncomingMessage,
  type Server,
  type ServerResponse,
} from "node:http";
import type { AddressInfo } from "node:net";

import {
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_SUPPORTED_SCRIPT_LANGUAGES,
} from "@al-ft/midgard-core/codec";
import {
  MIDGARD_CONSENSUS_LIMITS,
  MIDGARD_CONSENSUS_PROFILE,
  MIDGARD_PROTOCOL_INFO_API_VERSION,
} from "@al-ft/midgard-core/consensus-profile";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { PhaseBConfig } from "@al-ft/midgard-validation/types";
import type { Network } from "@lucid-evolution/lucid";

import {
  emptyL1EventsReader,
  type L1EventsReader,
} from "../projection/l1-events.js";
import {
  type HistoricalLedgerStore,
  type MgNodeProjectionReadView,
  ProjectionTipChangedError,
} from "../projection/reader.js";
import { formatSoftHeadHeader } from "../soft-feed/overlay.helpers.js";
import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";
import {
  createDefaultEdgeStatelessPreCheck,
  type EdgeStatelessPreCheck,
} from "../submit/edge-precheck.js";
import type { MultiOperatorSubmitRouter } from "../submit/router.js";
import { formatLandedHead, type MgNodeSyncHealth } from "../sync-health.js";
import {
  createLocalTxEvaluator,
  MAX_EVALUATE_JSON_BODY_BYTES,
} from "./evaluate.js";
import {
  type MgNodeHeadParam,
  parseHeadParam,
  PublicReadDataLimitError,
} from "./params.js";
import { handleReadRoute } from "./routes-read.js";
import {
  handleBatchSubmitRoute,
  handleSingleSubmitRoute,
} from "./routes-submit.js";

export const PUBLIC_CORS_HEADERS: Readonly<Record<string, string>> = {
  "access-control-allow-origin": "*",
  "access-control-expose-headers":
    "Retry-After, X-Midgard-Soft-Head, X-Midgard-Landed-Head",
};

const ROUTE_METHODS: Readonly<Record<string, readonly string[]>> = {
  "/healthz": ["GET"],
  "/readyz": ["GET"],
  "/protocol-info": ["GET"],
  "/utxos": ["GET", "POST"],
  "/utxo": ["GET"],
  "/blocks": ["GET"],
  "/block": ["GET"],
  "/tx": ["GET"],
  "/tx-status": ["GET", "POST"],
  "/deposit-status": ["GET"],
  "/withdrawal-status": ["GET"],
  "/bridged-policies": ["GET"],
  "/txs": ["GET"],
  "/tx/evaluate": ["POST"],
  "/submit": ["POST"],
  "/submit/batch": ["POST"],
};

const MAX_JSON_BODY_BYTES = 128 * 1024;
const MAX_SUBMIT_BODY_BYTES =
  MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes + 64 * 1024;

export type MgNodeProtocolInfoConfig = Readonly<{
  hubOraclePolicyId: string;
  network: Network;
  minFeeA: bigint;
  minFeeB: bigint;
  maxSubmitTxCborBytes: number;
  currentSlot: () => number | bigint;
}>;

export type MgNodeReadinessCheck = () => Promise<
  Readonly<{ ready: boolean; reasons?: readonly string[] }>
>;

export type MgNodeHttpServerOptions = Readonly<{
  projection: MgNodeProjectionReadView;
  softOverlay?: MgNodeSoftOverlay;
  ledgerStore?: HistoricalLedgerStore;
  l1Events?: L1EventsReader;
  l1SlotConfig: L1SlotConfig;
  protocolInfo: MgNodeProtocolInfoConfig;
  submitRouter: MultiOperatorSubmitRouter;
  /** Optional reverse-proxy IP/CIDR allowlist for X-Forwarded-For / X-Real-IP / X-Midgard-Client-IP. */
  trustedProxyPeers?: readonly string[];
  /** Pluggable stateless edge pre-check (defaults to canonical CBOR + signature + fee pre-check; pass `false` to disable). */
  edgePreCheck?: EdgeStatelessPreCheck | false;
  readiness?: MgNodeReadinessCheck;
  syncHealth?: MgNodeSyncHealth;
  maxEvaluateConcurrency?: number;
  evaluateCekVerdict?: NonNullable<PhaseBConfig["evaluateCekVerdict"]>;
}>;

export type MgNodeHttpServer = Readonly<{
  server: Server;
  listen(port: number, host?: string): Promise<{ host: string; port: number }>;
  listenSocket(socketPath: string): Promise<{ socketPath: string }>;
  close(): Promise<void>;
}>;

class BodyTooLargeError extends Error {}

const readBoundedBody = (
  req: IncomingMessage,
  maxBytes: number,
): Promise<Buffer> =>
  new Promise((resolve, reject) => {
    const contentLength = req.headers["content-length"];
    if (contentLength !== undefined) {
      const declared = Number(contentLength);
      if (!Number.isSafeInteger(declared) || declared < 0) {
        reject(new Error("Invalid Content-Length"));
        return;
      }
      if (declared > maxBytes) {
        reject(new BodyTooLargeError("Request body exceeds maximum size"));
        return;
      }
    }
    const chunks: Buffer[] = [];
    let total = 0;
    let settled = false;
    const cleanup = () => {
      req.off("data", onData);
      req.off("end", onEnd);
      req.off("error", onError);
    };
    const onData = (chunk: Buffer) => {
      if (settled) return;
      total += chunk.length;
      if (total > maxBytes) {
        settled = true;
        cleanup();
        req.destroy();
        reject(new BodyTooLargeError("Request body exceeds maximum size"));
        return;
      }
      chunks.push(chunk);
    };
    const onEnd = () => {
      if (settled) return;
      settled = true;
      cleanup();
      resolve(Buffer.concat(chunks, total));
    };
    const onError = (error: Error) => {
      if (settled) return;
      settled = true;
      cleanup();
      reject(error);
    };
    req.on("data", onData);
    req.once("end", onEnd);
    req.once("error", onError);
  });

const sendJson = (
  res: ServerResponse,
  status: number,
  body: unknown,
  extraHeaders?: Readonly<Record<string, string>>,
): void => {
  if (res.headersSent || res.destroyed) return;
  const payload = JSON.stringify(body);
  res.writeHead(status, {
    "content-type": "application/json",
    "content-length": Buffer.byteLength(payload).toString(),
    ...PUBLIC_CORS_HEADERS,
    ...extraHeaders,
  });
  res.end(payload);
};

const sendRaw = (
  res: ServerResponse,
  status: number,
  bodyText: string,
  contentType: string,
  extraHeaders?: Readonly<Record<string, string>>,
): void => {
  if (res.headersSent || res.destroyed) return;
  res.writeHead(status, {
    "content-type": contentType,
    "content-length": Buffer.byteLength(bodyText).toString(),
    ...PUBLIC_CORS_HEADERS,
    ...extraHeaders,
  });
  res.end(bodyText);
};

const encodeProtocolInfoJson = (cfg: MgNodeProtocolInfoConfig) => ({
  apiVersion: MIDGARD_PROTOCOL_INFO_API_VERSION,
  network: cfg.network,
  midgardNativeTxVersion: Number(MIDGARD_NATIVE_TX_VERSION) as 1,
  currentSlot: BigInt(cfg.currentSlot()).toString(10),
  consensusProfile: MIDGARD_CONSENSUS_PROFILE,
  hubOraclePolicyId: cfg.hubOraclePolicyId,
  supportedScriptLanguages: MIDGARD_SUPPORTED_SCRIPT_LANGUAGES,
  protocolFeeParameters: {
    minFeeA: cfg.minFeeA.toString(10),
    minFeeB: cfg.minFeeB.toString(10),
  },
  submissionLimits: {
    maxSubmitTxCborBytes: cfg.maxSubmitTxCborBytes,
  },
  validation: {
    strictnessProfile: "phase1_midgard",
    localValidationIsAuthoritative: false as const,
  },
});

/**
 * Keyless public HTTP RPC server for `mg-node`.
 */
export const createMgNodeHttpServer = (
  options: MgNodeHttpServerOptions,
): MgNodeHttpServer => {
  const {
    projection,
    softOverlay,
    ledgerStore,
    protocolInfo,
    submitRouter,
    syncHealth,
  } = options;
  const trustedProxyPeers = options.trustedProxyPeers ?? [];
  const l1Events = options.l1Events ?? emptyL1EventsReader;
  const edgePreCheck: EdgeStatelessPreCheck | undefined =
    options.edgePreCheck === false
      ? undefined
      : (options.edgePreCheck ??
        createDefaultEdgeStatelessPreCheck({
          expectedNetworkId: protocolInfo.network === "Mainnet" ? 1n : 0n,
          minFeeA: protocolInfo.minFeeA,
          minFeeB: protocolInfo.minFeeB,
          maxSubmitTxCborBytes: protocolInfo.maxSubmitTxCborBytes,
          l1SlotConfig: options.l1SlotConfig,
        }));
  const evaluator = createLocalTxEvaluator({
    projection,
    softOverlay,
    ledgerStore,
    expectedNetworkId: protocolInfo.network === "Mainnet" ? 1n : 0n,
    l1SlotConfig: options.l1SlotConfig,
    maxConcurrency: options.maxEvaluateConcurrency,
    evaluateCekVerdict: options.evaluateCekVerdict,
  });

  const readCtx = {
    projection,
    softOverlay,
    ledgerStore,
    l1Events,
    readBoundedJson: async (req: IncomingMessage): Promise<unknown> => {
      const raw = await readBoundedBody(req, MAX_JSON_BODY_BYTES);
      return JSON.parse(raw.toString("utf8")) as unknown;
    },
    sendJson,
    sendRawJson: (res: ServerResponse, status: number, bodyJson: string) =>
      sendRaw(res, status, bodyJson, "application/json"),
    isBodyTooLarge: (error: unknown) => error instanceof BodyTooLargeError,
  };

  const submitCtx = {
    maxSubmitBodyBytes: MAX_SUBMIT_BODY_BYTES,
    trustedProxyPeers,
    submitRouter,
    ...(edgePreCheck === undefined ? {} : { edgePreCheck }),
    readBoundedBody,
    isBodyTooLarge: (error: unknown) => error instanceof BodyTooLargeError,
    sendJson,
    sendRaw,
  };

  const handleRequest = async (
    req: IncomingMessage,
    res: ServerResponse,
  ): Promise<void> => {
    const method = (req.method ?? "GET").toUpperCase();
    if (softOverlay !== undefined) {
      res.setHeader(
        "x-midgard-soft-head",
        formatSoftHeadHeader(softOverlay.status()),
      );
    }
    if (syncHealth !== undefined) {
      res.setHeader("x-midgard-landed-head", formatLandedHead(syncHealth));
    }
    let url: URL;
    try {
      url = new URL(req.url ?? "/", "http://127.0.0.1");
    } catch {
      sendJson(res, 400, { error: "Invalid request URL" });
      return;
    }
    const pathname = url.pathname;
    const params = url.searchParams;

    if (method === "OPTIONS") {
      const allowed = ROUTE_METHODS[pathname];
      if (allowed === undefined) {
        sendJson(res, 404, { error: "Not found" });
        return;
      }
      res.writeHead(204, {
        "access-control-allow-origin": "*",
        "access-control-allow-methods": [...allowed, "OPTIONS"].join(", "),
        "access-control-allow-headers":
          pathname === "/submit/batch"
            ? "Content-Type, Content-Encoding"
            : "Content-Type",
        "access-control-max-age": "86400",
      });
      res.end();
      return;
    }

    if (method === "GET" && pathname === "/healthz") {
      sendJson(res, 200, { status: "ok", now: new Date().toISOString() });
      return;
    }

    if (method === "GET" && pathname === "/readyz") {
      const tip = projection.tip();
      const extra =
        options.readiness === undefined
          ? { ready: tip !== undefined }
          : await options.readiness();
      // The feed's state is reported, never gated on: every node hears the
      // same operator, so gating would take them all out of rotation at once.
      const lag = syncHealth?.notReadyReason();
      const ready = extra.ready && lag === undefined && tip !== undefined;
      const reasons = [...(extra.reasons ?? []), ...(lag ? [lag] : [])];
      const disputed = syncHealth?.dispute();
      sendJson(res, ready ? 200 : 503, {
        status: ready ? "ready" : "not_ready",
        ...(softOverlay === undefined
          ? {}
          : { softHead: softOverlay.status() }),
        ...(tip === undefined ? {} : { head: tip }),
        ...(disputed === undefined ? {} : { disputed }),
        ...(reasons.length === 0 ? {} : { reasons }),
      });
      return;
    }

    if (method === "GET" && pathname === "/protocol-info") {
      sendJson(res, 200, encodeProtocolInfoJson(protocolInfo));
      return;
    }

    if (await handleReadRoute(method, pathname, params, req, res, readCtx)) {
      return;
    }

    if (method === "POST" && pathname === "/tx/evaluate") {
      let head: MgNodeHeadParam | undefined;
      try {
        head = parseHeadParam(params);
      } catch {
        sendJson(res, 400, { error: "Invalid head parameter" });
        return;
      }
      const checked = evaluator.precheck({
        contentType: req.headers["content-type"],
        head,
      });
      if (!checked.ok) {
        sendJson(
          res,
          checked.response.status,
          checked.response.body,
          checked.response.headers,
        );
        return;
      }
      const maxBytes =
        checked.mediaType === "application/json"
          ? MAX_EVALUATE_JSON_BODY_BYTES
          : MAX_SUBMIT_BODY_BYTES;
      let body: Buffer;
      try {
        body = await readBoundedBody(req, maxBytes);
      } catch (error) {
        sendJson(res, error instanceof BodyTooLargeError ? 413 : 400, {
          error:
            error instanceof BodyTooLargeError
              ? "Request body exceeded the bounded read"
              : "Invalid Content-Length",
        });
        return;
      }
      const evaluated = await evaluator.evaluatePrechecked(
        checked.mediaType,
        body,
        checked.mode,
      );
      sendJson(res, evaluated.status, evaluated.body, evaluated.headers);
      return;
    }

    if (method === "POST" && pathname === "/submit") {
      await handleSingleSubmitRoute(req, res, submitCtx);
      return;
    }

    if (method === "POST" && pathname === "/submit/batch") {
      await handleBatchSubmitRoute(req, res, submitCtx);
      return;
    }

    if (ROUTE_METHODS[pathname] !== undefined) {
      sendJson(res, 405, { error: "Method not allowed" });
      return;
    }
    sendJson(res, 404, { error: "Not found" });
  };

  const server = http.createServer((req, res) => {
    void handleRequest(req, res).catch((error: unknown) => {
      if (error instanceof ProjectionTipChangedError) {
        sendJson(res, 503, { error: "Soft head is not current" });
        return;
      }
      if (error instanceof PublicReadDataLimitError) {
        sendJson(res, 413, { error: "E_HTTP_READ_DATA_LIMIT" });
        return;
      }
      sendJson(res, 500, {
        error: "Request could not be completed",
        error_code: "E_HTTP_INTERNAL",
      });
    });
  });

  return Object.freeze({
    server,
    listen: (port: number, host = "127.0.0.1") =>
      new Promise<{ host: string; port: number }>((resolve, reject) => {
        server.once("error", reject);
        server.listen(port, host, () => {
          server.off("error", reject);
          const addr = server.address() as AddressInfo;
          resolve({ host: addr.address, port: addr.port });
        });
      }),
    /**
     * Listens on a Unix socket, for a reverse proxy on the same host. Replaces
     * a socket a killed node left behind; refuses any other file at the path.
     */
    listenSocket: (socketPath: string) =>
      new Promise<{ socketPath: string }>((resolve, reject) => {
        const existing = lstatSync(socketPath, { throwIfNoEntry: false });
        if (existing !== undefined) {
          if (!existing.isSocket())
            throw new Error(`${socketPath} exists and is not a socket`);
          unlinkSync(socketPath);
        }
        // Longer than the proxy keeps an idle connection, so the proxy closes
        // first and never sends on one this server is closing.
        server.keepAliveTimeout = 65_000;
        server.once("error", reject);
        server.listen(socketPath, () => {
          server.off("error", reject);
          chmodSync(socketPath, 0o660);
          resolve({ socketPath });
        });
      }),
    close: () =>
      new Promise<void>((resolve, reject) => {
        if (!server.listening) {
          resolve();
          return;
        }
        server.close((error) => (error ? reject(error) : resolve()));
      }),
  });
};
