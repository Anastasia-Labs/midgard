import {
  createServer,
  type IncomingMessage,
  type ServerResponse,
} from "node:http";
import type { AddressInfo } from "node:net";

import { jsonBigIntStringReplacer } from "../json.js";
import type { MemberHealthJson } from "../runtime/committee-readiness.js";
import { writeCommitteeMetrics } from "./metrics.js";

/** What `/readyz` serves: whether the node is ready, and why it is not. */
export type CommitteeReadiness = Readonly<{
  ready: boolean;
  reasons: readonly string[];
}>;

export type CommitteeApiServer = {
  readonly listen: (port: number, host: string) => Promise<void>;
  readonly address: () => AddressInfo | string | null;
  readonly close: () => Promise<void>;
};

/**
 * Process liveness for `/healthz`. Unhealthy only when the process cannot
 * recover by itself (its tick loop is wedged), so a supervisor restart is the
 * repair; anything that clears on its own belongs to `/readyz`. `member`
 * carries the member's health numbers either way.
 */
export type CommitteeHealth = (
  | { readonly ok: true }
  | { readonly ok: false; readonly reason: string }
) & { readonly member?: MemberHealthJson };

export const createCommitteeApiServer = ({
  readiness,
  health = () => ({ ok: true }),
  manifest = {},
}: {
  readonly readiness: () => CommitteeReadiness | Promise<CommitteeReadiness>;
  readonly health?: () => CommitteeHealth;
  readonly manifest?: Record<string, unknown>;
}): CommitteeApiServer => {
  const server = createServer((request, response) => {
    try {
      void routeRequest({
        request,
        response,
        readiness,
        health,
        manifest,
      }).catch((error: unknown) => {
        json(response, 500, {
          error: error instanceof Error ? error.message : String(error),
        });
      });
    } catch (error) {
      json(response, 500, {
        error: error instanceof Error ? error.message : String(error),
      });
    }
  });
  return {
    listen: (port, host) =>
      new Promise((resolve) => {
        server.listen(port, host, resolve);
      }),
    address: () => server.address(),
    close: () =>
      new Promise((resolve, reject) => {
        server.close((error) =>
          error === undefined ? resolve() : reject(error),
        );
      }),
  };
};

const routeRequest = ({
  request,
  response,
  readiness,
  health,
  manifest,
}: {
  readonly request: IncomingMessage;
  readonly response: ServerResponse;
  readonly readiness: () => CommitteeReadiness | Promise<CommitteeReadiness>;
  readonly health: () => CommitteeHealth;
  readonly manifest: Record<string, unknown>;
}): Promise<void> => {
  const method = request.method ?? "GET";
  const url = new URL(request.url ?? "/", "http://committee.local");
  if (method === "GET" && url.pathname === "/healthz") {
    const status = health();
    json(response, status.ok ? 200 : 503, status);
    return Promise.resolve();
  }
  if (method === "GET" && url.pathname === "/readyz") {
    return Promise.resolve(readiness()).then((snapshot) => {
      json(response, snapshot.ready ? 200 : 503, snapshot);
    });
  }
  if (method === "GET" && url.pathname === "/metrics") {
    return Promise.resolve(readiness()).then(({ ready }) => {
      writeCommitteeMetrics(response, ready, health().member);
    });
  }
  if (method === "GET" && url.pathname === "/v1/manifest") {
    json(response, 200, manifest);
    return Promise.resolve();
  }
  json(response, 404, { error: "not found" });
  return Promise.resolve();
};

const json = (
  response: ServerResponse,
  statusCode: number,
  body: unknown,
): void => {
  if (response.writableEnded || response.destroyed) {
    return;
  }
  const payload = `${JSON.stringify(body, jsonBigIntStringReplacer)}\n`;
  if (response.headersSent) {
    response.end();
    return;
  }
  response.writeHead(statusCode, { "content-type": "application/json" });
  response.end(payload);
};
