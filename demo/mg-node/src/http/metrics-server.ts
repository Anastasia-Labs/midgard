import http from "node:http";
import type { AddressInfo } from "node:net";

import { SOFT_FEED_HEAD_INTERVAL_MS } from "@al-ft/midgard-core/soft-feed";

import type { MgNodeSoftOverlay } from "../soft-feed/overlay.js";
import type { MgNodeSyncHealth } from "../sync-health.js";

export type MgNodeMetricsServer = Readonly<{
  address: Readonly<{ host: string; port: number }>;
  close(): Promise<void>;
}>;

const gauge = (name: string, help: string, value: number): string =>
  `# HELP ${name} ${help}\n# TYPE ${name} gauge\n${name} ${value.toString()}\n`;

const feedLive = (overlay: MgNodeSoftOverlay): boolean => {
  const { current, headAgeMs } = overlay.status();
  return (
    current && headAgeMs !== null && headAgeMs <= 3 * SOFT_FEED_HEAD_INTERVAL_MS
  );
};

/** Serves `GET /metrics` on its own listener, so the public port never exposes it. */
export const startMgNodeMetricsServer = async (
  options: Readonly<{
    host: string;
    port: number;
    ready: () => boolean;
    syncHealth: MgNodeSyncHealth;
    softOverlay?: MgNodeSoftOverlay;
  }>,
): Promise<MgNodeMetricsServer> => {
  const { ready, syncHealth, softOverlay } = options;
  const server = http.createServer((req, res) => {
    if (req.method !== "GET" || req.url !== "/metrics") {
      res.writeHead(404).end();
      return;
    }
    const body = [
      gauge("mg_node_ready", "1 when /readyz answers ready.", ready() ? 1 : 0),
      gauge(
        "mg_node_landed_lag_seconds",
        "Seconds since the node last held every valid landed block.",
        syncHealth.lagMs() / 1_000,
      ),
      gauge(
        "mg_node_disputed",
        "1 while the node refuses a landed block.",
        syncHealth.dispute() === undefined ? 0 : 1,
      ),
      ...(softOverlay === undefined
        ? []
        : [
            gauge(
              "mg_node_soft_feed_live",
              "1 while the operator's soft feed is live.",
              feedLive(softOverlay) ? 1 : 0,
            ),
            softOverlay.formatPrometheusMetrics(),
          ]),
    ].join("");
    res
      .writeHead(200, { "content-type": "text/plain; version=0.0.4" })
      .end(body);
  });
  await new Promise<void>((resolve, reject) => {
    server.once("error", reject);
    server.listen(options.port, options.host, () => {
      server.off("error", reject);
      resolve();
    });
  });
  const address = server.address() as AddressInfo;
  return Object.freeze({
    address: { host: address.address, port: address.port },
    close: () =>
      new Promise<void>((resolve, reject) => {
        server.close((error) => (error ? reject(error) : resolve()));
        server.closeAllConnections();
      }),
  });
};
