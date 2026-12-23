import { mkdirSync, mkdtempSync, writeFileSync } from "node:fs";
import { type Server } from "node:http";
import { type AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach } from "vitest";

import { createAppServer } from "../../src/server/app-server.js";
import { loadSite } from "../../src/server/site.js";
import { type AppConfig } from "../../src/shared/api.js";

const testConfig: AppConfig = {
  network: "Preprod",
  nodeUrl: "https://node.example.org",
  walletUrl: "https://wallet.example.org",
  explorerUrl: "https://explorer.example.org",
  hubOraclePolicyId: "ab".repeat(28),
  faucet: null,
};

const siteDirectory = () => {
  const directory = mkdtempSync(join(tmpdir(), "midgard-app-site-"));
  mkdirSync(join(directory, "assets"));
  writeFileSync(
    join(directory, "index.html"),
    "<!doctype html><html><head></head><body></body></html>",
  );
  writeFileSync(join(directory, "assets", "app-1a2b.js"), "export {};");
  return directory;
};

type Request = {
  readonly body?: unknown;
  readonly headers?: Readonly<Record<string, string>>;
};

const servers: Server[] = [];
afterEach(() => {
  for (const server of servers.splice(0)) server.close();
});

/** The running server on a loopback port, closed when the test ends. */
export const startServer = async ({
  behindIngress = false,
  faucet = null,
  network = testConfig.network,
}: {
  readonly behindIngress?: boolean;
  readonly faucet?: Parameters<typeof createAppServer>[0]["faucet"];
  readonly network?: string;
} = {}) => {
  const server = createAppServer({
    site: await loadSite(siteDirectory(), { ...testConfig, network }),
    nodeUrl: testConfig.nodeUrl,
    behindIngress,
    faucet,
    status: async () => ({ cardano: { ok: false } }),
  });
  servers.push(server);
  await new Promise<void>((resolve) => {
    server.listen(0, "127.0.0.1", resolve);
  });
  const { port } = server.address() as AddressInfo;
  const request = async (path: string, { body, headers }: Request = {}) => {
    const response = await fetch(`http://127.0.0.1:${port.toString()}${path}`, {
      headers: { "Content-Type": "application/json", ...headers },
      ...(body === undefined
        ? {}
        : {
            method: "POST",
            body: typeof body === "string" ? body : JSON.stringify(body),
          }),
    });
    return {
      status: response.status,
      headers: response.headers,
      text: await response.text(),
    };
  };
  const post = async (path: string, body: unknown, headers = {}) => {
    const { status, text } = await request(path, { body, headers });
    return { status, body: JSON.parse(text) as Record<string, unknown> };
  };
  return { port, request, post };
};
