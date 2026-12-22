import { mkdirSync, mkdtempSync, writeFileSync } from "node:fs";
import { type Server } from "node:http";
import { type AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach } from "vitest";

import { createAppServer } from "../../src/server/app-server.js";
import { type Bridge } from "../../src/server/bridge.js";
import { loadSite } from "../../src/server/site.js";
import { testConfig } from "./browser-wallet.js";

const unused = async (): Promise<never> => {
  throw new Error("This test moves no funds");
};
const noBridge: Bridge = {
  buildDeposit: unused,
  buildWithdrawal: unused,
  submit: unused,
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
  bridge = noBridge,
  behindIngress = false,
  faucet = null,
  config = testConfig,
}: {
  readonly bridge?: Bridge;
  readonly behindIngress?: boolean;
  readonly faucet?: Parameters<typeof createAppServer>[0]["faucet"];
  readonly config?: Parameters<typeof loadSite>[1];
} = {}) => {
  const server = createAppServer({
    site: await loadSite(siteDirectory(), config),
    nodeUrl: config.nodeUrl,
    behindIngress,
    bridge,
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
