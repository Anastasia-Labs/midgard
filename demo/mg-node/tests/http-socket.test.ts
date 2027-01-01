import { spawnSync } from "node:child_process";
import {
  existsSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { get } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { afterEach, describe, expect, it } from "vitest";

import { parseMgNodeCliArgs } from "../src/cli-args.js";
import { createMgNodeHttpServer } from "../src/http/server.js";
import { createSyncHealth } from "../src/sync-health.js";

type ServerOptions = Parameters<typeof createMgNodeHttpServer>[0];

const directories: string[] = [];
const servers: ReturnType<typeof createMgNodeHttpServer>[] = [];

afterEach(async () => {
  for (const server of servers.splice(0)) await server.close();
  for (const directory of directories.splice(0))
    rmSync(directory, { recursive: true, force: true });
});

const socketIn = () => {
  const directory = mkdtempSync(join(tmpdir(), "mg-node-socket-"));
  directories.push(directory);
  return join(directory, "read.sock");
};

/** `/healthz` reads no state, so the server needs none here. */
const serverWithoutState = () => {
  const server = createMgNodeHttpServer({
    syncHealth: createSyncHealth(),
    protocolInfo: {
      protocolParams: async () => ({
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        minFeeA: 0n,
        minFeeB: 0n,
      }),
    },
    edgePreCheck: false,
  } as unknown as ServerOptions);
  servers.push(server);
  return server;
};

const status = (socketPath: string) =>
  new Promise<number | undefined>((resolve, reject) => {
    get(
      { socketPath, path: "/healthz", headers: { connection: "close" } },
      (response) => {
        response.resume();
        resolve(response.statusCode);
      },
    ).on("error", reject);
  });

describe("mg-node HTTP on a Unix socket", () => {
  it("replaces the socket a killed node left behind and admits only its owner and group", async () => {
    const path = socketIn();
    // A process that exits without closing its server leaves its socket file.
    spawnSync(process.execPath, [
      "-e",
      `require("node:net").createServer().listen(${JSON.stringify(path)}, () => process.kill(process.pid, "SIGKILL"))`,
    ]);
    expect(existsSync(path)).toBe(true);

    await serverWithoutState().listenSocket(path);

    expect(await status(path)).toBe(200);
    expect(statSync(path).mode & 0o777).toBe(0o660);
  });

  it("refuses to replace a file that is not a socket", async () => {
    const path = socketIn();
    writeFileSync(path, "keep me");

    await expect(serverWithoutState().listenSocket(path)).rejects.toThrow(
      "exists and is not a socket",
    );
    expect(readFileSync(path, "utf8")).toBe("keep me");
  });

  it("takes the socket path from --http-socket", () => {
    expect(
      parseMgNodeCliArgs([
        "--manifest",
        "m.json",
        "--http-socket",
        "/run/a.sock",
      ]).httpSocketPath,
    ).toBe("/run/a.sock");
  });
});
