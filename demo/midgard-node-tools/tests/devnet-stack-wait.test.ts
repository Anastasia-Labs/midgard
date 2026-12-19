import { spawn } from "node:child_process";
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { createServer, type Server } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { generateSeedPhrase } from "@lucid-evolution/lucid";
import { afterEach, describe, expect, it, vi } from "vitest";

import type { DeployContext } from "../src/devnet-stack/deploy.js";
import { otherNodeMultiaddrs } from "../src/devnet-stack/further-nodes.js";
import {
  type Identities,
  LIBP2P_IDENTITIES,
  WALLET_ROLES,
} from "../src/devnet-stack/identities.js";
import { Journal } from "../src/devnet-stack/journal.js";
import {
  makeLayout,
  type RunEnv,
  servicePorts,
} from "../src/devnet-stack/layout.js";
import { holdService } from "../src/devnet-stack/service-hold.js";
import {
  roleProcessesFailClosed,
  serviceSpecs,
} from "../src/devnet-stack/services.js";
import { serviceReport, waitForServices } from "../src/devnet-stack/stack.js";
import type { ServiceSpec } from "../src/devnet-stack/supervisor.js";

// These cases exercise ordinary URL waits and start grace, not authenticated
// history readiness. The real history cohort has its own native/FD3 suites.
vi.mock("../src/devnet-stack/watcher.js", () => ({
  watcherServiceSpecs: ({ layout, run }: DeployContext): ServiceSpec[] => {
    const operations = `http://127.0.0.1:${servicePorts(run).watcherOperations}`;
    return [
      {
        name: "watcher",
        command: process.execPath,
        args: [],
        cwd: layout.toolsRoot,
        env: {},
        healthUrl: `${operations}/v1/status`,
        readyUrl: `${operations}/readyz`,
        startGraceMs: 60 * 60_000,
      },
    ];
  },
}));

const dirs: string[] = [];
const pids: number[] = [];
afterEach(() => {
  for (const pid of pids.splice(0))
    try {
      process.kill(pid, "SIGKILL");
    } catch {
      // Already gone.
    }
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
});

const context = (): DeployContext => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-wait-"));
  dirs.push(dir);
  const run: RunEnv = {
    runId: "t",
    composeProject: "p",
    networkMagic: 42,
    ogmiosPort: 22_337,
    kupoPort: 21_442,
    postgresPort: 25_432,
    postgresUser: "u",
    postgresPassword: "pw",
    postgresDatabase: "d",
    cardanoImage: "c",
    postgresImage: "pg",
    // Nothing answers on these ports: every service reads as not running.
    portOffset: 20_000,
  };
  const identities = {
    schemaVersion: "midgard-devnet-identities-v1",
    seeds: Object.fromEntries(
      WALLET_ROLES.map((role) => [role, generateSeedPhrase()]),
    ),
    libp2p: Object.fromEntries(
      LIBP2P_IDENTITIES.map((id) => [id, "00".repeat(32)]),
    ),
    adminApiKey: "k",
    publicReaderPassword: "r",
  } as Identities;
  const artifacts = {
    nativeOwnerBinary: "/bin/o",
    nativeOwnerSha256: "h",
    transportBinary: "/bin/c",
  };
  const layout = makeLayout(dir);
  mkdirSync(layout.state, { recursive: true });
  new Journal(layout.journal).set("l1Origin", {
    origin: { slot: 1, blockHash: "11".repeat(32) },
    nonceTxHash: "00".repeat(32),
    nonceBlock: { slot: 2, blockHash: "22".repeat(32) },
    recordedAt: "2026-09-30T00:00:00.000Z",
  });
  return { layout, run, identities, artifacts };
};

const oneShot = { txHash: "00".repeat(32), outputIndex: 0 };

describe("waitForServices", () => {
  it("watches the supervisor it was handed before that supervisor has written its PID file", async () => {
    const child = spawn(
      process.execPath,
      ["-e", "setInterval(() => {}, 1000)"],
      { stdio: "ignore" },
    );
    pids.push(child.pid!);
    await expect(
      waitForServices(context(), oneShot, 1, { supervisorPid: child.pid! }),
    ).rejects.toThrow(/services not ready/);
  });

  it("fails fast once that supervisor is gone", async () => {
    const child = spawn(process.execPath, ["-e", ""], { stdio: "ignore" });
    await new Promise((resolve) => child.once("exit", resolve));
    await expect(
      waitForServices(context(), oneShot, 60_000, {
        supervisorPid: child.pid!,
      }),
    ).rejects.toThrow(/supervisor is not running/);
  });

  it("fails at once on a held service, naming it and how to start it", async () => {
    const child = spawn(
      process.execPath,
      ["-e", "setInterval(() => {}, 1000)"],
      { stdio: "ignore" },
    );
    pids.push(child.pid!);
    const held = context();
    holdService(join(held.layout.state, "services"), "node");
    await expect(
      waitForServices(held, oneShot, 60_000, { supervisorPid: child.pid! }),
    ).rejects.toThrow(/node is held.*join-node/);
    await expect(
      serviceReport(
        held.layout,
        serviceSpecs(held, oneShot).find((spec) => spec.name === "node")!,
      ),
    ).resolves.toMatchObject({ ready: false, reasons: ["held"] });
  });

  it("fails fast when no supervisor runs at all", async () => {
    await expect(waitForServices(context(), oneShot, 60_000)).rejects.toThrow(
      /supervisor is not running/,
    );
  });
});

describe("the node's start grace", () => {
  it("covers the node's own default startup budget", () => {
    const node = serviceSpecs(context(), oneShot).find(
      (spec) => spec.name === "node",
    )!;
    // Four provider steps retried 120 x 5 s, plus the 15 min first-start ledger scan.
    const startupBudgetMs = 4 * 120 * 5_000 + 15 * 60_000;
    expect(node.startGraceMs).toBeGreaterThanOrEqual(startupBudgetMs);
  });
});

describe("the role processes the stack starts", () => {
  it("carry no Kupo, Ogmios, Blockfrost or tool L1 setting", () => {
    const specs = serviceSpecs(context(), oneShot);
    expect(specs.map((spec) => spec.name)).toContain("node");
    for (const spec of specs)
      expect(
        Object.keys(spec.env).filter((name) =>
          /KUPO|OGMIOS|BLOCKFROST|^L1_ACCESS$|^L1_PROVIDER$/u.test(name),
        ),
      ).toEqual([]);
  });

  it("wires mg-node client-IP forwarding to match the sequencer's HTTP_TRUSTED_PROXY_PEERS", () => {
    const specs = serviceSpecs(context(), oneShot);
    const node = specs.find((spec) => spec.name === "node")!;
    const mgNode = specs.find((spec) => spec.name === "mg-node")!;
    const expectedProxyIp =
      process.platform === "linux" ? "127.0.0.2" : "127.0.0.1";
    expect(node.env.HTTP_TRUSTED_PROXY_PEERS).toBe(expectedProxyIp);
    expect(mgNode.args).toContain("--forward-client-ip");
    if (process.platform === "linux") {
      const idx = mgNode.args.indexOf("--submit-local-address");
      expect(idx).toBeGreaterThan(-1);
      expect(mgNode.args[idx + 1]).toBe(expectedProxyIp);
    }
  });

  it("subscribes mg-node to the soft feed at the address the run's other nodes dial the stack node on", () => {
    const mgNode = serviceSpecs(context(), oneShot).find(
      (spec) => spec.name === "mg-node",
    )!;
    expect(
      mgNode.args.filter(
        (_, index) => mgNode.args[index - 1] === "--soft-feed-peer",
      ),
    ).toEqual(otherNodeMultiaddrs(context(), 2));
  });

  it("refuse, by service and setting, an environment that would carry one", () => {
    const node = serviceSpecs(context(), oneShot).find(
      (spec) => spec.name === "node",
    )!;
    expect(() =>
      roleProcessesFailClosed([
        { ...node, env: { ...node.env, L1_OGMIOS_URL: "ws://127.0.0.1:1337" } },
      ]),
    ).toThrow(
      expect.objectContaining({
        reason: "role_non_follower_l1_config",
        role: "node",
        keys: ["L1_OGMIOS_URL"],
      }),
    );
  });
});

describe("waitForServices inside a start grace", () => {
  it("waits past its bound while every pending service is graced, and says so", async () => {
    const base = context();
    const portOffset = 20_000 + (process.pid % 3_000);
    const ctx = {
      ...base,
      run: {
        ...base.run,
        portOffset,
        ogmiosPort: 2337 + portOffset,
        kupoPort: 1442 + portOffset,
        postgresPort: 5432 + portOffset,
      },
    };
    const specs = serviceSpecs(ctx, oneShot);
    const sleeper = spawn(
      process.execPath,
      ["-e", "setInterval(() => {}, 1000)"],
      { stdio: "ignore" },
    );
    pids.push(sleeper.pid!);
    const pidDir = join(ctx.layout.state, "services");
    mkdirSync(pidDir, { recursive: true });
    const record = JSON.stringify({
      pid: sleeper.pid,
      startedAt: new Date().toISOString(),
    });
    for (const spec of specs)
      writeFileSync(join(pidDir, `${spec.name}.json`), record);
    const servers: Server[] = [];
    const answer = (urls: (string | undefined)[]) => {
      for (const port of new Set(
        urls.flatMap((url) => (url === undefined ? [] : [new URL(url).port])),
      ))
        servers.push(
          createServer((_request, response) => response.end("{}")).listen(
            Number(port),
            "127.0.0.1",
          ),
        );
    };
    // Only the services a start grace covers (mg-node, node, watcher) are not ready yet.
    const graced = specs.filter((spec) => spec.startGraceMs !== undefined);
    expect(graced.map((spec) => spec.name).sort()).toEqual([
      "mg-node",
      "node",
      "watcher",
    ]);
    answer(
      specs
        .filter((spec) => spec.startGraceMs === undefined)
        .flatMap((s) => [s.healthUrl, s.readyUrl]),
    );
    let graces = 0;
    try {
      await waitForServices(ctx, oneShot, 1, {
        honourStartGrace: true,
        supervisorPid: sleeper.pid!,
        onGrace: () => {
          graces += 1;
          if (graces === 1)
            answer(graced.flatMap((s) => [s.healthUrl, s.readyUrl]));
        },
      });
    } finally {
      for (const server of servers) server.close();
    }
    expect(graces).toBe(1);
  }, 20_000);
});

describe("serviceReport", () => {
  it("reads a node held only by its operator awaiting activation as ready, keeping the reason", async () => {
    const reasons = (body: object) => {
      const server = createServer((request, response) => {
        response.statusCode = request.url === "/readyz" ? 503 : 200;
        response.end(JSON.stringify(body));
      }).listen(0, "127.0.0.1");
      return server;
    };
    const report = async (body: object) => {
      const server = reasons(body);
      await new Promise((resolve) => server.once("listening", resolve));
      const { port } = server.address() as { port: number };
      try {
        return await serviceReport(context().layout, {
          name: "node",
          command: process.execPath,
          args: [],
          cwd: tmpdir(),
          env: {},
          healthUrl: `http://127.0.0.1:${port}/healthz`,
          readyUrl: `http://127.0.0.1:${port}/readyz`,
        });
      } finally {
        server.close();
      }
    };
    await expect(
      report({ ready: false, reasons: ["operator_not_yet_active"] }),
    ).resolves.toMatchObject({
      ready: true,
      reasons: ["operator_not_yet_active"],
    });
    await expect(
      report({
        ready: false,
        reasons: ["operator_not_yet_active", "db_unhealthy"],
      }),
    ).resolves.toMatchObject({ ready: false });
  });
});
