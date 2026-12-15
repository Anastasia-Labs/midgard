import { spawn } from "node:child_process";
import {
  chmodSync,
  existsSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it } from "vitest";

import {
  ensureLocalCelestia,
  stopLocalCelestia,
} from "../src/devnet-stack/celestia.js";
import { alive } from "../src/devnet-stack/lock.js";

const tempDirs: string[] = [];
const homesToStop: string[] = [];
const extraPids: number[] = [];

const makeTempDir = (prefix = "midgard-celestia-local-"): string => {
  const dir = mkdtempSync(join(tmpdir(), prefix));
  tempDirs.push(dir);
  return dir;
};

const reserveFreePort = (): Promise<number> =>
  new Promise((resolvePort, reject) => {
    const server = createServer();
    server.once("error", reject);
    server.listen(0, "127.0.0.1", () => {
      const addr = server.address();
      if (addr === null || typeof addr === "string") {
        server.close(() => reject(new Error("Unexpected server address")));
        return;
      }
      const { port } = addr;
      server.close((err) => (err ? reject(err) : resolvePort(port)));
    });
  });

type FakeBinConfig = {
  block1Hash?: string;
  servedChainId?: string;
  failOnStep?: string;
  bridgeConfigToml?: string;
  bridgeToken?: string;
  bridgeHealthStatus?: number;
  ignoreSigterm?: boolean;
};

/** Writes minimal executable Node shims for `celestia-appd` and `celestia` into a temp `--bin-dir`. */
const createFakeCelestiaBinDir = (initial: FakeBinConfig = {}) => {
  const binDir = makeTempDir("midgard-celestia-bin-");
  const cfgPath = join(binDir, "config.json");
  const logPath = join(binDir, "events.ndjson");
  const setConfig = (patch: FakeBinConfig) =>
    writeFileSync(cfgPath, JSON.stringify({ ...initial, ...patch }));
  setConfig(initial);

  const appdScript = `#!${process.execPath}
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");
const cfg = () => JSON.parse(fs.readFileSync(${JSON.stringify(cfgPath)}, "utf8"));
const log = (e) => fs.appendFileSync(${JSON.stringify(logPath)}, JSON.stringify(e) + "\\n");
const args = process.argv.slice(2);
const home = args[args.indexOf("--home") + 1];
const sub = args[2];
log({ bin: "appd", args });
if (cfg().failOnStep && args.includes(cfg().failOnStep)) process.exit(1);
if (sub === "init") {
  fs.mkdirSync(path.join(home, "config"), { recursive: true });
  fs.mkdirSync(path.join(home, "keyring-test"), { recursive: true });
  fs.writeFileSync(path.join(home, "config/config.toml"), 'priv_validator_grpc_laddr = "tcp://0.0.0.0:26658"\\n');
  fs.writeFileSync(path.join(home, "keyring-test/validator.info"), "key");
} else if (sub === "keys" && args[3] === "show") {
  process.stdout.write("celestia1validatoraddress000000000000000000\\n");
} else if (sub === "start") {
  const port = Number(args[args.indexOf("--rpc.laddr") + 1].split(":").at(-1));
  let calls = 0;
  const server = http.createServer((req, res) => {
    const c = cfg();
    if (req.url === "/block?height=1") {
      calls += 1;
      if (calls === 1) { res.writeHead(500).end('{"error":"not ready"}'); return; }
      res.writeHead(200, { "content-type": "application/json" }).end(JSON.stringify({
        result: {
          block: { header: { chain_id: c.servedChainId || "midgard-devnet" } },
          block_id: { hash: c.block1Hash || "AA".repeat(32) },
        },
      }));
      return;
    }
    res.writeHead(404).end();
  });
  server.listen(port, "127.0.0.1");
  process.on("SIGTERM", () => {
    log({ bin: "appd", signal: "SIGTERM" });
    if (!cfg().ignoreSigterm) server.close(() => process.exit(0));
  });
}
`;

  const celestiaScript = `#!${process.execPath}
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");
const cfg = () => JSON.parse(fs.readFileSync(${JSON.stringify(cfgPath)}, "utf8"));
const log = (e) => fs.appendFileSync(${JSON.stringify(logPath)}, JSON.stringify(e) + "\\n");
const args = process.argv.slice(2);
const store = args[args.indexOf("--node.store") + 1];
log({ bin: "celestia", args, custom: process.env.CELESTIA_CUSTOM });
if (args[0] === "bridge" && args[1] === "init") {
  fs.mkdirSync(store, { recursive: true });
  const toml = cfg().bridgeConfigToml ?? '[P2P]\\n  ListenAddresses = [\\n    "/ip4/0.0.0.0/udp/2121/quic-v1",\\n    "/ip4/0.0.0.0/tcp/2121"\\n  ]\\n';
  fs.writeFileSync(path.join(store, "config.toml"), toml);
} else if (args[0] === "bridge" && args[1] === "auth") {
  process.stdout.write("issued token\\n" + (cfg().bridgeToken || "jwt.fake.token") + "\\n");
} else if (args[0] === "bridge" && args[1] === "start") {
  const port = Number(args[args.indexOf("--rpc.port") + 1]);
  const server = http.createServer((req, res) => {
    const c = cfg();
    if (c.bridgeHealthStatus && c.bridgeHealthStatus !== 200) {
      res.writeHead(c.bridgeHealthStatus).end("unhealthy");
      return;
    }
    const token = c.bridgeToken || "jwt.fake.token";
    if (req.headers.authorization !== "Bearer " + token) {
      res.writeHead(401).end("unauthorized");
      return;
    }
    res.writeHead(200, { "content-type": "application/json" }).end(
      JSON.stringify({ jsonrpc: "2.0", id: 1, result: { header: { height: "3" } } }),
    );
  });
  server.listen(port, "127.0.0.1");
  process.on("SIGTERM", () => {
    log({ bin: "celestia", signal: "SIGTERM" });
    if (!cfg().ignoreSigterm) server.close(() => process.exit(0));
  });
}
`;

  const appdPath = join(binDir, "celestia-appd");
  const celestiaPath = join(binDir, "celestia");
  writeFileSync(appdPath, appdScript, { mode: 0o755 });
  writeFileSync(celestiaPath, celestiaScript, { mode: 0o755 });
  chmodSync(appdPath, 0o755);
  chmodSync(celestiaPath, 0o755);

  const readEvents = () =>
    existsSync(logPath)
      ? readFileSync(logPath, "utf8")
          .trim()
          .split("\n")
          .filter(Boolean)
          .map(
            (line) =>
              JSON.parse(line) as {
                bin: string;
                args?: string[];
                signal?: string;
                custom?: string;
              },
          )
      : [];

  return { binDir, setConfig, readEvents };
};

afterEach(async () => {
  while (homesToStop.length > 0) {
    const home = homesToStop.pop()!;
    await stopLocalCelestia(home, { stopGraceMs: 2_000 }).catch(() => false);
  }
  while (extraPids.length > 0) {
    try {
      process.kill(extraPids.pop()!, "SIGKILL");
    } catch {
      // Already exited.
    }
  }
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

describe("local Celestia devnet launcher — real OS local-node lifecycle", () => {
  it("bootstraps with multi-line TOML patch, resumes without re-init/keys-show, escalates SIGKILL, and verifies real /proc ownership", async () => {
    const home = makeTempDir();
    homesToStop.push(home);
    const ports = {
      bridge: await reserveFreePort(),
      rpc: await reserveFreePort(),
      grpc: await reserveFreePort(),
    };
    const fake = createFakeCelestiaBinDir();

    const first = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      binDir: fake.binDir,
      readyTimeoutMs: 10_000,
    });
    if (first.mode !== "local-node") throw new Error("expected local-node");
    expect(first.startHash).toBe("AA".repeat(32));
    expect(statSync(first.authFile).mode & 0o777).toBe(0o600);
    expect(
      readFileSync(join(home, "app/config/config.toml"), "utf8"),
    ).toContain('priv_validator_grpc_laddr = "127.0.0.1:0"');
    expect(readFileSync(join(home, "bridge/config.toml"), "utf8")).toBe(
      '[P2P]\n  ListenAddresses = ["/ip4/127.0.0.1/tcp/0"]\n',
    );
    expect(
      fake
        .readEvents()
        .find((e) => e.bin === "celestia" && e.args?.[1] === "start")?.custom,
    ).toBe(`midgard-devnet:${"AA".repeat(32)}`);

    // Mode and chainId drift rejected immediately.
    await expect(
      ensureLocalCelestia({
        home,
        mode: "mock",
        ports: { bridge: ports.bridge },
      }),
    ).rejects.toThrow(/initialized for Celestia mode "local-node"/u);
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        chainId: "other-chain",
        binDir: fake.binDir,
      }),
    ).rejects.toThrow(/initialized for Celestia chainId "midgard-devnet"/u);

    // Stop kills bridge before validator; restart skips init, gentx, and keys show.
    expect(await stopLocalCelestia(home)).toBe(true);
    const signals = fake.readEvents().filter((e) => e.signal === "SIGTERM");
    expect(signals.map((s) => s.bin)).toEqual(["celestia", "appd"]);

    const countBeforeResume = fake.readEvents().length;
    const resumed = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      binDir: fake.binDir,
      readyTimeoutMs: 10_000,
    });
    if (resumed.mode !== "local-node") throw new Error("expected local-node");
    const resumeExecs = fake.readEvents().slice(countBeforeResume);
    expect(resumeExecs.some((e) => e.args?.includes("init"))).toBe(false);
    expect(resumeExecs.some((e) => e.args?.includes("keys"))).toBe(false);

    // Real SIGTERM-trapping unhealthy pair is escalated to SIGKILL and replaced.
    fake.setConfig({ bridgeHealthStatus: 503, ignoreSigterm: true });
    const healTimer = setTimeout(
      () => fake.setConfig({ bridgeHealthStatus: 200, ignoreSigterm: false }),
      200,
    );
    let healed;
    try {
      healed = await ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        binDir: fake.binDir,
        stopGraceMs: 100,
        readyTimeoutMs: 10_000,
      });
    } finally {
      clearTimeout(healTimer);
    }
    if (healed.mode !== "local-node") throw new Error("expected local-node");
    expect(alive(resumed.pids.bridge)).toBe(false);
    expect(alive(resumed.pids.validator)).toBe(false);
    expect(healed.pids.bridge).not.toBe(resumed.pids.bridge);

    // Real /proc/<pid>/environ safety: an unrelated live PID in celestia.json is NEVER killed.
    expect(await stopLocalCelestia(home)).toBe(true);
    const bystander = spawn(
      process.execPath,
      ["-e", "setTimeout(()=>{}, 30000)"],
      { stdio: "ignore" },
    );
    extraPids.push(bystander.pid!);
    writeFileSync(
      join(home, "celestia.json"),
      JSON.stringify({
        ...healed,
        pids: { validator: bystander.pid!, bridge: bystander.pid! },
      }),
    );
    expect(await stopLocalCelestia(home)).toBe(false);
    expect(alive(bystander.pid!)).toBe(true);
  }, 30_000);

  it("recovers partial init and cleans up spawned validators on start-hash mismatch or missing ListenAddresses", async () => {
    const ports = {
      bridge: await reserveFreePort(),
      rpc: await reserveFreePort(),
      grpc: await reserveFreePort(),
    };
    const partialHome = makeTempDir();
    homesToStop.push(partialHome);
    const fake = createFakeCelestiaBinDir({ failOnStep: "gentx" });

    await expect(
      ensureLocalCelestia({
        home: partialHome,
        mode: "local-node",
        ports,
        binDir: fake.binDir,
      }),
    ).rejects.toThrow();
    fake.setConfig({ failOnStep: undefined });
    const started = await ensureLocalCelestia({
      home: partialHome,
      mode: "local-node",
      ports,
      binDir: fake.binDir,
      readyTimeoutMs: 10_000,
    });
    expect(started.mode).toBe("local-node");
    await stopLocalCelestia(partialHome);

    // Start-hash mismatch refuses restart and cleans up validator (reuses same rpc port next).
    fake.setConfig({ block1Hash: "BB".repeat(32) });
    await expect(
      ensureLocalCelestia({
        home: partialHome,
        mode: "local-node",
        ports,
        binDir: fake.binDir,
        readyTimeoutMs: 5_000,
      }),
    ).rejects.toThrow(/differs from what this controller derives/u);

    // Missing ListenAddresses fails closed and stops the spawned validator.
    const badTomlHome = makeTempDir();
    const badTomlBin = createFakeCelestiaBinDir({
      bridgeConfigToml: "[P2P]\n",
    });
    await expect(
      ensureLocalCelestia({
        home: badTomlHome,
        mode: "local-node",
        ports,
        binDir: badTomlBin.binDir,
        readyTimeoutMs: 5_000,
      }),
    ).rejects.toThrow(/Expected matching config key/u);
  }, 30_000);
});
