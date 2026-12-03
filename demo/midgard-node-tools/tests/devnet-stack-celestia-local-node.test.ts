import {
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterEach, describe, expect, it } from "vitest";

import {
  type CelestiaProcessRunner,
  ensureLocalCelestia,
  stopLocalCelestia,
} from "../src/devnet-stack/celestia.js";

const tempDirs: string[] = [];

const makeTempHome = (): string => {
  const dir = mkdtempSync(join(tmpdir(), "midgard-celestia-local-node-"));
  tempDirs.push(dir);
  return dir;
};

afterEach(() => {
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

type FakeRunnerHarness = {
  readonly runner: CelestiaProcessRunner;
  readonly execCalls: { command: string; args: readonly string[] }[];
  readonly spawnCalls: {
    command: string;
    args: readonly string[];
    env: NodeJS.ProcessEnv;
    pid: number;
  }[];
  readonly kills: { pid: number; signal: NodeJS.Signals }[];
  readonly livePids: Map<number, string>;
  failBridgeHealth: boolean;
  ignoreSigterm: boolean;
};

const createFakeLocalNodeRunner = (
  options: {
    readonly block1Hash?: string;
    readonly bridgeToken?: string;
    readonly bridgeConfigToml?: string;
    readonly killBridgeImmediately?: boolean;
    readonly failOnStep?: string;
  } = {},
): FakeRunnerHarness => {
  const execCalls: FakeRunnerHarness["execCalls"] = [];
  const spawnCalls: FakeRunnerHarness["spawnCalls"] = [];
  const kills: FakeRunnerHarness["kills"] = [];
  const livePids = new Map<number, string>();
  let nextPid = 40_000;
  const block1Hash = options.block1Hash ?? "A1".repeat(32);
  const bridgeToken = options.bridgeToken ?? "eyJhbGciOiJIUzI1NiJ9.test.sig";
  const bridgeConfigToml =
    options.bridgeConfigToml ??
    '[P2P]\n  ListenAddresses = [\n    "/ip4/0.0.0.0/udp/2121/quic-v1",\n    "/ip4/0.0.0.0/tcp/2121"\n  ]\n';
  const harness: FakeRunnerHarness = {
    runner: undefined as unknown as CelestiaProcessRunner,
    execCalls,
    spawnCalls,
    kills,
    livePids,
    failBridgeHealth: false,
    ignoreSigterm: false,
  };

  const runner: CelestiaProcessRunner = {
    resolveBinary: (name) => `/fake/bin/${name}`,
    exec: (command, args) => {
      execCalls.push({ command, args });
      if (
        options.failOnStep !== undefined &&
        args.includes(options.failOnStep)
      ) {
        throw new Error(`injected failure on ${options.failOnStep}`);
      }
      if (command.endsWith("celestia-appd") && args[2] === "init") {
        const appHome = args[1]!;
        mkdirSync(join(appHome, "config"), { recursive: true });
        mkdirSync(join(appHome, "keyring-test"), { recursive: true });
        writeFileSync(join(appHome, "config/genesis.json"), "{}");
        writeFileSync(
          join(appHome, "config/config.toml"),
          'priv_validator_grpc_laddr = "tcp://0.0.0.0:26658"\n',
        );
        writeFileSync(join(appHome, "keyring-test/validator.info"), "key");
        return "";
      }
      if (
        command.endsWith("celestia-appd") &&
        args[2] === "keys" &&
        args[3] === "show"
      ) {
        return "celestia1validatoraddress000000000000000000";
      }
      if (
        command.endsWith("celestia") &&
        args[0] === "bridge" &&
        args[1] === "init"
      ) {
        const bridgeHome = args[3]!;
        mkdirSync(bridgeHome, { recursive: true });
        writeFileSync(join(bridgeHome, "config.toml"), bridgeConfigToml);
        return "";
      }
      if (
        command.endsWith("celestia") &&
        args[0] === "bridge" &&
        args[1] === "auth"
      ) {
        return `issued token\n${bridgeToken}\n`;
      }
      return "";
    },
    spawnDetached: (command, args, _logFile, env) => {
      const pid = (nextPid += 1);
      const marker = env.MIDGARD_CELESTIA_DEVNET_MARKER ?? "";
      if (!(command.endsWith("celestia") && options.killBridgeImmediately)) {
        livePids.set(pid, marker);
      }
      spawnCalls.push({ command, args, env, pid });
      return { pid, alive: () => livePids.has(pid) };
    },
    isProcessOwned: (pid, marker) => livePids.get(pid) === marker,
    killProcess: (pid, signal) => {
      kills.push({ pid, signal });
      if (signal === "SIGKILL" || !harness.ignoreSigterm) {
        livePids.delete(pid);
      }
    },
    fetchImpl: async (input, init) => {
      const url = typeof input === "string" ? input : input.toString();
      if (url.includes("/block?height=1")) {
        return new Response(
          JSON.stringify({
            result: {
              block: { header: { chain_id: "midgard-devnet" } },
              block_id: { hash: block1Hash },
            },
          }),
          { status: 200, headers: { "content-type": "application/json" } },
        );
      }
      if (harness.failBridgeHealth) {
        return new Response("down", { status: 503 });
      }
      const authHeader = new Headers(init?.headers).get("authorization");
      if (authHeader !== `Bearer ${bridgeToken}`) {
        return new Response("unauthorized", { status: 401 });
      }
      return new Response(
        JSON.stringify({
          jsonrpc: "2.0",
          id: 1,
          result: { header: { height: "3" } },
        }),
        { status: 200, headers: { "content-type": "application/json" } },
      );
    },
  };
  return Object.assign(harness, { runner });
};

describe("local Celestia devnet launcher — local-node lifecycle & failure guards", () => {
  const ports = { bridge: 26758, rpc: 26757, grpc: 9190 };

  it("bootstraps validator + bridge once, patches multi-line ListenAddresses, refuses chainId drift, and resumes cleanly", async () => {
    const home = makeTempHome();
    const fake = createFakeLocalNodeRunner();

    const first = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      runner: fake.runner,
    });
    if (first.mode !== "local-node") throw new Error("expected local-node");
    expect(first.startHash).toBe("A1".repeat(32));
    expect(first.publisher).toBe("celestia1validatoraddress000000000000000000");
    expect(statSync(first.authFile).mode & 0o777).toBe(0o600);
    expect(
      readFileSync(join(home, "app/config/config.toml"), "utf8"),
    ).toContain('priv_validator_grpc_laddr = "127.0.0.1:0"');
    expect(readFileSync(join(home, "bridge/config.toml"), "utf8")).toBe(
      '[P2P]\n  ListenAddresses = ["/ip4/127.0.0.1/tcp/0"]\n',
    );
    expect(fake.spawnCalls[1]?.env.CELESTIA_CUSTOM).toBe(
      `midgard-devnet:${"A1".repeat(32)}`,
    );

    // chainId drift is refused immediately both while running and after stop.
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        chainId: "other-chain",
        runner: fake.runner,
      }),
    ).rejects.toThrow(/initialized for Celestia chainId "midgard-devnet"/u);

    expect(await stopLocalCelestia(home, { runner: fake.runner })).toBe(true);
    expect(fake.kills.map((k) => k.pid)).toEqual([
      first.pids.bridge,
      first.pids.validator,
    ]);

    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        chainId: "other-chain",
        runner: fake.runner,
      }),
    ).rejects.toThrow(/initialized for Celestia chainId "midgard-devnet"/u);

    // Restart skips genesis init and bridge init, continuing the same chain.
    const execCountBeforeRestart = fake.execCalls.length;
    const resumed = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      runner: fake.runner,
    });
    if (resumed.mode !== "local-node") throw new Error("expected local-node");
    expect(resumed.startHash).toBe(first.startHash);
    const restartExecs = fake.execCalls.slice(execCountBeforeRestart);
    expect(restartExecs.some((c) => c.args.includes("init"))).toBe(false);
    expect(restartExecs.some((c) => c.args.includes("gentx"))).toBe(false);
  });

  it("recovers from partial init, missing ListenAddresses, and start-hash mismatch without leaking orphans", async () => {
    const partialHome = makeTempHome();
    const brokenInit = createFakeLocalNodeRunner({ failOnStep: "gentx" });
    await expect(
      ensureLocalCelestia({
        home: partialHome,
        mode: "local-node",
        ports,
        runner: brokenInit.runner,
      }),
    ).rejects.toThrow(/injected failure on gentx/u);

    const cleanInit = createFakeLocalNodeRunner();
    const recovered = await ensureLocalCelestia({
      home: partialHome,
      mode: "local-node",
      ports,
      runner: cleanInit.runner,
    });
    expect(recovered.mode).toBe("local-node");

    // Missing ListenAddresses in bridge/config.toml fails closed and stops validator.
    const badTomlHome = makeTempHome();
    const badToml = createFakeLocalNodeRunner({ bridgeConfigToml: "[P2P]\n" });
    await expect(
      ensureLocalCelestia({
        home: badTomlHome,
        mode: "local-node",
        ports,
        runner: badToml.runner,
      }),
    ).rejects.toThrow(/Expected matching config key/u);
    expect(badToml.livePids.size).toBe(0);

    // Start-hash mismatch refuses restart and stops spawned validator.
    await stopLocalCelestia(partialHome, { runner: cleanInit.runner });
    const mismatched = createFakeLocalNodeRunner({
      block1Hash: "B2".repeat(32),
    });
    await expect(
      ensureLocalCelestia({
        home: partialHome,
        mode: "local-node",
        ports,
        runner: mismatched.runner,
      }),
    ).rejects.toThrow(/holds another Celestia chain/u);
    expect(mismatched.livePids.size).toBe(0);
    expect(mismatched.kills).toHaveLength(1);
  });

  it("escalates SIGTERM to SIGKILL for wedged unhealthy pairs, recovers half-dead pairs, and ignores unowned PIDs", async () => {
    const home = makeTempHome();
    const failing = createFakeLocalNodeRunner({ killBridgeImmediately: true });
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        readyTimeoutMs: 500,
        runner: failing.runner,
      }),
    ).rejects.toThrow(/process exited before becoming ready/u);
    expect(failing.livePids.size).toBe(0);

    // Unhealthy-but-all-alive recovery with SIGTERM -> SIGKILL escalation.
    const fake = createFakeLocalNodeRunner();
    const first = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      runner: fake.runner,
    });
    if (first.mode !== "local-node") throw new Error("expected local-node");
    fake.failBridgeHealth = true;
    fake.ignoreSigterm = true;
    const restarted = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      stopGraceMs: 50,
      readyTimeoutMs: 2_000,
      runner: {
        ...fake.runner,
        spawnDetached: (cmd, args, logFile, env) => {
          fake.failBridgeHealth = false;
          return fake.runner.spawnDetached(cmd, args, logFile, env);
        },
      },
    });
    if (restarted.mode !== "local-node") throw new Error("expected local-node");
    expect(
      fake.kills.some(
        (k) => k.pid === first.pids.bridge && k.signal === "SIGKILL",
      ),
    ).toBe(true);
    expect(restarted.pids.validator).not.toBe(first.pids.validator);

    // Half-dead recovery + recycled PID safety.
    fake.ignoreSigterm = false;
    fake.livePids.delete(restarted.pids.bridge);
    const healed = await ensureLocalCelestia({
      home,
      mode: "local-node",
      ports,
      runner: fake.runner,
    });
    if (healed.mode !== "local-node") throw new Error("expected local-node");
    fake.livePids.set(healed.pids.validator, "other-home#validator");
    fake.livePids.set(healed.pids.bridge, "other-home#bridge");
    const killsBefore = fake.kills.length;
    expect(await stopLocalCelestia(home, { runner: fake.runner })).toBe(false);
    expect(fake.kills).toHaveLength(killsBefore);
  });
});
