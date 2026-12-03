import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { createServer } from "node:net";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";

import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  createCelestiaDaBackendFromEnv,
  userNamespaceV0,
} from "@al-ft/midgard-da";
import { blake2b } from "@noble/hashes/blake2.js";
import { afterEach, describe, expect, it } from "vitest";

import {
  celestiaReadinessProbe,
  ensureLocalCelestia,
  localCelestiaStatus,
  stopLocalCelestia,
} from "../src/devnet-stack/celestia.js";
import { defaultCelestiaRunner } from "../src/devnet-stack/celestia-runner.js";

const tempDirs: string[] = [];
const homesToStop: string[] = [];

const makeTempHome = (): string => {
  const dir = mkdtempSync(join(tmpdir(), "midgard-celestia-devnet-"));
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

const makeTestEnvelope = async () => {
  const headerCbor = Buffer.from([0x00]);
  const headerHashBytes = Buffer.from(blake2b(headerCbor, { dkLen: 28 }));
  const inner = Buffer.concat([
    Buffer.from([0xd8, 0x79, 0x82, 0x01, 0xd8, 0x79, 0x82, 0x58, 0x1c]),
    headerHashBytes,
    headerCbor,
  ]);
  return {
    headerHash: headerHashBytes.toString("hex"),
    payloadEnvelopeCbor: await wrapDaPayload(inner, {
      mode: "zstd",
      zstdLevel: 3,
    }),
  };
};

afterEach(async () => {
  while (homesToStop.length > 0) {
    const home = homesToStop.pop()!;
    await stopLocalCelestia(home, { stopGraceMs: 5_000 }).catch(() => false);
  }
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

describe("local Celestia devnet launcher — real mock process & guardrails", () => {
  it("starts persistent midgard-celestia-mock with 0600 token, serves CelestiaDaBackend across stop/restart, and refuses drift", async () => {
    const home = makeTempHome();
    homesToStop.push(home);
    const bridgePort = await reserveFreePort();
    const otherPort = bridgePort === 65_535 ? 65_534 : bridgePort + 1;

    const state = await ensureLocalCelestia({
      home,
      mode: "mock",
      ports: { bridge: bridgePort },
      readyTimeoutMs: 15_000,
    });
    expect(state.mode).toBe("mock");
    if (state.mode !== "mock") throw new Error("expected mock state");
    expect(state.url).toBe(`http://127.0.0.1:${bridgePort}`);
    expect(state.pids.mock).toBeGreaterThan(0);
    expect(statSync(state.authFile).mode & 0o777).toBe(0o600);

    // Token is never persisted into celestia.json.
    const token = readFileSync(state.authFile, "utf8").trim();
    expect(readFileSync(join(home, "celestia.json"), "utf8")).not.toContain(
      token,
    );

    const status = await localCelestiaStatus(home);
    expect(status.running).toBe(true);
    expect(status.ready).toBe(true);
    expect(status.processes.mock).toEqual({
      pid: state.pids.mock,
      alive: true,
    });
    const probe = celestiaReadinessProbe(state.url, state.authFile);
    expect(probe.binding).toBe(
      `celestia-head:${state.url}#${resolve(state.authFile)}`,
    );
    expect(await probe.check(2_000)).toBe(true);

    // Idempotent re-entry returns the exact same live process without restarting.
    const reused = await ensureLocalCelestia({
      home,
      mode: "mock",
      ports: { bridge: bridgePort },
    });
    if (reused.mode !== "mock") throw new Error("expected mock state");
    expect(reused.pids.mock).toBe(state.pids.mock);

    // Drift checks fail closed while running.
    await expect(
      ensureLocalCelestia({ home, mode: "mock", ports: { bridge: otherPort } }),
    ).rejects.toThrow(/already running/u);
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports: { bridge: bridgePort, rpc: 26757, grpc: 9190 },
      }),
    ).rejects.toThrow(/initialized for Celestia mode "mock"/u);

    // End-to-end publish via Slice 1's createCelestiaDaBackendFromEnv (0600 token file).
    const namespace = userNamespaceV0(Buffer.from("midgard1"));
    const backendEnv = {
      CELESTIA_RPC_URL: state.url,
      CELESTIA_AUTH_TOKEN_FILE: state.authFile,
    };
    const publisher = createCelestiaDaBackendFromEnv({
      deploymentIdentity: "aa".repeat(28),
      verifierScriptHash: "bb".repeat(28),
      namespace,
      env: backendEnv,
      role: "publish",
    });
    const { headerHash, payloadEnvelopeCbor } = await makeTestEnvelope();
    const proof = await publisher.publish({ headerHash, payloadEnvelopeCbor });
    expect(proof.daCommitment).toHaveLength(40);

    // Stop cleanly, restart on same home, and verify persisted blob + token survive.
    expect(await stopLocalCelestia(home)).toBe(true);
    expect(await stopLocalCelestia(home)).toBe(false);
    expect((await localCelestiaStatus(home)).running).toBe(false);

    const restarted = await ensureLocalCelestia({
      home,
      mode: "mock",
      ports: { bridge: bridgePort },
      readyTimeoutMs: 15_000,
    });
    if (restarted.mode !== "mock") throw new Error("expected mock state");
    expect(restarted.pids.mock).not.toBe(state.pids.mock);
    expect(readFileSync(restarted.authFile, "utf8").trim()).toBe(token);

    const reader = createCelestiaDaBackendFromEnv({
      deploymentIdentity: "aa".repeat(28),
      verifierScriptHash: "bb".repeat(28),
      namespace,
      env: backendEnv,
      role: "read",
    });
    const fetched = await reader.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched.headerHash).toBe(headerHash);
  }, 30_000);

  it("validates options, rejects directory binaries and unsafe resets, handles spawn errors, and recovers corrupted state on reset", async () => {
    const home = makeTempHome();
    const binDir = makeTempHome();
    const ports = { bridge: 26758, rpc: 26757, grpc: 9190 };
    mkdirSync(join(binDir, "celestia-appd"));

    await expect(
      ensureLocalCelestia({ home, mode: "local-node", ports, binDir }),
    ).rejects.toThrow(/Missing executable "celestia-appd"/u);
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports: { bridge: 26758, rpc: 26758, grpc: 9190 },
      }),
    ).rejects.toThrow(/must be distinct/u);
    await expect(
      ensureLocalCelestia({
        home,
        mode: "local-node",
        ports,
        chainId: "bad:chain",
      }),
    ).rejects.toThrow(/chainId/u);
    await expect(
      ensureLocalCelestia({ home, mode: "mock", ports: { bridge: 0 } }),
    ).rejects.toThrow(/1\.\.65535/u);
    await expect(
      ensureLocalCelestia({
        home,
        mode: "mock",
        ports: { bridge: 26758 },
        maxBlobBytes: 0,
      }),
    ).rejects.toThrow(/maxBlobBytes/u);

    // Real spawnDetached fails cleanly on missing binary without an unhandled error event.
    expect(() =>
      defaultCelestiaRunner.spawnDetached(
        join(binDir, "does-not-exist"),
        [],
        join(home, "spawn.log"),
        process.env,
      ),
    ).toThrow(/Failed to spawn/u);

    // Reset refuses blank home and arbitrary non-Celestia directories.
    await expect(stopLocalCelestia("   ", { reset: true })).rejects.toThrow(
      /non-empty path/u,
    );
    const unrelatedDir = makeTempHome();
    writeFileSync(join(unrelatedDir, "README.md"), "keep me");
    await expect(
      stopLocalCelestia(unrelatedDir, { reset: true }),
    ).rejects.toThrow(/does not contain Celestia devnet state/u);
    expect(existsSync(join(unrelatedDir, "README.md"))).toBe(true);

    // Corrupted celestia.json throws on status/down, but down --reset wipes and recovers.
    const corruptHome = makeTempHome();
    writeFileSync(join(corruptHome, "celestia.json"), "{broken");
    await expect(localCelestiaStatus(corruptHome)).rejects.toThrow(
      /Corrupted Celestia state/u,
    );
    await expect(stopLocalCelestia(corruptHome)).rejects.toThrow(
      /Corrupted Celestia state/u,
    );
    expect(await stopLocalCelestia(corruptHome, { reset: true })).toBe(false);
    expect(existsSync(corruptHome)).toBe(false);
  });
});
