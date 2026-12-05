import { execFileSync, spawnSync } from "node:child_process";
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

const tempDirs: string[] = [];
const homesToStop: string[] = [];

const makeTempDir = (): string => {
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
    await stopLocalCelestia(home, { stopGraceMs: 2_000 }).catch(() => false);
  }
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

describe("local Celestia devnet launcher — mock lifecycle, guardrails & CLI", () => {
  it("runs persistent midgard-celestia-mock with minimal env, 0600 token, CelestiaDaBackend persistence, and drift guards", async () => {
    const home = makeTempDir();
    homesToStop.push(home);
    const bridgePort = await reserveFreePort();
    const otherPort = bridgePort === 65_535 ? 65_534 : bridgePort + 1;

    process.env.MIDGARD_TEST_SECRET_DO_NOT_LEAK = "top-secret";
    let state;
    try {
      state = await ensureLocalCelestia({
        home,
        mode: "mock",
        ports: { bridge: bridgePort },
        readyTimeoutMs: 15_000,
      });
    } finally {
      delete process.env.MIDGARD_TEST_SECRET_DO_NOT_LEAK;
    }
    if (state.mode !== "mock") throw new Error("expected mock state");
    expect(state.url).toBe(`http://127.0.0.1:${bridgePort}`);
    expect(statSync(state.authFile).mode & 0o777).toBe(0o600);

    // Token never lands in celestia.json; ambient secrets never leak into daemon env.
    const token = readFileSync(state.authFile, "utf8").trim();
    expect(readFileSync(join(home, "celestia.json"), "utf8")).not.toContain(
      token,
    );
    expect(
      readFileSync(`/proc/${state.pids.mock}/environ`, "utf8"),
    ).not.toContain("MIDGARD_TEST_SECRET_DO_NOT_LEAK");

    const status = await localCelestiaStatus(home);
    expect(status.running).toBe(true);
    expect(status.ready).toBe(true);
    const probe = celestiaReadinessProbe(state.url, state.authFile);
    expect(probe.binding).toBe(
      `celestia-head:${state.url}#${resolve(state.authFile)}`,
    );
    expect(await probe.check(2_000)).toBe(true);

    // Idempotent reuse + port drift refusal while running.
    const reused = await ensureLocalCelestia({
      home,
      mode: "mock",
      ports: { bridge: bridgePort },
    });
    if (reused.mode !== "mock") throw new Error("expected mock state");
    expect(reused.pids.mock).toBe(state.pids.mock);
    await expect(
      ensureLocalCelestia({ home, mode: "mock", ports: { bridge: otherPort } }),
    ).rejects.toThrow(/already running/u);

    // Publish via Slice 1's createCelestiaDaBackendFromEnv, stop, restart, and fetch persisted blob.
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

  it("validates inputs before creating home, enforces safe reset & corrupt-state recovery, and runs built CLI", async () => {
    const missingBinDir = makeTempDir();
    mkdirSync(join(missingBinDir, "celestia-appd"));
    const untouchedHome = join(makeTempDir(), "not-created");

    await expect(
      ensureLocalCelestia({
        home: untouchedHome,
        mode: "local-node",
        ports: { bridge: 26758, rpc: 26757, grpc: 9190 },
        binDir: missingBinDir,
      }),
    ).rejects.toThrow(/Missing executable "celestia-appd"/u);
    expect(existsSync(untouchedHome)).toBe(false);

    await expect(
      ensureLocalCelestia({
        home: untouchedHome,
        mode: "local-node",
        ports: { bridge: 26758, rpc: 26758, grpc: 9190 },
      }),
    ).rejects.toThrow(/must be distinct/u);
    await expect(
      ensureLocalCelestia({
        home: untouchedHome,
        mode: "local-node",
        ports: { bridge: 26758, rpc: 26757, grpc: 9190 },
        chainId: "bad:chain",
      }),
    ).rejects.toThrow(/chainId/u);
    await expect(
      ensureLocalCelestia({
        home: untouchedHome,
        mode: "mock",
        ports: { bridge: 0 },
      }),
    ).rejects.toThrow(/1\.\.65535/u);

    // Unsafe reset guards + corrupted celestia.json recovery via reset.
    await expect(stopLocalCelestia("   ", { reset: true })).rejects.toThrow(
      /non-empty path/u,
    );
    const unrelated = makeTempDir();
    writeFileSync(join(unrelated, "README.md"), "keep");
    await expect(stopLocalCelestia(unrelated, { reset: true })).rejects.toThrow(
      /does not contain Celestia devnet state/u,
    );
    expect(existsSync(join(unrelated, "README.md"))).toBe(true);

    const corruptHome = makeTempDir();
    writeFileSync(join(corruptHome, "celestia.json"), "{broken");
    await expect(localCelestiaStatus(corruptHome)).rejects.toThrow(
      /Corrupted Celestia state/u,
    );
    expect(await stopLocalCelestia(corruptHome, { reset: true })).toBe(false);
    expect(existsSync(corruptHome)).toBe(false);

    // Built CLI smoke check: up -> cross-mode flag rejection -> down --reset.
    const cliEntry = resolve(import.meta.dirname, "../dist/index.js");
    const cliHome = makeTempDir();
    homesToStop.push(cliHome);
    const cliPort = await reserveFreePort();
    const upOut = JSON.parse(
      execFileSync(
        process.execPath,
        [
          cliEntry,
          "celestia-devnet",
          "up",
          "--home",
          cliHome,
          "--mode",
          "mock",
          "--bridge-port",
          String(cliPort),
        ],
        { encoding: "utf8" },
      ),
    ) as { mode: string; url: string };
    expect(upOut.mode).toBe("mock");
    expect(upOut.url).toBe(`http://127.0.0.1:${cliPort}`);

    const badFlags = spawnSync(
      process.execPath,
      [
        cliEntry,
        "celestia-devnet",
        "up",
        "--home",
        cliHome,
        "--mode",
        "mock",
        "--rpc-port",
        "26757",
      ],
      { encoding: "utf8" },
    );
    expect(badFlags.status).not.toBe(0);
    expect(badFlags.stderr).toContain(
      "--rpc-port is only valid with --mode local-node",
    );

    const downOut = JSON.parse(
      execFileSync(
        process.execPath,
        [cliEntry, "celestia-devnet", "down", "--home", cliHome, "--reset"],
        { encoding: "utf8" },
      ),
    ) as { stopped: boolean; reset: boolean };
    expect(downOut).toEqual({ stopped: true, reset: true });
    expect(existsSync(cliHome)).toBe(false);
  }, 30_000);
});
