import { EventEmitter } from "node:events";
import {
  existsSync,
  mkdirSync,
  mkdtempSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { createServer } from "node:net";
import { dirname, join, resolve } from "node:path";

import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import { Command } from "commander";
import * as watcherPackage from "mg-challenger";
import { afterEach, describe, expect, it } from "vitest";

import { DEPLOYMENT_PROFILE } from "../src/devnet-stack/build.js";
import {
  ensureLocalCelestia,
  stopLocalCelestia,
} from "../src/devnet-stack/celestia.js";
import { drillCatalogue } from "../src/devnet-stack/chaos.js";
import {
  celestiaServiceEnv,
  daStatusFields,
  type DevnetDaBackend,
  loadDevnetDaBackend,
  normalizeCelestiaNamespace,
  parseUpDaBackendOptions,
  preflightCelestiaBackend,
  readDevnetDaBackend,
  stopMockCelestiaBeforeRebuild,
  stopStackCelestia,
} from "../src/devnet-stack/da-backend.js";
import type { DeployContext } from "../src/devnet-stack/deploy.js";
import { writeDurableJson } from "../src/devnet-stack/durable.js";
import {
  type ControllerChild,
  registerUp,
  type Spawner,
  type UpDeps,
  type UpOptions,
} from "../src/devnet-stack/fresh-controller.js";
import { furtherNodeListenEnvironment } from "../src/devnet-stack/further-nodes.js";
import { loadIdentities } from "../src/devnet-stack/identities.js";
import { Journal } from "../src/devnet-stack/journal.js";
import { makeLayout, type RunEnv } from "../src/devnet-stack/layout.js";
import {
  type HubOracleOneShot,
  nodeEnvironment,
} from "../src/devnet-stack/node-env.js";
import {
  preflightServiceConfigs,
  serviceSpecs,
} from "../src/devnet-stack/services.js";
import { preflightWatcherConfigs } from "../src/devnet-stack/watcher.js";

const toolsRoot = join(dirname(new URL(import.meta.url).pathname), "..");
// mg-challenger rejects `/tmp` secret paths; store scratch runs under the canonical cache root.
const scratchRoot =
  process.env.MIDGARD_TEST_STORAGE_ROOT ??
  join(toolsRoot, "node_modules/.cache/devnet-stack-da-backend-test");
const dirs: string[] = [];
const homesToStop: string[] = [];

const scratch = () => {
  mkdirSync(scratchRoot, { recursive: true });
  const dir = mkdtempSync(join(scratchRoot, "run-"));
  dirs.push(dir);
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

const makeSyntheticContext = (daBackend?: DevnetDaBackend): DeployContext => {
  const dir = scratch();
  const layout = makeLayout(dir);
  mkdirSync(join(dir, "genesis"), { recursive: true });
  mkdirSync(join(dir, "config"), { recursive: true });
  writeFileSync(
    layout.shelleyGenesis,
    JSON.stringify({
      systemStart: "2026-01-01T00:00:00Z",
      slotLength: 1,
      epochLength: 500,
      networkMagic: 42,
    }),
  );
  const run: RunEnv = {
    runId: "celestia-devnet",
    composeProject: "celestia-devnet",
    networkMagic: 42,
    ogmiosPort: 2337,
    kupoPort: 1442,
    postgresPort: 5432,
    postgresUser: "midgard",
    postgresPassword: "midgard",
    postgresDatabase: "midgard",
    cardanoImage: "cardano-node",
    postgresImage: "postgres",
    portOffset: 0,
  };
  const identities = loadIdentities(layout);
  if (daBackend !== undefined) {
    loadDevnetDaBackend(layout, daBackend);
  }
  return {
    layout,
    run,
    identities,
    artifacts: {
      nativeOwnerBinary: join(layout.bin, "architecture-g-owner"),
      nativeOwnerSha256: "00".repeat(32),
      transportBinary: join(layout.bin, "midgard-l1-node-transport"),
    },
    ...(daBackend === undefined ? {} : { daBackend }),
  };
};

const ONE_SHOT: HubOracleOneShot = { txHash: "ab".repeat(32), outputIndex: 0 };

afterEach(async () => {
  while (homesToStop.length > 0) {
    await stopLocalCelestia(homesToStop.pop()!, { stopGraceMs: 2_000 }).catch(
      () => false,
    );
  }
  for (const dir of dirs.splice(0)) {
    rmSync(dir, { recursive: true, force: true });
  }
});

describe("devnet-stack DA backend selection, persistence, and CLI wiring", () => {
  it("parses --da-backend celestia options, normalizes namespace/binDir, preserves flags across rebuild re-exec, and rejects invalid combinations", async () => {
    const midgardHex = userNamespaceV0(Buffer.from("midgard")).toString("hex");
    expect(parseUpDaBackendOptions({})).toBeUndefined();
    expect(parseUpDaBackendOptions({ daBackend: "committee" })).toEqual({
      scheme: "committee-v1",
    });
    expect(parseUpDaBackendOptions({ daBackend: "celestia" })).toEqual({
      scheme: "celestia-v1",
      celestiaMode: "mock",
      namespace: midgardHex,
    });
    expect(
      parseUpDaBackendOptions({
        daBackend: "celestia",
        celestiaMode: " local-node ",
        celestiaNamespace: midgardHex.toUpperCase(),
        celestiaBinDir: "./relative-bin",
      }),
    ).toEqual({
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: midgardHex,
      binDir: resolve("./relative-bin"),
    });

    expect(() => parseUpDaBackendOptions({ celestiaMode: "mock" })).toThrow(
      /require --da-backend celestia/u,
    );
    expect(() =>
      parseUpDaBackendOptions({
        daBackend: "committee",
        celestiaNamespace: "midgard",
      }),
    ).toThrow(/only valid with --da-backend celestia/u);
    expect(() =>
      parseUpDaBackendOptions({
        daBackend: "celestia",
        celestiaMode: "mock",
        celestiaBinDir: "/opt/celestia",
      }),
    ).toThrow(/only valid with --celestia-mode local-node/u);
    expect(() =>
      parseUpDaBackendOptions({
        daBackend: "celestia",
        celestiaNamespace: "way-too-long-namespace",
      }),
    ).toThrow(/--celestia-namespace/u);

    // Verify registerUp forwards parsed daBackend and preserves --da-backend/--celestia-* across rebuild re-exec.
    const captured: UpOptions[] = [];
    const spawnedArgs: (readonly string[])[] = [];
    const lockDir = scratch();
    const program = new Command().exitOverride();
    const args = [
      "up",
      "--run-dir",
      "/runs/cel1",
      "--da-backend",
      "celestia",
      "--celestia-namespace",
      "rollup1",
    ];
    registerUp(
      program,
      (options) => {
        captured.push(options);
        const spawner: Spawner = (_cmd, childArgs) => {
          spawnedArgs.push(childArgs);
          const child = new EventEmitter();
          setImmediate(() => child.emit("exit", 0, null));
          return Object.assign(child, {
            kill: () => true,
          }) as unknown as ControllerChild;
        };
        const deps: UpDeps = {
          codeStamp: () => "code",
          validateEnvironment: async () => {},
          pendingBuild: async () => ["stale"],
          buildEverything: async () => {},
          buildLockPath: join(lockDir, "cel1.build.lock"),
          lockPath: join(lockDir, "cel1", "stack", "controller.lock"),
          runUsers: () => [],
          runningSupervisor: () => undefined,
          stopSupervisor: async () => {},
          sweepOrphans: async () => {},
          requireFreshDists: () => {},
          resume: async () => {},
        };
        return {
          deps,
          launch: {
            execPath: "/usr/bin/node",
            execArgv: [],
            argv: ["/usr/bin/node", "/repo/dist/devnet-stack.js", ...args],
            env: {},
            spawner,
            signals: new EventEmitter(),
          },
        };
      },
      () => {},
    );
    await program.parseAsync(args, { from: "user" });
    expect(captured).toEqual([
      {
        runDir: "/runs/cel1",
        build: true,
        readyTimeoutMs: 1_200_000,
        daBackend: {
          scheme: "celestia-v1",
          celestiaMode: "mock",
          namespace: normalizeCelestiaNamespace("rollup1"),
        },
      },
    ]);
    expect(spawnedArgs).toEqual([
      ["/repo/dist/devnet-stack.js", ...args, "--no-build"],
    ]);
  });

  it("persists DA backend choice, allows binDir override on resume, refuses identity drift and corrupt/missing configs", () => {
    const layout = makeLayout(scratch());
    expect(readDevnetDaBackend(layout)).toEqual({ scheme: "committee-v1" });

    const celestia: DevnetDaBackend = {
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: normalizeCelestiaNamespace("midgard"),
      binDir: "./local-bin",
    };
    const persisted = loadDevnetDaBackend(layout, celestia);
    expect(persisted).toEqual({
      ...celestia,
      binDir: resolve("./local-bin"),
    });
    expect(statSync(layout.daBackendConfig).mode & 0o777).toBe(0o600);
    // Resume without flags or with a different binDir succeeds (binDir is host lookup, not identity).
    expect(loadDevnetDaBackend(layout)).toEqual(persisted);
    expect(
      loadDevnetDaBackend(layout, { ...celestia, binDir: "/moved/bin" }),
    ).toEqual({ ...persisted, binDir: "/moved/bin" });
    // Switching scheme, mode, or namespace is refused.
    expect(() =>
      loadDevnetDaBackend(layout, { scheme: "committee-v1" }),
    ).toThrow(/fixed to/u);
    expect(() =>
      loadDevnetDaBackend(layout, {
        ...celestia,
        celestiaMode: "mock",
        binDir: undefined,
      }),
    ).toThrow(/fixed to/u);

    // Corrupt da-backend.json fails closed (never silently falls back to committee-v1).
    const corruptLayout = makeLayout(scratch());
    mkdirSync(corruptLayout.state, { recursive: true });
    writeFileSync(corruptLayout.daBackendConfig, "null");
    expect(() => readDevnetDaBackend(corruptLayout)).toThrow(
      /Invalid DA backend config/u,
    );
    writeFileSync(corruptLayout.daBackendConfig, "{broken");
    expect(() => loadDevnetDaBackend(corruptLayout)).toThrow(
      /Corrupted DA backend config/u,
    );

    // Pre-existing committee manifest infers committee-v1 and refuses celestia; celestia manifest without da-backend.json fails closed.
    const legacyCommittee = makeLayout(scratch());
    writeDurableJson(legacyCommittee.contractManifest, {
      da: { scheme: "committee-v1" },
    });
    expect(loadDevnetDaBackend(legacyCommittee)).toEqual({
      scheme: "committee-v1",
    });
    expect(() => loadDevnetDaBackend(legacyCommittee, celestia)).toThrow(
      /already has a committee-v1 deployment manifest/u,
    );

    const orphanedCelestia = makeLayout(scratch());
    writeDurableJson(orphanedCelestia.contractManifest, {
      da: { scheme: "celestia-v1", namespaceHex: celestia.namespace },
    });
    expect(() => loadDevnetDaBackend(orphanedCelestia)).toThrow(
      /da-backend\.json is missing/u,
    );
  });
});

describe("devnet-stack celestia-v1 service wiring, preflight, and lifecycle", () => {
  const celestiaBackend: DevnetDaBackend = {
    scheme: "celestia-v1",
    celestiaMode: "mock",
    namespace: normalizeCelestiaNamespace("midgard"),
  };

  it("builds node+watcher-only specs with CELESTIA_* env, no committee/libp2p env, and celestia-only drill catalogue", () => {
    const context = makeSyntheticContext(celestiaBackend);
    new Journal(context.layout.journal).set("l1Origin", {
      nonceTxHash: ONE_SHOT.txHash,
      origin: { slot: 10, blockHash: "cd".repeat(32) },
      recordedAt: new Date().toISOString(),
    });

    const specs = serviceSpecs(context, ONE_SHOT);
    expect(specs.map((s) => s.name)).toEqual(["node", "watcher"]);

    const expectedCelestiaEnv = celestiaServiceEnv(context.layout, context.run);
    const nodeSpec = specs[0]!;
    expect(nodeSpec.env.MIDGARD_DA_SCHEME).toBe("celestia-v1");
    expect(nodeSpec.env.MIDGARD_CELESTIA_NAMESPACE).toBe(
      celestiaBackend.namespace,
    );
    expect(nodeSpec.env.MIDGARD_DISPUTE_BOND_LOVELACE).toBe("10000000000");
    expect(nodeSpec.env.CELESTIA_RPC_URL).toBe(
      expectedCelestiaEnv.CELESTIA_RPC_URL,
    );
    expect(nodeSpec.env.CELESTIA_AUTH_TOKEN_FILE).toBe(
      expectedCelestiaEnv.CELESTIA_AUTH_TOKEN_FILE,
    );
    expect(nodeSpec.env.MIDGARD_DEPLOYMENT_MANIFEST_PATH).toBeUndefined();
    expect(nodeSpec.env.DA_COSIGNER_SEED_PHRASE).toBeUndefined();
    expect(nodeSpec.env.DA_THRESHOLD).toBeUndefined();
    expect(
      nodeSpec.env.MIDGARD_DA_AVAILABILITY_CHUNK_BYTE_LENGTH,
    ).toBeUndefined();
    expect(nodeSpec.env.L2_TX_PEERS).toBeUndefined();

    const cmdEnv = nodeEnvironment({ ...context, role: "command" });
    expect(cmdEnv.MIDGARD_DA_SCHEME).toBe("celestia-v1");
    expect(cmdEnv.MIDGARD_CELESTIA_NAMESPACE).toBe(celestiaBackend.namespace);
    expect(cmdEnv.MIDGARD_DISPUTE_BOND_LOVELACE).toBe("10000000000");

    const furtherEnv = furtherNodeListenEnvironment(
      context,
      {
        node: 2,
        seeds: context.identities.seeds,
        libp2p: context.identities.libp2p.producer,
      },
      {
        oneShot: ONE_SHOT,
        l1Origin: { slot: 10, blockHash: "cd".repeat(32) },
      },
    );
    expect(furtherEnv.LEDGER_SNAPSHOT_PEERS).toBeUndefined();
    expect(furtherEnv.L2_TX_PEERS).toBeUndefined();
    expect(furtherEnv.CELESTIA_RPC_URL).toBe(
      expectedCelestiaEnv.CELESTIA_RPC_URL,
    );

    const watcherSpec = specs[1]!;
    expect(watcherSpec.env.CELESTIA_RPC_URL).toBe(
      expectedCelestiaEnv.CELESTIA_RPC_URL,
    );
    expect(watcherSpec.env.CELESTIA_AUTH_TOKEN_FILE).toBe(
      expectedCelestiaEnv.CELESTIA_AUTH_TOKEN_FILE,
    );

    const offered = new Set(
      drillCatalogue(specs.map((s) => s.name)).map((d) => d.name),
    );
    expect(offered.has("kill-node")).toBe(true);
    expect(offered.has("kill-watcher")).toBe(true);
    expect(offered.has("kill-da-member-0")).toBe(false);
    expect(offered.has("kill-public-retained-da")).toBe(false);
  });

  it("preflights celestia-v1 watcher config (empty da.peers, no availability) and fails fast on missing local-node binaries", () => {
    const context = makeSyntheticContext(celestiaBackend);
    expect(() =>
      preflightWatcherConfigs(context, watcherPackage),
    ).not.toThrow();

    const missingBinDir = scratch();
    expect(() =>
      preflightCelestiaBackend({
        scheme: "celestia-v1",
        celestiaMode: "local-node",
        namespace: normalizeCelestiaNamespace("midgard"),
        binDir: missingBinDir,
      }),
    ).toThrow(/Missing executable "celestia-appd"/u);
  });

  const compiledProfile: string = SELECTED_DEPLOYMENT_PROFILE.name;
  it.skipIf(compiledProfile !== DEPLOYMENT_PROFILE)(
    `preflights full celestia-v1 watcher + node configs without committee parser (needs ${DEPLOYMENT_PROFILE} compiled)`,
    async () => {
      const context = makeSyntheticContext(celestiaBackend);
      await preflightServiceConfigs(context, { watcher: watcherPackage });
    },
  );

  it("reports celestia status (including error resilience), stops before rebuild, and stops via stopStackCelestia", async () => {
    const context = makeSyntheticContext(celestiaBackend);
    const bridgePort = await reserveFreePort();
    homesToStop.push(context.layout.celestiaHome);

    await ensureLocalCelestia({
      home: context.layout.celestiaHome,
      mode: "mock",
      ports: { bridge: bridgePort },
      readyTimeoutMs: 15_000,
    });
    const fields = await daStatusFields(context, ONE_SHOT);
    expect(typeof fields.celestia).toBe("object");
    if (typeof fields.celestia === "object" && fields.celestia !== null) {
      expect(fields.celestia.running).toBe(true);
      expect(fields.celestia.ready).toBe(true);
    }
    expect("daBond" in fields).toBe(false);

    // Pre-rebuild hook stops mock Celestia so rebuilds never leave stale mock processes running.
    await stopMockCelestiaBeforeRebuild(context.layout);
    const afterRebuildStop = await daStatusFields(context, ONE_SHOT);
    if (
      typeof afterRebuildStop.celestia === "object" &&
      afterRebuildStop.celestia !== null
    ) {
      expect(afterRebuildStop.celestia.running).toBe(false);
    }

    await stopStackCelestia(context.layout);
    expect(existsSync(context.layout.celestiaHome)).toBe(true);

    // Corrupt celestia.json surfaces as status error string instead of crashing devnet-stack status.
    writeFileSync(join(context.layout.celestiaHome, "celestia.json"), "{bad");
    const brokenFields = await daStatusFields(context, ONE_SHOT);
    expect(typeof brokenFields.celestia).toBe("string");
    expect(String(brokenFields.celestia)).toContain("Corrupted Celestia state");
  }, 30_000);
});
