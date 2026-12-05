import {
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
import * as watcherPackage from "mg-challenger";
import { afterEach, describe, expect, it } from "vitest";

import { acceptanceDrillPlan } from "../src/devnet-stack/acceptance.js";
import { DEPLOYMENT_PROFILE } from "../src/devnet-stack/build.js";
import {
  ensureLocalCelestia,
  stopLocalCelestia,
} from "../src/devnet-stack/celestia.js";
import { drillCatalogue } from "../src/devnet-stack/chaos.js";
import {
  activeWalletRoles,
  daStatusFields,
  type DevnetDaBackend,
  loadDevnetDaBackend,
  normalizeCelestiaNamespace,
  parseUpDaBackendOptions,
  preflightUpDaBackend,
  readDevnetDaBackend,
  stopMockCelestiaBeforeRebuild,
  stopStackCelestia,
} from "../src/devnet-stack/da-backend.js";
import type { DeployContext } from "../src/devnet-stack/deploy.js";
import { writeDurableJson } from "../src/devnet-stack/durable.js";
import {
  furtherNodeListenEnvironment,
  loadFurtherNodes,
} from "../src/devnet-stack/further-nodes.js";
import { loadIdentities } from "../src/devnet-stack/identities.js";
import { Journal } from "../src/devnet-stack/journal.js";
import {
  furtherNodePorts,
  makeLayout,
  type RunEnv,
  servicePorts,
} from "../src/devnet-stack/layout.js";
import type { HubOracleOneShot } from "../src/devnet-stack/node-env.js";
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

const makeSyntheticContext = (daBackend: DevnetDaBackend): DeployContext => {
  const dir = scratch();
  const layout = makeLayout(dir);
  mkdirSync(join(dir, "genesis"), { recursive: true });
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
  loadDevnetDaBackend(layout, daBackend);
  return {
    layout,
    run,
    identities,
    artifacts: {
      nativeOwnerBinary: join(layout.bin, "architecture-g-owner"),
      nativeOwnerSha256: "00".repeat(32),
      transportBinary: join(layout.bin, "midgard-l1-node-transport"),
    },
    daBackend,
  };
};

const ONE_SHOT: HubOracleOneShot = { txHash: "ab".repeat(32), outputIndex: 0 };

afterEach(async () => {
  while (homesToStop.length > 0) {
    await stopLocalCelestia(homesToStop.pop()!, { stopGraceMs: 2_000 }).catch(
      () => false,
    );
  }
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
});

describe("devnet-stack DA backend CLI parsing, persistence, and preflight", () => {
  it("parses --da-backend and --celestia-* options and rejects invalid combinations", () => {
    const midgardHex = userNamespaceV0(Buffer.from("midgard")).toString("hex");
    const customHex = userNamespaceV0(Buffer.from("rollup1")).toString("hex");

    expect(parseUpDaBackendOptions({})).toBeUndefined();
    expect(parseUpDaBackendOptions({ daBackend: "committee" })).toEqual({
      scheme: "committee-v1",
    });
    expect(parseUpDaBackendOptions({ daBackend: "celestia" })).toEqual({
      scheme: "celestia-v1",
    });
    expect(
      parseUpDaBackendOptions({
        daBackend: "celestia-v1",
        celestiaMode: " local-node ",
        celestiaNamespace: customHex.toUpperCase(),
        celestiaBinDir: "./bin",
      }),
    ).toEqual({
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: customHex,
      binDir: resolve("./bin"),
    });
    expect(normalizeCelestiaNamespace("midgard")).toBe(midgardHex);

    const invalidCases: ReadonlyArray<
      readonly [Parameters<typeof parseUpDaBackendOptions>[0], RegExp]
    > = [
      [{ celestiaMode: "mock" }, /require --da-backend celestia/u],
      [
        { daBackend: "committee", celestiaNamespace: "midgard" },
        /only valid with --da-backend celestia/u,
      ],
      [{ daBackend: "ipfs" }, /must be "committee" or "celestia"/u],
      [
        { daBackend: "celestia", celestiaMode: "mocha" },
        /must be "mock" or "local-node"/u,
      ],
      [
        {
          daBackend: "celestia",
          celestiaMode: "mock",
          celestiaBinDir: "/usr/local/bin",
        },
        /only valid with --celestia-mode local-node/u,
      ],
      [
        {
          daBackend: "celestia",
          celestiaMode: "local-node",
          celestiaBinDir: " ",
        },
        /non-empty directory path/u,
      ],
      [
        { daBackend: "celestia", celestiaNamespace: "this-is-too-long" },
        /58-hex v0 namespace or 1\.\.10-byte UTF-8 id/u,
      ],
      [
        { daBackend: "celestia", celestiaNamespace: "00".repeat(29) },
        /reserved/u,
      ],
    ];
    for (const [raw, pattern] of invalidCases) {
      expect(() => parseUpDaBackendOptions(raw)).toThrow(pattern);
    }
  });

  it("persists DA backend choice, inherits mode/namespace on binDir override, and fails closed on drift/corrupt/further-nodes", () => {
    const layout = makeLayout(scratch());
    expect(readDevnetDaBackend(layout)).toEqual({ scheme: "committee-v1" });

    const customNs = normalizeCelestiaNamespace("rollup1");
    const persisted = loadDevnetDaBackend(layout, {
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: customNs,
      binDir: resolve("./local-bin"),
    });
    expect(persisted).toEqual({
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: customNs,
      binDir: resolve("./local-bin"),
    });
    expect(statSync(layout.daBackendConfig).mode & 0o777).toBe(0o600);

    // Resume without flags or with only --da-backend celestia --celestia-bin-dir inherits persisted mode + non-default namespace.
    expect(loadDevnetDaBackend(layout)).toEqual(persisted);
    expect(
      loadDevnetDaBackend(layout, {
        scheme: "celestia-v1",
        binDir: "/moved/bin",
      }),
    ).toEqual({ ...persisted, binDir: "/moved/bin" });

    // Switching scheme, mode, or namespace is refused; preflight refuses drift before binary lookup.
    expect(() =>
      preflightUpDaBackend(layout, { scheme: "committee-v1" }),
    ).toThrow(/fixed to/u);
    expect(() =>
      preflightUpDaBackend(layout, {
        scheme: "celestia-v1",
        celestiaMode: "mock",
      }),
    ).toThrow(/fixed to/u);
    expect(() =>
      preflightUpDaBackend(layout, {
        scheme: "celestia-v1",
        binDir: scratch(),
      }),
    ).toThrow(/Missing executable "celestia-appd"/u);

    // Corrupt/invalid da-backend.json fails closed with config errors (never CLI flag errors).
    const corruptLayout = makeLayout(scratch());
    mkdirSync(corruptLayout.state, { recursive: true });
    for (const [content, pattern] of [
      ["null", /Invalid DA backend config/u],
      [
        JSON.stringify({
          scheme: "celestia-v1",
          celestiaMode: "local-node",
          namespace: "not-58-hex",
        }),
        /Invalid DA backend config/u,
      ],
      [
        JSON.stringify({
          scheme: "celestia-v1",
          celestiaMode: "local-node",
          namespace: customNs,
          binDir: "relative/bin",
        }),
        /Invalid DA backend config/u,
      ],
      ["{broken", /Corrupted DA backend config/u],
    ] as const) {
      writeFileSync(corruptLayout.daBackendConfig, content);
      expect(() => readDevnetDaBackend(corruptLayout)).toThrow(pattern);
    }

    // Existing committee manifest reports drift before local-node binary lookup; orphaned celestia manifest fails closed.
    const legacyCommittee = makeLayout(scratch());
    writeDurableJson(legacyCommittee.contractManifest, {
      da: { scheme: "committee-v1" },
    });
    expect(loadDevnetDaBackend(legacyCommittee)).toEqual({
      scheme: "committee-v1",
    });
    expect(() =>
      preflightUpDaBackend(legacyCommittee, {
        scheme: "celestia-v1",
        celestiaMode: "local-node",
        binDir: scratch(),
      }),
    ).toThrow(/already has a committee-v1 deployment manifest/u);

    const orphanedCelestia = makeLayout(scratch());
    writeDurableJson(orphanedCelestia.contractManifest, {
      da: { scheme: "celestia-v1", namespaceHex: customNs },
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

  it("builds node+watcher specs with concrete CELESTIA_* env, filters acceptance drills and active wallet roles", () => {
    const context = makeSyntheticContext(celestiaBackend);
    new Journal(context.layout.journal).set("l1Origin", {
      nonceTxHash: ONE_SHOT.txHash,
      origin: { slot: 10, blockHash: "cd".repeat(32) },
      recordedAt: new Date().toISOString(),
    });

    const specs = serviceSpecs(context, ONE_SHOT);
    expect(specs.map((s) => s.name)).toEqual(["node", "mg-node", "watcher"]);

    const expectedUrl = "http://127.0.0.1:26758";
    const expectedToken = join(context.layout.celestiaHome, "bridge-token");
    const [nodeSpec, , watcherSpec] = specs;
    expect(nodeSpec!.env).toMatchObject({
      MIDGARD_DA_SCHEME: "celestia-v1",
      MIDGARD_CELESTIA_NAMESPACE: celestiaBackend.namespace,
      MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE:
        context.identities.seeds.daCosigner,
      MIDGARD_DISPUTE_BOND_LOVELACE: "10000000000",
      P2P_PRIVATE_KEY_SOURCE: `seed:${context.identities.libp2p.producer}`,
      P2P_LISTEN_MULTIADDRS: `/ip4/127.0.0.1/tcp/${servicePorts(context.run).producerLibp2p}`,
      CELESTIA_RPC_URL: expectedUrl,
      CELESTIA_AUTH_TOKEN_FILE: expectedToken,
    });
    for (const omitted of [
      "MIDGARD_DEPLOYMENT_MANIFEST_PATH",
      "DA_COSIGNER_SEED_PHRASE",
      "DA_THRESHOLD",
      "MIDGARD_DA_AVAILABILITY_CHUNK_BYTE_LENGTH",
      "L2_TX_PEERS",
    ]) {
      expect(nodeSpec!.env[omitted]).toBeUndefined();
    }
    expect(watcherSpec!.env).toMatchObject({
      CELESTIA_RPC_URL: expectedUrl,
      CELESTIA_AUTH_TOKEN_FILE: expectedToken,
    });

    // Acceptance drill plan omits the 3 committee-only drills under celestia-v1.
    const plan = acceptanceDrillPlan(drillCatalogue(["node", "watcher"]));
    expect(plan.expected.map((d) => d.name)).toEqual(
      expect.arrayContaining(["kill-node", "kill-watcher"]),
    );
    expect(plan.expected.map((d) => d.name)).not.toEqual(
      expect.arrayContaining([
        "kill-da-member-0",
        "kill-da-member-1",
        "kill-public-retained-da",
      ]),
    );

    // Active wallet roles omit the 6 committee/availability-only wallets under celestia-v1.
    const celestiaRoles = activeWalletRoles("celestia-v1");
    expect(celestiaRoles).toHaveLength(8);
    expect(celestiaRoles).not.toContain("daCosigner");
    expect(celestiaRoles).not.toContain("watcherAvailability");
    expect(activeWalletRoles("committee-v1")).toHaveLength(14);

    // Further nodes work under celestia-v1 with DA-agnostic P2P gossip & snapshot peers.
    const [node2] = loadFurtherNodes(context.layout, {
      count: 1,
      runFunded: false,
    });
    const specsWithFurther = serviceSpecs(context, ONE_SHOT);
    const node1Env = specsWithFurther.find((s) => s.name === "node")!.env;
    const node2Env = furtherNodeListenEnvironment(context, node2!, {
      oneShot: ONE_SHOT,
      l1Origin: { slot: 10, blockHash: "cd".repeat(32) },
    });
    expect(node1Env.L2_TX_PEERS).toContain(
      `/ip4/127.0.0.1/tcp/${furtherNodePorts(context.run, 2).libp2p}/p2p/`,
    );
    expect(node2Env.P2P_PRIVATE_KEY_SOURCE).toBe(`seed:${node2!.libp2p}`);
    expect(node2Env.P2P_LISTEN_MULTIADDRS).toBe(
      `/ip4/127.0.0.1/tcp/${furtherNodePorts(context.run, 2).libp2p}`,
    );
    expect(node2Env.L2_TX_PEERS).toContain(
      `/ip4/127.0.0.1/tcp/${servicePorts(context.run).producerLibp2p}/p2p/`,
    );
    expect(node2Env.LEDGER_SNAPSHOT_PEERS).toBe(node2Env.L2_TX_PEERS);
  });

  it("preflights celestia-v1 watcher config (empty da.peers, no availability)", () => {
    const context = makeSyntheticContext(celestiaBackend);
    expect(() =>
      preflightWatcherConfigs(context, watcherPackage),
    ).not.toThrow();
  });

  const compiledProfile: string = SELECTED_DEPLOYMENT_PROFILE.name;
  it.skipIf(compiledProfile !== DEPLOYMENT_PROFILE)(
    `preflights full celestia-v1 watcher + node configs without committee parser (needs ${DEPLOYMENT_PROFILE} compiled)`,
    async () => {
      const context = makeSyntheticContext(celestiaBackend);
      await preflightServiceConfigs(context, { watcher: watcherPackage });
    },
  );

  it("tracks mock codeStamp restarts, stops live mock on rebuild and down, skips local-node on rebuild, and handles corrupt status", async () => {
    const context = makeSyntheticContext(celestiaBackend);
    const bridgePort = await reserveFreePort();
    homesToStop.push(context.layout.celestiaHome);

    const first = await ensureLocalCelestia({
      home: context.layout.celestiaHome,
      mode: "mock",
      ports: { bridge: bridgePort },
      codeStamp: "stamp-1",
      readyTimeoutMs: 15_000,
    });
    const reused = await ensureLocalCelestia({
      home: context.layout.celestiaHome,
      mode: "mock",
      ports: { bridge: bridgePort },
      codeStamp: "stamp-1",
      readyTimeoutMs: 15_000,
    });
    expect(reused.pids).toEqual(first.pids);

    // External rebuild changes codeStamp -> restarts mock onto fresh dist.
    const rotated = await ensureLocalCelestia({
      home: context.layout.celestiaHome,
      mode: "mock",
      ports: { bridge: bridgePort },
      codeStamp: "stamp-2",
      readyTimeoutMs: 15_000,
    });
    expect(rotated.pids).not.toEqual(first.pids);

    const fields = await daStatusFields(context, ONE_SHOT);
    expect(fields).toMatchObject({ celestia: { running: true, ready: true } });
    expect("daBond" in fields).toBe(false);

    // stopStackCelestia stops the live mock process cleanly.
    await stopStackCelestia(context.layout);
    expect(await daStatusFields(context, ONE_SHOT)).toMatchObject({
      celestia: { running: false },
    });

    // Restart live mock, then verify stopMockCelestiaBeforeRebuild stops it.
    await ensureLocalCelestia({
      home: context.layout.celestiaHome,
      mode: "mock",
      ports: { bridge: bridgePort },
      readyTimeoutMs: 15_000,
    });
    await stopMockCelestiaBeforeRebuild(context.layout);
    expect(await daStatusFields(context, ONE_SHOT)).toMatchObject({
      celestia: { running: false },
    });

    // stopMockCelestiaBeforeRebuild is a no-op for local-node runs.
    const localNodeCtx = makeSyntheticContext({
      scheme: "celestia-v1",
      celestiaMode: "local-node",
      namespace: celestiaBackend.namespace,
    });
    await expect(
      stopMockCelestiaBeforeRebuild(localNodeCtx.layout),
    ).resolves.toBeUndefined();

    // Corrupt celestia.json surfaces as status error string instead of crashing devnet-stack status.
    writeFileSync(join(context.layout.celestiaHome, "celestia.json"), "{bad");
    const brokenFields = await daStatusFields(context, ONE_SHOT);
    expect(typeof brokenFields.celestia).toBe("string");
    expect(String(brokenFields.celestia)).toContain("Corrupted Celestia state");
  }, 30_000);
});
