import { createHash } from "node:crypto";
import { chmod, mkdir, readFile, writeFile } from "node:fs/promises";
import { createServer, type Server } from "node:http";
import type { AddressInfo } from "node:net";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import { h28 } from "@al-ft/midgard-test-support/hex";
import { Effect } from "effect";
import { parseWatcherProcessConfig } from "mg-challenger";
import {
  makeBlockPayloadEnvelope,
  TEST_DISPUTE_BOND_LOVELACE,
  TEST_NAMESPACE_HEX,
} from "mg-sequencer/tests/celestia-init-and-manifest.helpers";
import { afterEach, describe, expect, it } from "vitest";

import { parseAttachedStackConfig } from "../src/full-stack/attached-config.js";
import {
  celestiaContainerOverlay,
  checkCelestiaStackEnvironment,
  createCelestiaStackBackend,
  preflightCelestiaStack,
  probeCelestiaStack,
} from "../src/full-stack/celestia.js";
import { loadStackConfig, parseStackConfig } from "../src/full-stack/config.js";
import { stackPaths } from "../src/full-stack/deployment.js";
import { stackIntentDigest } from "../src/full-stack/preflight.js";
import { verifyPublicDa } from "../src/full-stack/public-da.js";
import { stackIsReady } from "../src/full-stack/readiness.js";
import { prepareStackRelease } from "../src/full-stack/release.js";
import {
  nodeEnvironment,
  runtimeInputDigest,
  runtimeSteps,
  stackNodeServices,
} from "../src/full-stack/runtime.js";
import {
  renderWatcherCompose,
  stackWatcherProcessConfig,
} from "../src/full-stack/watcher-services.js";
import {
  celestiaConfigFixture,
  finalizedCelestiaManifest,
  removeCelestiaStackFixtures,
  writeTokenFile,
} from "./full-stack-celestia.fixtures.js";
import { RecordingProcesses } from "./full-stack-fixtures.js";
import { DEPLOYED_FOLLOWER_INPUTS } from "./full-stack-runtime.fixtures.js";

const httpServers: Server[] = [];
const celestiaServers: MockCelestiaServer[] = [];

afterEach(async () => {
  await Promise.all(celestiaServers.splice(0).map((server) => server.close()));
  await Promise.all(
    httpServers
      .splice(0)
      .map((server) => new Promise((resolve) => server.close(resolve))),
  );
  await removeCelestiaStackFixtures();
});

describe("full-stack celestia-v1 / Mocha configuration and offline --check", () => {
  it("loads the Mocha example config with 7 active wallets and validates offline inputs", async () => {
    const fx = await celestiaConfigFixture();
    const loaded = await loadStackConfig(fx.configPath);
    expect(loaded.config.da).toEqual({ scheme: "celestia-v1" });
    expect(Object.keys(loaded.config.wallets).sort()).toEqual([
      "merge",
      "operator",
      "prover",
      "recipient",
      "reference",
      "settlement",
      "user",
    ]);
    expect(loaded.intentDigest).toMatch(/^[0-9a-f]{64}$/u);
  });

  it("rejects committee wallets, invalid Celestia env, non-0600 tokens, public inline tokens, public.retainedDaHost, and attached instances", async () => {
    const fx = await celestiaConfigFixture();

    expect(() =>
      parseStackConfig({
        ...fx.sample,
        wallets: {
          ...fx.sample.wallets,
          daSubmitter: {
            seedEnv: "STACK_DA_SUBMITTER_SEED",
            minimumLovelace: "1000000000",
          },
        },
      }),
    ).toThrow(
      "Wallet daSubmitter belongs only to committee-v1 stacks; remove it for celestia-v1",
    );

    const publicBase = {
      nodeConfigFile: "/a/node.yaml",
      tlsCertFile: "/a/cert.pem",
      tlsKeyFile: "/a/key.pem",
      tlsCaFile: "/a/ca.pem",
      trustRootsFile: "/a/roots.json",
      blueprintClassificationFile: "/a/class.json",
      releaseDirectory: "/a/release",
      ingressHostPort: null,
    };
    expect(() =>
      parseStackConfig({
        ...fx.sample,
        public: { ...publicBase, retainedDaHost: "da.example.org" },
      }),
    ).toThrow("public.retainedDaHost belongs only to committee-v1");

    expect(() => parseAttachedStackConfig({}, fx.config)).toThrow(
      "Attached second instances are not supported on a celestia-v1 stack",
    );

    for (const badNs of ["00".repeat(29), "this-namespace-id-is-too-long"]) {
      fx.env.MIDGARD_CELESTIA_NAMESPACE = badNs;
      await fx.write();
      await expect(loadStackConfig(fx.configPath)).rejects.toThrow(
        "Invalid MIDGARD_CELESTIA_NAMESPACE",
      );
    }
    fx.env.MIDGARD_CELESTIA_NAMESPACE = TEST_NAMESPACE_HEX;

    fx.env.MIDGARD_DISPUTE_BOND_LOVELACE = "0";
    await fx.write();
    await expect(loadStackConfig(fx.configPath)).rejects.toThrow(
      "MIDGARD_DISPUTE_BOND_LOVELACE",
    );
    fx.env.MIDGARD_DISPUTE_BOND_LOVELACE = String(TEST_DISPUTE_BOND_LOVELACE);

    await chmod(fx.writeTokenFilePath, 0o644);
    await fx.write();
    await expect(loadStackConfig(fx.configPath)).rejects.toThrow("0600");
    await chmod(fx.writeTokenFilePath, 0o600);

    const publicCfg = parseStackConfig({ ...fx.sample, public: publicBase });
    const inlineEnv: Record<string, string> = {
      ...fx.env,
      CELESTIA_AUTH_TOKEN: "inline-secret",
    };
    delete inlineEnv.CELESTIA_AUTH_TOKEN_FILE;
    expect(() => checkCelestiaStackEnvironment(publicCfg, inlineEnv)).toThrow(
      "Keep Celestia auth tokens in 0600 files",
    );
  });

  it("binds namespace/bond in stackIntentDigest while allowing RPC/token rotation via runtimeInputDigest", async () => {
    const fx = await celestiaConfigFixture();
    const processes = new RecordingProcesses(fx.config, { ...fx.env });
    const intentBefore = await stackIntentDigest(fx.config, fx.env);
    const runtimeBefore = await runtimeInputDigest(processes);

    processes.env.CELESTIA_RPC_URL = "https://mocha-write-2.example:26658";
    await writeTokenFile(fx.writeTokenFilePath, "rotated-write-token");
    expect(await stackIntentDigest(fx.config, processes.env)).toBe(
      intentBefore,
    );
    expect(await runtimeInputDigest(processes)).not.toBe(runtimeBefore);

    const driftedEnv = {
      ...fx.env,
      MIDGARD_CELESTIA_NAMESPACE: userNamespaceV0(
        Buffer.from("other-ns"),
      ).toString("hex"),
    };
    expect(await stackIntentDigest(fx.config, driftedEnv)).not.toBe(
      intentBefore,
    );
  });
});

describe("full-stack celestia-v1 container overlays, watcher isolation, and runtime", () => {
  it("isolates write tokens from watcher when CELESTIA_READ_URLS is set and strips /run/secrets/availability_key", async () => {
    const fx = await celestiaConfigFixture();
    const processes = new RecordingProcesses(fx.config, {
      ...fx.env,
      ...DEPLOYED_FOLLOWER_INPUTS,
    });

    const nodeEnv = nodeEnvironment(processes, "c".repeat(64));
    expect(nodeEnv.MIDGARD_DEPLOYMENT_MANIFEST_PATH).toBe("");
    expect(nodeEnv.CELESTIA_AUTH_TOKEN_FILE).toBe(
      "/run/secrets/celestia_auth_token",
    );
    expect(nodeEnv.CELESTIA_READ_AUTH_TOKEN_FILE).toBe(
      "/run/secrets/celestia_read_auth_token",
    );
    const nodeSvc = await stackNodeServices(processes, {
      envFile: [{ path: "/tmp/node.env", required: false }],
    });
    expect(nodeSvc["midgard-node"].volumes).toEqual(
      expect.arrayContaining([
        `${fx.writeTokenFilePath}:/run/secrets/celestia_auth_token:ro`,
        `${fx.readTokenFilePath}:/run/secrets/celestia_read_auth_token:ro`,
      ]),
    );
    expect(
      nodeSvc["midgard-node"].volumes.some((v) => v.includes("producer.json")),
    ).toBe(false);

    const template = JSON.parse(
      await readFile(fx.config.watcher.processTemplate, "utf8"),
    );
    const { config: watcherCfg } = stackWatcherProcessConfig(template, {
      genesisIdentitySha256: "11".repeat(32),
      l1Origin: { slot: 7, blockHash: "cd".repeat(32) },
      stackLoopbackPeers: false,
    });
    expect(watcherCfg.watcherConfig.da.scheme).toBe("celestia-v1");
    expect(watcherCfg.watcherConfig.da.peers).toEqual([]);
    expect(watcherCfg.availability).toBeUndefined();
    expect(() => parseWatcherProcessConfig(watcherCfg)).not.toThrow();

    const mount = (source: string, target: string) => ({
      type: "bind",
      source,
      target,
    });
    processes.responses["watcher-compose-configuration"] = {
      services: {
        watcher: {
          image: "midgard-watcher:local",
          volumes: [
            mount("/c/p.json", "/etc/midgard/watcher-process.json"),
            mount("/c/r.json", "/etc/midgard/watcher-runtime.json"),
            mount("/c/b", "/etc/midgard/bundles"),
            mount("/l1/ipc", "/ipc"),
            mount("/l1/cfg", "/cardano-config"),
            mount(
              fx.watcherSecrets.WATCHER_ROLLBACK_KEY_FILE,
              "/run/secrets/rollback_key",
            ),
            mount(
              fx.watcherSecrets.WATCHER_PROVER_KEY_FILE,
              "/run/secrets/prover_key",
            ),
            mount("/dev/null", "/run/secrets/availability_key"),
          ],
        },
      },
      volumes: { "watcher-state": { name: "stale" } },
    };
    const rendered = await renderWatcherCompose(processes, {
      env: fx.watcherSecrets,
      operationsEndpoint: "http://127.0.0.1:17402",
      l1Directory: "/stack/cardano",
    });
    const watcherSvc = rendered.services.watcher!;
    expect(
      watcherSvc.volumes.some(
        (v) => v.target === "/run/secrets/availability_key",
      ),
    ).toBe(false);
    expect(watcherSvc.environment).toEqual({
      CELESTIA_READ_URLS: fx.env.CELESTIA_READ_URLS,
      CELESTIA_READ_AUTH_TOKEN_FILE: "/run/secrets/celestia_read_auth_token",
      CELESTIA_RPC_TIMEOUT_MS: "15000",
    });
    expect(
      watcherSvc.volumes.some(
        (v) => v.target === "/run/secrets/celestia_auth_token",
      ),
    ).toBe(false);
    expect(watcherSvc.volumes).toContainEqual({
      type: "bind",
      source: fx.readTokenFilePath,
      target: "/run/secrets/celestia_read_auth_token",
      read_only: true,
    });

    const fallbackEnv: Record<string, string> = { ...fx.env };
    delete fallbackEnv.CELESTIA_READ_URLS;
    delete fallbackEnv.CELESTIA_READ_AUTH_TOKEN_FILE;
    expect(celestiaContainerOverlay(fallbackEnv, "read").env).toEqual({
      CELESTIA_RPC_URL: fx.env.CELESTIA_RPC_URL,
      CELESTIA_AUTH_TOKEN_FILE: "/run/secrets/celestia_auth_token",
      CELESTIA_RPC_TIMEOUT_MS: "15000",
    });
  });

  it("preflights live Celestia RPC, skips committee startup, and gates stack readiness on celestiaReady", async () => {
    const mock = new MockCelestiaServer({ authToken: "live-mocha-token" });
    await mock.start();
    celestiaServers.push(mock);

    const manifest = await finalizedCelestiaManifest();
    const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(manifest);
    const fx = await celestiaConfigFixture({
      writeUrl: mock.url,
      readUrls: mock.url,
      writeToken: "live-mocha-token",
      readToken: "live-mocha-token",
    });

    let nodeStarted = false;
    const httpServer = createServer((req, res) => {
      if (req.url === "/readyz") {
        res.statusCode = nodeStarted ? 200 : 503;
        res.end(
          JSON.stringify(
            nodeStarted
              ? { ready: true, reasons: [], settlement: { state: "waiting" } }
              : { ready: false },
          ),
        );
        return;
      }
      res.statusCode = req.url === "/v1/status" ? 200 : 404;
      res.end(
        JSON.stringify({
          liveness: "live",
          readiness: "ready",
          readinessReasons: [],
          hubOraclePolicyId,
          launchScope: { complete: true },
        }),
      );
    });
    httpServers.push(httpServer);
    await new Promise<void>((resolve) =>
      httpServer.listen(0, "127.0.0.1", resolve),
    );
    const servicesUrl = `http://127.0.0.1:${(httpServer.address() as AddressInfo).port}`;
    fx.config.endpoint = servicesUrl;

    const processes = new RecordingProcesses(fx.config, {
      ...fx.env,
      ...DEPLOYED_FOLLOWER_INPUTS,
    });
    await mkdir(join(fx.config.runDirectory, "services"), { recursive: true });
    await writeFile(stackPaths(processes).manifest, JSON.stringify(manifest));
    await writeFile(
      join(fx.config.runDirectory, "runtime.json"),
      JSON.stringify({
        inputDigest: await runtimeInputDigest(processes),
        compose: join(fx.config.runDirectory, "services/compose.json"),
        operationsEndpoint: servicesUrl,
        committeeServices: [],
      }),
    );
    processes.responses["native-owner-pin"] = { sha: "c".repeat(64) };
    processes.responses["runtime-start"] = () => {
      nodeStarted = true;
    };

    const [, , servicesStep] = runtimeSteps(processes);
    const result = (await servicesStep!.execute(undefined)) as {
      celestia: { ok: boolean };
    };
    expect(result.celestia.ok).toBe(true);
    expect(processes.calls.map((c) => c.id)).toEqual([
      "services-build",
      "native-owner-pin",
      "runtime-start",
    ]);
    expect(
      processes.calls.find((c) => c.id === "services-build")!.args,
    ).not.toContain("da-committee-0");

    expect(
      stackIsReady({
        node: { ready: true, reasons: [], settlement: { state: "waiting" } },
        watcher: {
          liveness: "live",
          readiness: "ready",
          readinessReasons: [],
          hubOraclePolicyId,
          launchScope: { complete: true },
        },
        committees: [],
        hubOraclePolicyId,
        committeePeerIds: [],
        celestiaReady: false,
      }),
    ).toBe(false);

    await writeTokenFile(fx.writeTokenFilePath, "wrong-token");
    await expect(preflightCelestiaStack(processes)).rejects.toThrow(
      "Celestia RPC preflight failed",
    );
    expect((await probeCelestiaStack(processes, manifest)).ok).toBe(false);
  });

  it("verifies committed Celestia DA payloads via canonical L1 attestation + read backend and detects tampered receipts", async () => {
    const mock = new MockCelestiaServer({ authToken: "read-token" });
    await mock.start();
    celestiaServers.push(mock);

    const manifest = await finalizedCelestiaManifest();
    const fx = await celestiaConfigFixture({
      writeUrl: mock.url,
      readUrls: mock.url,
      writeToken: "read-token",
      readToken: "read-token",
    });
    const processes = new RecordingProcesses(fx.config, { ...fx.env });
    await writeFile(stackPaths(processes).manifest, JSON.stringify(manifest));
    await prepareStackRelease(processes);

    const root = SDK.EMPTY_MERKLE_TREE_ROOT;
    const header: SDK.Header = {
      prevUtxosRoot: root,
      utxosRoot: root,
      withdrawalsRoot: root,
      forcedTransactionsRoot: root,
      transactionsRoot: root,
      depositsRoot: root,
      transitionTraceRoot: root,
      eventToStepRoot: root,
      withdrawalCount: 0n,
      forcedTransactionCount: 0n,
      l2TransactionCount: 0n,
      depositCount: 1n,
      totalEventCount: 1n,
      transitionStepCount: 1n,
      validationTraceCount: 0n,
      validationTracesRoot: root,
      startTime: 10n,
      endTime: 20n,
      blockSlot: 0n,
      expectedNetworkId: 0n,
      minFeeA: 10n,
      minFeeB: 10n,
      prevHeaderHash: h28(90),
      operatorVkey: h28(91),
      protocolVersion: 1n,
    };
    const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
    const envelope = await makeBlockPayloadEnvelope(header, headerHash);
    const publisher = await createCelestiaStackBackend(
      processes,
      "publish",
      manifest,
    );
    const published = await publisher.publish({
      headerHash,
      payloadEnvelopeCbor: envelope,
    });

    processes.responses[`da-commitment-${headerHash}`] = {
      milestone: "da-attested",
      status: "satisfied",
      evidence: [
        {
          kind: "canonical_l1_da_attestation",
          detail: {
            observations: [
              {
                datumHeaderHash: headerHash,
                computedHeaderHash: headerHash,
                daCommitment: published.daCommitment.toString("hex"),
              },
            ],
          },
        },
      ],
    };

    const receipt = await verifyPublicDa(processes, headerHash);
    expect(receipt).toMatchObject({
      headerHash,
      bytes: envelope.length,
      sha256: createHash("sha256").update(envelope).digest("hex"),
      hubOraclePolicyId: deploymentManifestHubOraclePolicyId(manifest),
    });
    expect(receipt.peerId).toMatch(/^celestia:height=\d+$/u);
    expect(processes.calls).toHaveLength(1);

    const cached = await verifyPublicDa(processes, headerHash);
    expect(cached).toEqual(receipt);
    expect(processes.calls).toHaveLength(1);

    await writeFile(
      join(fx.config.runDirectory, `da-${headerHash}.cbor`),
      Buffer.from("tampered"),
    );
    await expect(verifyPublicDa(processes, headerHash)).rejects.toThrow(
      "Saved public DA bytes changed",
    );
  });
});
