import { createHash } from "node:crypto";
import { chmod, mkdir, readFile, writeFile } from "node:fs/promises";
import type { Server } from "node:http";
import { join } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import { MockCelestiaServer } from "@al-ft/midgard-da/testing";
import {
  type Dispatcher,
  getGlobalDispatcher,
  setGlobalDispatcher,
} from "undici";
import { afterEach, describe, expect, it } from "vitest";

import { parseAttachedStackConfig } from "../src/full-stack/attached-config.js";
import {
  celestiaContainerOverlay,
  checkCelestiaStackEnvironment,
  createCelestiaStackBackend,
  preflightCelestiaStack,
} from "../src/full-stack/celestia.js";
import { loadStackConfig, parseStackConfig } from "../src/full-stack/config.js";
import { stackPaths } from "../src/full-stack/deployment.js";
import { stackIntentDigest } from "../src/full-stack/preflight.js";
import { verifyPublicDa } from "../src/full-stack/public-da.js";
import { assertPublicNodeEnvFile } from "../src/full-stack/public-node.js";
import {
  publicNodeEnvironment,
  writePublicNodeConfig,
} from "../src/full-stack/public-runtime.js";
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
  mockWatcherCompose,
  removeCelestiaStackFixtures,
  startMockStackReadinessServer,
  testBlockEnvelope,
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

  it("rejects committee wallets, invalid Celestia env, build-context or non-0600 tokens, public inline tokens, public.retainedDaHost, and attached instances", async () => {
    const fx = await celestiaConfigFixture();

    expect(() =>
      parseStackConfig({
        ...fx.sample,
        wallets: {
          ...fx.sample.wallets,
          daResponder: {
            seedEnv: "STACK_DA_RESPONDER_SEED",
            minimumLovelace: "1000000000",
          },
        },
      }),
    ).toThrow(
      "Wallet daResponder belongs only to committee-v1 stacks; remove it for celestia-v1",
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
      alertWebhookUrlFile: "/a/webhook",
      alertHeartbeatUrlFile: "/a/heartbeat",
      transferCheckSeedFile: null,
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

    expect(() =>
      checkCelestiaStackEnvironment(fx.config, {
        ...fx.env,
        MIDGARD_CELESTIA_NAMESPACE: "00".repeat(29),
      }),
    ).toThrow("Invalid MIDGARD_CELESTIA_NAMESPACE");

    const missingAuthorityEnv = { ...fx.env };
    delete missingAuthorityEnv.MIDGARD_CELESTIA_AUTHORITY_KEY_HASH;
    expect(() =>
      checkCelestiaStackEnvironment(fx.config, missingAuthorityEnv),
    ).toThrow("MIDGARD_CELESTIA_AUTHORITY_KEY_HASH");

    expect(() =>
      checkCelestiaStackEnvironment(fx.config, {
        ...fx.env,
        MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "deadbeef",
      }),
    ).toThrow("Invalid MIDGARD_CELESTIA_AUTHORITY_KEY_HASH");

    expect(() =>
      checkCelestiaStackEnvironment(fx.config, {
        ...fx.env,
        MIDGARD_DISPUTE_BOND_LOVELACE: "0",
      }),
    ).toThrow("MIDGARD_DISPUTE_BOND_LOVELACE");

    expect(() =>
      checkCelestiaStackEnvironment(fx.config, {
        ...fx.env,
        CELESTIA_AUTH_TOKEN_FILE: join(fx.config.nodeRoot, "celestia.token"),
      }),
    ).toThrow("Docker build context");

    await chmod(fx.writeTokenFilePath, 0o644);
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
    expect(() =>
      assertPublicNodeEnvFile(
        publicCfg.envFile,
        { MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE: "seed" },
        "public.nodeConfigFile",
      ),
    ).toThrow("Keep MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE");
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
    const driftedAuthorityEnv = {
      ...fx.env,
      MIDGARD_CELESTIA_AUTHORITY_KEY_HASH: "ee".repeat(28),
    };
    expect(await stackIntentDigest(fx.config, driftedAuthorityEnv)).not.toBe(
      intentBefore,
    );
  });
});

describe("full-stack celestia-v1 container overlays, watcher isolation, and runtime", () => {
  it("isolates write tokens from watcher, rewrites loopback RPC for node containers, escapes $, and strips availability_key", async () => {
    const fx = await celestiaConfigFixture({
      writeUrl: "http://127.0.0.1:26658",
      readUrls: "http://127.0.0.1:26659,https://mocha-read-2.example:26658",
    });
    const processes = new RecordingProcesses(fx.config, {
      ...fx.env,
      ...DEPLOYED_FOLLOWER_INPUTS,
    });

    const nodeEnv = nodeEnvironment(processes, "c".repeat(64));
    expect(nodeEnv.MIDGARD_DEPLOYMENT_MANIFEST_PATH).toBe("");
    expect(nodeEnv.CELESTIA_RPC_URL).toBe("http://host.docker.internal:26658");
    expect(nodeEnv.CELESTIA_READ_URLS).toBe(
      "http://host.docker.internal:26659,https://mocha-read-2.example:26658",
    );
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

    processes.responses["watcher-compose-configuration"] = mockWatcherCompose(
      fx.watcherSecrets,
    );
    // Verify `$` escaping for compose.json interpolation as well as host-network loopback preservation.
    processes.env.CELESTIA_READ_AUTH_TOKEN = "tok$en";
    delete processes.env.CELESTIA_READ_AUTH_TOKEN_FILE;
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
      CELESTIA_READ_AUTH_TOKEN: "tok$$en",
      CELESTIA_RPC_TIMEOUT_MS: "15000",
    });
    expect(
      watcherSvc.volumes.some(
        (v) => v.target === "/run/secrets/celestia_auth_token",
      ),
    ).toBe(false);

    // Without CELESTIA_READ_URLS, watcher matches resolveCelestiaEnvConfig: uses CELESTIA_RPC_URL +
    // CELESTIA_AUTH_TOKEN_FILE (never dangling CELESTIA_READ_AUTH_TOKEN_FILE), and publish omits read token.
    const singleNodeEnv: Record<string, string> = { ...fx.env };
    delete singleNodeEnv.CELESTIA_READ_URLS;
    expect(celestiaContainerOverlay(singleNodeEnv, "read").env).toEqual({
      CELESTIA_RPC_URL: fx.env.CELESTIA_RPC_URL,
      CELESTIA_AUTH_TOKEN_FILE: "/run/secrets/celestia_auth_token",
      CELESTIA_RPC_TIMEOUT_MS: "15000",
    });
    expect(
      celestiaContainerOverlay(singleNodeEnv, "publish").volumes.map(
        (v) => v.target,
      ),
    ).toEqual(["/run/secrets/celestia_auth_token"]);
  });

  it("preflights live Celestia RPC (isolated from global trustNodeTls), skips committee startup, and gates readiness", async () => {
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
    const { server: httpServer, url: servicesUrl } =
      await startMockStackReadinessServer(hubOraclePolicyId, () => nodeStarted);
    httpServers.push(httpServer);
    fx.config.endpoint = servicesUrl;

    const processes = new RecordingProcesses(fx.config, {
      ...fx.env,
      ...DEPLOYED_FOLLOWER_INPUTS,
    });
    const servicesDir = join(fx.config.runDirectory, "services");
    await mkdir(servicesDir, { recursive: true });
    await writeFile(stackPaths(processes).manifest, JSON.stringify(manifest));

    // On a public celestia-v1 stack, MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE goes
    // only into the 0600 mounted node-config.json and is stripped from plain node.env.
    processes.env.MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE = "authority seed";
    await writePublicNodeConfig(processes, servicesDir);
    expect(
      (
        JSON.parse(
          await readFile(join(servicesDir, "node-config.json"), "utf8"),
        ) as Record<string, string>
      ).MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE,
    ).toBe("authority seed");
    expect(
      "MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE" in
        (await publicNodeEnvironment(processes, {
          MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE: "authority seed",
        })),
    ).toBe(false);
    delete processes.env.MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE;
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

    // Celestia RPC calls bypass the process-global undici dispatcher (which trustNodeTls overrides).
    const previousDispatcher = getGlobalDispatcher();
    setGlobalDispatcher({
      dispatch() {
        throw new Error("global dispatcher must not be used for Celestia RPC");
      },
    } as unknown as Dispatcher);
    try {
      await expect(preflightCelestiaStack(processes)).resolves.toBeUndefined();
    } finally {
      setGlobalDispatcher(previousDispatcher);
    }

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
  });

  it("verifies committed Celestia DA payloads via canonical L1 attestation, fails fast on blocked L1 view, and detects tampered receipts", async () => {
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

    const { headerHash, envelope } = await testBlockEnvelope();
    const publisher = await createCelestiaStackBackend(
      processes,
      "publish",
      manifest,
    );
    const published = await publisher.publish({
      headerHash,
      payloadEnvelopeCbor: envelope,
    });

    // Fail fast on blocked canonical attestation rather than spinning until timeoutMs.
    processes.responses[`da-commitment-${headerHash}`] = {
      milestone: "da-attested",
      status: "blocked",
      nextAction: "resolve inconsistent L1 view",
      evidence: [
        {
          kind: "canonical_l1_da_attestation",
          detail: { decisionReason: "canonical_header_not_unique" },
        },
      ],
    };
    await expect(verifyPublicDa(processes, headerHash)).rejects.toThrow(
      "canonical_header_not_unique",
    );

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
    const callsAfterVerify = processes.calls.length;

    const cached = await verifyPublicDa(processes, headerHash);
    expect(cached).toEqual(receipt);
    expect(processes.calls).toHaveLength(callsAfterVerify);

    await writeFile(
      join(fx.config.runDirectory, `da-${headerHash}.cbor`),
      Buffer.from("tampered"),
    );
    await expect(verifyPublicDa(processes, headerHash)).rejects.toThrow(
      "Saved public DA bytes changed",
    );
  });
});
