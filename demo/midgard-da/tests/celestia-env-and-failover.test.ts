import { chmodSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKQueue from "@al-ft/midgard-sdk/state-queue";
import { afterEach, describe, expect, it } from "vitest";

import {
  CelestiaDaBackend,
  createCelestiaDaBackendFromEnv,
  DaError,
  HttpCelestiaRpcAdapter,
  resolveCelestiaEnvConfig,
  userNamespaceV0,
} from "../src/index.js";
import { MockCelestiaServer } from "../src/testing/mock-celestia-server.js";

const DEPLOYMENT_ID = "11".repeat(28);
const VERIFIER_HASH = "22".repeat(28);
const NAMESPACE = userNamespaceV0(Buffer.from("midgard-ro"));

const makeRealEnvelope = async () => {
  const header: SDKCore.Header = {
    prevUtxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    ...SDKCore.EMPTY_HEADER_TRANSITION_COMMITMENTS,
    transactionsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: SDKCore.EMPTY_MERKLE_TREE_ROOT,
    depositCount: 0n,
    totalEventCount: 0n,
    transitionStepCount: 0n,
    startTime: 1_700_000_000_000n,
    endTime: 1_700_000_005_000n,
    blockSlot: 100n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: SDKCore.GENESIS_HEADER_HASH,
    operatorVkey: "ab".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = SDKQueue.stateQueueHeaderHash(header);
  const inner = SDKDa.encodeDaPayload({
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      deposits: [],
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        depositCount: 0n,
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: 0n,
        totalEventCount: 0n,
        transitionStepCount: 0n,
        validationTraceCount: 0n,
      },
    },
  });
  const envelope = await wrapDaPayload(inner, { mode: "identity" });
  return { headerHash, envelope };
};

const BASE_BACKEND = {
  deploymentIdentity: DEPLOYMENT_ID,
  verifierScriptHash: VERIFIER_HASH,
  namespace: NAMESPACE,
} as const;

const expectConfigError = (fn: () => unknown, pattern: RegExp) => {
  let caught: unknown;
  try {
    fn();
  } catch (error) {
    caught = error;
  }
  expect(caught).toBeInstanceOf(DaError);
  expect(caught).toMatchObject({ code: "config", retryable: false });
  expect((caught as Error).message).toMatch(pattern);
};

describe("CelestiaDaBackend multi-endpoint readRpcs failover and env config", () => {
  const servers: MockCelestiaServer[] = [];
  const tempDirs: string[] = [];

  const track = (server: MockCelestiaServer): MockCelestiaServer => {
    servers.push(server);
    return server;
  };

  const makeTempDir = (): string => {
    const dir = mkdtempSync(join(tmpdir(), "midgard-celestia-env-"));
    tempDirs.push(dir);
    return dir;
  };

  afterEach(async () => {
    while (servers.length > 0) {
      await servers.pop()!.close();
    }
    while (tempDirs.length > 0) {
      rmSync(tempDirs.pop()!, { recursive: true, force: true });
    }
  });

  it("fails over across readRpcs on corruption, not_found, and outage, enforces publisher vs reader preflight, and stops mid-flight on abort", async () => {
    const primary = track(new MockCelestiaServer({ initialHeight: 10n }));
    const secondary = track(new MockCelestiaServer({ initialHeight: 10n }));
    const url1 = await primary.start();
    const url2 = await secondary.start();

    const { headerHash, envelope } = await makeRealEnvelope();
    const pub1 = new CelestiaDaBackend({
      ...BASE_BACKEND,
      rpc: new HttpCelestiaRpcAdapter({ url: url1 }),
    });
    const pub2 = new CelestiaDaBackend({
      ...BASE_BACKEND,
      rpc: new HttpCelestiaRpcAdapter({ url: url2 }),
    });
    const proof = await pub1.publish({
      headerHash,
      payloadEnvelopeCbor: envelope,
    });
    const proof2 = await pub2.publish({
      headerHash,
      payloadEnvelopeCbor: envelope,
    });
    expect(proof2.daCommitment.equals(proof.daCommitment)).toBe(true);

    const shareCommitmentBase64 = proof.daCommitment
      .subarray(8, 40)
      .toString("base64");

    let hitsPrimary = 0;
    let hitsSecondary = 0;
    const rpc1 = new HttpCelestiaRpcAdapter({
      url: url1,
      fetchImpl: (input, init) => {
        hitsPrimary += 1;
        return fetch(input, init);
      },
    });
    const rpc2 = new HttpCelestiaRpcAdapter({
      url: url2,
      fetchImpl: (input, init) => {
        hitsSecondary += 1;
        return fetch(input, init);
      },
    });

    // Read-only backend (no write rpc) rejects publish() with DaError("config")
    const reader = new CelestiaDaBackend({
      ...BASE_BACKEND,
      readRpcs: [rpc1, rpc2],
    });
    await expect(
      reader.publish({ headerHash, payloadEnvelopeCbor: envelope }),
    ).rejects.toMatchObject({ code: "config", retryable: false });

    // 1. Corruption on primary -> fails over to secondary and promotes it as sticky preferred
    primary.corruptBlob(
      11n,
      NAMESPACE.toString("base64"),
      shareCommitmentBase64,
      Buffer.from("byzantine-corrupted-data", "utf8"),
    );
    const fetched1 = await reader.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched1.payloadEnvelopeCbor.equals(envelope)).toBe(true);
    expect([hitsPrimary, hitsSecondary]).toEqual([1, 1]);

    // Sticky preferred endpoint hits secondary directly without touching primary
    const fetched2 = await reader.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched2.payloadEnvelopeCbor.equals(envelope)).toBe(true);
    expect([hitsPrimary, hitsSecondary]).toEqual([1, 2]);

    // 2. not_found (withheld) on secondary -> fails back over to restored primary
    primary.restoreBlob(
      11n,
      NAMESPACE.toString("base64"),
      shareCommitmentBase64,
    );
    secondary.withholdBlob(
      11n,
      NAMESPACE.toString("base64"),
      shareCommitmentBase64,
    );
    const fetched3 = await reader.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched3.payloadEnvelopeCbor.equals(envelope)).toBe(true);
    expect([hitsPrimary, hitsSecondary]).toEqual([2, 3]);

    // 3. Outage on secondary + publisher preflight when write rpc is down
    await secondary.close();
    const readOnlyPreflight = await reader.preflight();
    expect(readOnlyPreflight.ok).toBe(true);

    // A publisher whose write rpc is down MUST fail preflight even if readRpcs has a healthy backup
    const publisherWithDeadWrite = new CelestiaDaBackend({
      ...BASE_BACKEND,
      rpc: rpc2,
      readRpcs: [rpc2, rpc1],
    });
    expect((await publisherWithDeadWrite.preflight()).ok).toBe(false);

    // 4. Mixed corruption on primary + offline secondary -> retryable transport error with both attempts
    primary.corruptBlob(
      11n,
      NAMESPACE.toString("base64"),
      shareCommitmentBase64,
      Buffer.from("still-corrupted", "utf8"),
    );
    let mixedError: unknown;
    try {
      await reader.fetch({ headerHash, daCommitment: proof.daCommitment });
    } catch (error) {
      mixedError = error;
    }
    expect(mixedError).toBeInstanceOf(DaError);
    expect(mixedError).toMatchObject({ code: "transport", retryable: true });
    expect((mixedError as DaError).attempts).toHaveLength(2);

    // 5. Mid-flight abort inside endpoint 0 stops immediately without touching endpoint 1
    let secondaryCalledOnAbort = 0;
    const ac = new AbortController();
    const slowAbortReader = new CelestiaDaBackend({
      ...BASE_BACKEND,
      readRpcs: [
        {
          submitBlob: async () => 1n,
          getNetworkHeadHeight: async () => 1n,
          getBlob: async (_req, signal) =>
            new Promise((_resolve, reject) => {
              signal?.addEventListener(
                "abort",
                () => reject(new Error("aborted in flight")),
                { once: true },
              );
              queueMicrotask(() => ac.abort());
            }),
        },
        {
          submitBlob: async () => 1n,
          getNetworkHeadHeight: async () => 1n,
          getBlob: async () => {
            secondaryCalledOnAbort += 1;
            return null;
          },
        },
      ],
    });
    await expect(
      slowAbortReader.fetch(
        { headerHash, daCommitment: proof.daCommitment },
        { signal: ac.signal },
      ),
    ).rejects.toMatchObject({ code: "aborted", retryable: false });
    expect(secondaryCalledOnAbort).toBe(0);
  });

  it("validates CELESTIA_* env vars, enforces 0600 on token files, honors read precedence, and rotates cacheKey", () => {
    const dir = makeTempDir();
    const tokenPath = join(dir, "bridge-token");
    writeFileSync(tokenPath, "  secret-v1\n", { mode: 0o600 });
    chmodSync(tokenPath, 0o600);

    const cfg1 = resolveCelestiaEnvConfig({
      CELESTIA_RPC_URL: "http://127.0.0.1:26658",
      CELESTIA_AUTH_TOKEN_FILE: tokenPath,
      CELESTIA_RPC_TIMEOUT_MS: "15000",
      CELESTIA_GAS_PRICE: "1e-5",
    });
    expect(cfg1.writeUrl).toBe("http://127.0.0.1:26658");
    expect(cfg1.readUrls).toEqual(["http://127.0.0.1:26658"]);
    expect(cfg1.authToken).toBe("secret-v1");
    expect(cfg1.readAuthToken).toBe("secret-v1");
    expect(cfg1.timeoutMs).toBe(15_000);
    expect(cfg1.gasPrice).toBe(1e-5);
    expect(cfg1.cacheKey).not.toContain("secret-v1");

    // Rotating token file contents produces a distinct cacheKey
    writeFileSync(tokenPath, "secret-v2\n", { mode: 0o600 });
    chmodSync(tokenPath, 0o600);
    const cfg2 = resolveCelestiaEnvConfig({
      CELESTIA_RPC_URL: "http://127.0.0.1:26658",
      CELESTIA_AUTH_TOKEN_FILE: tokenPath,
      CELESTIA_RPC_TIMEOUT_MS: "15000",
      CELESTIA_GAS_PRICE: "1e-5",
    });
    expect(cfg2.authToken).toBe("secret-v2");
    expect(cfg2.cacheKey).not.toBe(cfg1.cacheKey);

    // role: "read" with CELESTIA_READ_URLS ignores write-side CELESTIA_AUTH_TOKEN_FILE
    const readOnly = resolveCelestiaEnvConfig(
      {
        CELESTIA_RPC_URL: "http://127.0.0.1:26658",
        CELESTIA_AUTH_TOKEN_FILE: join(dir, "nonexistent-write-token"),
        CELESTIA_READ_URLS:
          "https://read1.example.com, https://read2.example.com",
      },
      { role: "read" },
    );
    expect(readOnly.writeUrl).toBeUndefined();
    expect(readOnly.authToken).toBeUndefined();
    expect(readOnly.readUrls).toEqual([
      "https://read1.example.com",
      "https://read2.example.com",
    ]);

    // Explicit celestiaRpcUrl override in role: "read" takes precedence over CELESTIA_READ_URLS
    const overridden = resolveCelestiaEnvConfig(
      { CELESTIA_READ_URLS: "https://read1.example.com" },
      {
        role: "read",
        celestiaRpcUrl: "http://127.0.0.1:29999",
        celestiaAuthToken: "cli-tok",
      },
    );
    expect(overridden.readUrls).toEqual(["http://127.0.0.1:29999"]);
    expect(overridden.readAuthToken).toBe("cli-tok");

    // Loose permissions (0644), empty token file, conflict, and malformed values fail closed with DaError("config")
    chmodSync(tokenPath, 0o644);
    expectConfigError(
      () =>
        resolveCelestiaEnvConfig({
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_AUTH_TOKEN_FILE: tokenPath,
        }),
      /mode 0600/u,
    );

    chmodSync(tokenPath, 0o600);
    writeFileSync(tokenPath, "   \n", { mode: 0o600 });
    expectConfigError(
      () =>
        resolveCelestiaEnvConfig({
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_AUTH_TOKEN_FILE: tokenPath,
        }),
      /empty/u,
    );

    writeFileSync(tokenPath, "tok", { mode: 0o600 });
    const invalidEnvs: readonly [Record<string, string>, RegExp][] = [
      [
        {
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_AUTH_TOKEN: "inline",
          CELESTIA_AUTH_TOKEN_FILE: tokenPath,
        },
        /only one of/u,
      ],
      [
        {
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_READ_URLS: "http://127.0.0.1:1,,http://127.0.0.1:2",
        },
        /CELESTIA_READ_URLS/u,
      ],
      [
        {
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_GAS_PRICE: "-0.1",
        },
        /CELESTIA_GAS_PRICE/u,
      ],
      [
        {
          CELESTIA_RPC_URL: "http://127.0.0.1:26658",
          CELESTIA_RPC_TIMEOUT_MS: "0",
        },
        /CELESTIA_RPC_TIMEOUT_MS/u,
      ],
    ];
    for (const [env, pattern] of invalidEnvs) {
      expectConfigError(() => resolveCelestiaEnvConfig(env), pattern);
    }
  });

  it("isolates write vs read bearer tokens across publish, fetch, and preflight", async () => {
    const dir = makeTempDir();
    const writeTokenPath = join(dir, "write-token");
    const readTokenPath = join(dir, "read-token");
    writeFileSync(writeTokenPath, "write-only-jwt\n", { mode: 0o600 });
    chmodSync(writeTokenPath, 0o600);
    writeFileSync(readTokenPath, "read-only-jwt\n", { mode: 0o600 });
    chmodSync(readTokenPath, 0o600);

    const writeServer = track(
      new MockCelestiaServer({
        authToken: "write-only-jwt",
        initialHeight: 20n,
      }),
    );
    const publicReadServer = track(
      new MockCelestiaServer({ initialHeight: 20n }),
    );
    const authReadServer = track(
      new MockCelestiaServer({
        authToken: "read-only-jwt",
        initialHeight: 20n,
      }),
    );
    const writeUrl = await writeServer.start();
    const publicReadUrl = await publicReadServer.start();
    const authReadUrl = await authReadServer.start();

    const { headerHash, envelope } = await makeRealEnvelope();
    // Seed both read servers with the same blob at height 21
    for (const [url, token] of [
      [publicReadUrl, undefined],
      [authReadUrl, "read-only-jwt"],
    ] as const) {
      const seeder = new CelestiaDaBackend({
        ...BASE_BACKEND,
        rpc: new HttpCelestiaRpcAdapter({
          url,
          ...(token === undefined ? {} : { authToken: token }),
        }),
      });
      await seeder.publish({ headerHash, payloadEnvelopeCbor: envelope });
    }

    // 1. Separate tokenless read URL must NEVER receive write-only-jwt on preflight or fetch
    const seenPublicReadAuth: (string | null)[] = [];
    const spyingFetch: typeof globalThis.fetch = async (input, init) => {
      const target = typeof input === "string" ? input : input.toString();
      if (target === publicReadUrl) {
        seenPublicReadAuth.push(
          new Headers(init?.headers).get("authorization"),
        );
      }
      return fetch(input, init);
    };

    const publisher = createCelestiaDaBackendFromEnv({
      ...BASE_BACKEND,
      env: {
        CELESTIA_RPC_URL: writeUrl,
        CELESTIA_AUTH_TOKEN_FILE: writeTokenPath,
        CELESTIA_READ_URLS: publicReadUrl,
      },
      fetchImpl: spyingFetch,
    });

    expect((await publisher.preflight()).ok).toBe(true);
    const proof = await publisher.publish({
      headerHash,
      payloadEnvelopeCbor: envelope,
    });
    const fetched = await publisher.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(fetched.payloadEnvelopeCbor.equals(envelope)).toBe(true);
    expect(seenPublicReadAuth).toEqual([null, null]);

    // 2. Explicit CELESTIA_READ_AUTH_TOKEN_FILE authenticates protected read endpoints
    const authReader = createCelestiaDaBackendFromEnv({
      ...BASE_BACKEND,
      role: "read",
      env: {
        CELESTIA_READ_URLS: authReadUrl,
        CELESTIA_READ_AUTH_TOKEN_FILE: readTokenPath,
      },
    });
    const authFetched = await authReader.fetch({
      headerHash,
      daCommitment: proof.daCommitment,
    });
    expect(authFetched.payloadEnvelopeCbor.equals(envelope)).toBe(true);
  });
});
