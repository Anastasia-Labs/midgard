import { readFile } from "node:fs/promises";

import { CLIENT_ACTIVE_MAX } from "mg-sequencer/commands/listen-http-rate-limit";
import { describe, expect, it } from "vitest";

import { parseE2EL2StressConfig } from "../src/commands/e2e-stress-l2-throughput/config.parse-e2-el2-stress-config.js";
import { parseE2EL2StressConfigArtifact } from "../src/commands/e2e-stress-l2-throughput/config-artifact.js";
import { E2E_L2_STRESS_ROUTE_LABELS } from "../src/commands/e2e-stress-l2-throughput/route.js";
import { runE2EL2StressThroughput } from "../src/commands/e2e-stress-l2-throughput/run.js";
import { parseE2EL2StressSummary } from "../src/commands/e2e-stress-l2-throughput/summary-artifact.parse-e2-el2-stress-summary.js";
import {
  fakeUtxo,
  makeClock,
  makeTempDir,
  OTHER_TEST_SEED,
  responseJson,
  TEST_SEED,
  txHashForIndex,
} from "./e2e-stress-l2-throughput.e2e-stress-l2-throughput-config.js";

describe("e2e-stress-l2-throughput drill route", () => {
  // Each drill route is evidence of one kind only (functional through the
  // ingress as one client, or node capacity over the socket), always with
  // the node's rate limits on.
  const openLoop = {
    loadModel: "open-loop-upper-bound",
    corpusPath: "/corpus.ndjson",
  } as const;
  it.each([
    [
      "an open-loop run through the ingress",
      {
        route: "public-ingress",
        endpoint: "https://node.example",
        ...openLoop,
      },
      "closed-loop functional check",
    ],
    [
      "a plain-HTTP ingress endpoint",
      { route: "public-ingress", endpoint: "http://node.example" },
      "https:// endpoint",
    ],
    [
      "a socket on the ingress route",
      {
        route: "public-ingress",
        endpoint: "https://node.example",
        nodeSocket: "/run/node.sock",
      },
      "--node-socket applies only with --route node",
    ],
    [
      "a socket without a route",
      { nodeSocket: "/run/node.sock" },
      "--node-socket applies only with --route node",
    ],
    [
      "a closed-loop node capacity run",
      {
        route: "node",
        endpoint: "http://localhost",
        nodeSocket: "/run/n.sock",
      },
      "open-loop capacity run",
    ],
    [
      "a node route without its socket",
      { route: "node", endpoint: "http://localhost", ...openLoop },
      "--route node needs --node-socket",
    ],
    [
      "a relative socket path",
      {
        route: "node",
        endpoint: "http://localhost",
        nodeSocket: "node.sock",
        ...openLoop,
      },
      "--route node needs --node-socket",
    ],
    [
      "TLS over the node's plain socket",
      {
        route: "node",
        endpoint: "https://node.example",
        nodeSocket: "/run/node.sock",
        ...openLoop,
      },
      "plain HTTP",
    ],
    [
      "an unknown route",
      { route: "ingress", endpoint: "https://node.example" },
      "--route must be one of",
    ],
    [
      "a closed-loop mg-node capacity run",
      { route: "mg-node", endpoint: "http://127.0.0.1:4000" },
      "open-loop production-topology capacity run",
    ],
    [
      "a socket on the mg-node route",
      {
        route: "mg-node",
        endpoint: "http://127.0.0.1:4000",
        nodeSocket: "/run/node.sock",
        ...openLoop,
      },
      "--node-socket applies only with --route node",
    ],
    [
      "a non-loopback endpoint on the mg-node route",
      { route: "mg-node", endpoint: "http://node.example:4000", ...openLoop },
      "IPv4 loopback source addresses",
    ],
    [
      "an HTTPS endpoint on the mg-node route",
      { route: "mg-node", endpoint: "https://127.0.0.1:4000", ...openLoop },
      "IPv4 loopback source addresses",
    ],
  ])("refuses %s", (_case, options, message) => {
    expect(() =>
      parseE2EL2StressConfig({ walletSeedPhrase: TEST_SEED, ...options }),
    ).toThrow(message);
  });

  it.each([
    { route: "public-ingress", endpoint: "https://node.example" },
    {
      route: "node",
      endpoint: "http://localhost",
      nodeSocket: "/run/node.sock",
      ...openLoop,
    },
    {
      route: "mg-node",
      endpoint: "http://127.0.0.1:4000",
      ...openLoop,
    },
  ])("refuses the $route route with the node's rate limits off", (options) => {
    expect(() =>
      parseE2EL2StressConfig({
        walletSeedPhrase: TEST_SEED,
        env: { HTTP_RATE_LIMIT_ENABLED: "false" },
        ...options,
      }),
    ).toThrow("rate limits on");
  });

  // The sequencer serves `/submit` only; `/utxos` and `/tx-status` are an
  // `mg-node`'s.
  it("reads wallets and transaction status from the read endpoint and submits to the sequencer", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock();
    const config = parseE2EL2StressConfig({
      endpoint: "http://sequencer.example",
      readEndpoint: "http://node.example/",
      mode: "parallel-fanout",
      count: "1",
      concurrency: "1",
      stressWalletSeedPhraseEnvs: ["STRESS_A"],
      env: { STRESS_A: OTHER_TEST_SEED },
      outDir,
      pollIntervalMs: "1",
    });
    const read: string[] = [];
    const submitted: (string | undefined)[][] = [];
    const result = await runE2EL2StressThroughput(config, {
      submitTransfer: async (request) => {
        submitted.push([
          request.config.nodeEndpoint,
          request.config.readEndpoint,
        ]);
        return {
          txId: txHashForIndex(request.index + 1),
          status: "queued",
          senderAddress: request.walletAddress,
          destinationAddress: request.destinationAddress,
          selectedInputs: [`${"22".repeat(32)}#0`],
          requestedAssets: { lovelace: 1_000_000n },
          changeAssets: { lovelace: 9_000_000n },
          walletSeedSource: request.walletSeedSource,
          nodeEndpoint: request.config.nodeEndpoint,
        };
      },
      fetch: (async (input: RequestInfo | URL) => {
        read.push(String(input));
        return responseJson({ status: "committed" });
      }) as typeof fetch,
      fetchUtxos: async (endpoint) => {
        read.push(`${endpoint}/utxos`);
        return [fakeUtxo];
      },
      now: clock.now,
      sleep: clock.sleep,
    });
    expect(submitted).toEqual([
      ["http://sequencer.example", "http://node.example"],
    ]);
    expect(read).toEqual([
      "http://node.example/utxos",
      `http://node.example/tx-status?tx_hash=${txHashForIndex(1)}`,
    ]);
    const parsedConfig = JSON.parse(
      await readFile(result.configJsonPath, "utf8"),
    ) as Record<string, unknown>;
    expect(parsedConfig).toMatchObject({
      nodeEndpoint: "http://sequencer.example",
      readEndpoint: "http://node.example",
    });
  });

  it("defaults the read endpoint to MIDGARD_READ_URL, then to the submit endpoint", () => {
    const parse = (env: NodeJS.ProcessEnv) =>
      parseE2EL2StressConfig({
        walletSeedPhrase: TEST_SEED,
        endpoint: "http://sequencer.example",
        env,
      }).readEndpoint;
    expect(parse({ MIDGARD_READ_URL: "http://node.example" })).toBe(
      "http://node.example",
    );
    expect(parse({})).toBe("http://sequencer.example");
  });

  it("labels a public-ingress drill as one-client functional evidence in every artifact", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock();
    const config = parseE2EL2StressConfig({
      route: "public-ingress",
      endpoint: "https://node.example",
      walletSeedPhrase: TEST_SEED,
      count: "1",
      outDir,
      pollIntervalMs: "1",
    });
    const result = await runE2EL2StressThroughput(config, {
      submitTransfer: async (request) => ({
        txId: txHashForIndex(request.index + 1),
        status: "queued",
        senderAddress: request.walletAddress,
        destinationAddress: request.destinationAddress,
        selectedInputs: [`${"22".repeat(32)}#0`],
        requestedAssets: { lovelace: 1_000_000n },
        changeAssets: { lovelace: 9_000_000n },
        walletSeedSource: request.walletSeedSource,
        nodeEndpoint: request.config.nodeEndpoint,
      }),
      fetch: (async () =>
        responseJson({ status: "committed" })) as unknown as typeof fetch,
      fetchUtxos: async () => [fakeUtxo],
      now: clock.now,
      sleep: clock.sleep,
    });
    const route = {
      kind: "public-ingress",
      label: E2E_L2_STRESS_ROUTE_LABELS["public-ingress"],
      clientActiveMax: CLIENT_ACTIVE_MAX,
    };
    const parsedConfig = JSON.parse(
      await readFile(result.configJsonPath, "utf8"),
    ) as Record<string, unknown>;
    expect(parsedConfig.route).toEqual(route);
    expect(parseE2EL2StressConfigArtifact(parsedConfig)).toEqual(parsedConfig);
    const nodeRoute = {
      kind: "node",
      label: E2E_L2_STRESS_ROUTE_LABELS.node,
      clientActiveMax: CLIENT_ACTIVE_MAX,
      socketPath: "/run/node.sock",
      clientSpread: 1,
    };
    // A closed-loop run cannot claim node capacity.
    expect(() =>
      parseE2EL2StressConfigArtifact({ ...parsedConfig, route: nodeRoute }),
    ).toThrow("evidence only for loadModel open-loop-upper-bound");
    const parsedSummary = JSON.parse(
      await readFile(result.summaryJsonPath, "utf8"),
    ) as Record<string, unknown>;
    expect(parsedSummary.route).toEqual(route);
    expect(parseE2EL2StressSummary(parsedSummary)).toEqual(parsedSummary);
    await expect(
      readFile(result.summaryMarkdownPath, "utf8"),
    ).resolves.toContain(`- evidence: ${route.label} (route public-ingress`);
    // Nor under either label.
    expect(() =>
      parseE2EL2StressSummary({
        ...parsedSummary,
        route: { ...route, label: E2E_L2_STRESS_ROUTE_LABELS.node },
      }),
    ).toThrow("label must be");
    expect(() =>
      parseE2EL2StressSummary({
        ...parsedSummary,
        route: nodeRoute,
      }),
    ).toThrow("evidence only for loadModel open-loop-upper-bound");
  });

  it("sizes the mg-node route loopback client spread for 5,000 TPS sustained", () => {
    const config = parseE2EL2StressConfig({
      route: "mg-node",
      endpoint: "http://127.0.0.1:4000",
      readEndpoint: "http://127.0.0.1:4000",
      metricsEndpoint: "http://127.0.0.1:9464/metrics",
      challengerEndpoint: "http://127.0.0.1:8372",
      mgNodeProjectionDbPath: "/tmp/projection.sqlite",
      loadModel: "open-loop-upper-bound",
      corpusPath: "/tmp/corpus.ndjson",
      corpusShape: "chain",
      targetRateTps: "5000",
      openLoopDurationMs: "30000",
      openLoopMaxInFlight: "512",
    });
    expect(config.route).toEqual({
      kind: "mg-node",
      label: E2E_L2_STRESS_ROUTE_LABELS["mg-node"],
      clientActiveMax: CLIENT_ACTIVE_MAX,
      clientSpread: 200,
    });
    expect(config.metricsEndpoint).toBe("http://127.0.0.1:9464/metrics");
    expect(config.challengerEndpoint).toBe("http://127.0.0.1:8372");
    expect(config.mgNodeProjectionDbPath).toBe("/tmp/projection.sqlite");
  });

  it("requires an explicit mg-node endpoint (or MIDGARD_READ_URL) and rejects open-loop verification flags in closed-loop mode", () => {
    expect(() =>
      parseE2EL2StressConfig({
        route: "mg-node",
        ...openLoop,
        env: { MIDGARD_NODE_URL: "http://127.0.0.1:3000" },
      }),
    ).toThrow("--route mg-node requires an explicit --endpoint");

    const fromReadEnv = parseE2EL2StressConfig({
      route: "mg-node",
      ...openLoop,
      env: {
        MIDGARD_NODE_URL: "http://127.0.0.1:3000",
        MIDGARD_READ_URL: "http://127.0.0.1:3001",
      },
    });
    expect(fromReadEnv.nodeEndpoint).toBe("http://127.0.0.1:3001");
    expect(fromReadEnv.readEndpoint).toBe("http://127.0.0.1:3001");

    for (const extra of [
      { challengerEndpoint: "http://127.0.0.1:8372" },
      { mgNodeProjectionDbPath: "/tmp/projection.sqlite" },
      { verifyMgNodeInclusions: true },
      { metricsEndpoint: "http://127.0.0.1:9464/metrics" },
    ]) {
      expect(() =>
        parseE2EL2StressConfig({
          walletSeedPhrase: TEST_SEED,
          ...extra,
        }),
      ).toThrow("require --load-model open-loop-upper-bound");
    }
  });
});
