import { readFileSync } from "node:fs";
import { join } from "node:path";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { parseWatcherProcessConfig } from "mg-challenger";
import { afterEach, expect, it } from "vitest";

import {
  renderWatcherCompose,
  stackWatcherProcessConfig,
} from "../src/full-stack/watcher-services.js";
import {
  RecordingProcesses,
  removeStackFixtures,
  stackEnvironment,
  stackFixture,
} from "./full-stack-fixtures.js";

afterEach(removeStackFixtures);

const secrets = {
  WATCHER_PROVER_KEY_FILE: "/private/prover",
  WATCHER_AVAILABILITY_KEY_FILE: "/private/availability",
};
const mount = (source: string, target: string) => ({
  type: "bind",
  source,
  target,
});
/** `docker compose config --format json` for demo/mg-challenger/compose.yaml. */
const rendered = (files: Record<string, string>) => ({
  services: {
    watcher: {
      image: "midgard-watcher:local",
      // The standalone default: the public build and its release inputs.
      build: {
        context: "/checkout/demo",
        dockerfile: "mg-challenger/Dockerfile",
        additional_contexts: { "release-source": "/checkout" },
      },
      volumes: [
        mount(
          "/checkout/config/watcher-process.json",
          "/etc/midgard/watcher-process.json",
        ),
        mount(
          "/checkout/config/watcher-runtime.json",
          "/etc/midgard/watcher-runtime.json",
        ),
        mount("/checkout/bundles", "/etc/midgard/bundles"),
        mount("/l1/ipc", "/ipc"),
        mount("/l1/config", "/cardano-config"),
        mount(files.WATCHER_PROVER_KEY_FILE!, "/run/secrets/prover_key"),
        mount(
          files.WATCHER_AVAILABILITY_KEY_FILE!,
          "/run/secrets/availability_key",
        ),
      ],
    },
  },
  volumes: {
    "watcher-state": { name: "midgard-watcher_watcher-state" },
  },
});
async function watcher(files = secrets) {
  const { config } = await stackFixture();
  const env = {
    ...stackEnvironment(config),
    // A node environment key the watcher must never see.
    WATCHER_PROVER_KEY_FILE: "/node/prover",
    MIDGARD_WATCHER_IMAGE: "watcher:node-env",
  };
  const processes = new RecordingProcesses(config, env);
  processes.responses["watcher-compose-configuration"] = rendered(files);
  const render = () =>
    renderWatcherCompose(processes, {
      env: secrets,
      operationsEndpoint: "http://127.0.0.1:17402",
      l1Directory: "/stack/cardano",
    });
  return { config, processes, render };
}

it("renders the watcher from its own env file and the template ports only", async () => {
  const { config, processes, render } = await watcher();
  const source = await render();
  const [call] = processes.calls;
  // Host scope: no node stack variable reaches the watcher's Compose rendering.
  expect(call!.scope).toBe("host");
  expect(call!.overrides).toEqual({
    ...secrets,
    MIDGARD_L1_CONFIG_DIR: "/stack/cardano",
    MIDGARD_L1_IPC_DIR: join(config.nodeRoot, "cardano/ipc"),
    WATCHER_OPERATIONS_PORT: "17402",
  });
  expect(call!.args).toContain(config.watcher.composeEnvFile);
  expect(Object.keys(source.services)).toEqual(["watcher"]);
  expect(source.services.watcher!.image).toBe(
    "midgard-watcher:${COMPOSE_PROJECT_NAME}",
  );
  expect(source.services.watcher!.build).toEqual({
    context: join(config.nodeRoot, ".."),
    dockerfile: "mg-challenger/Dockerfile",
    target: "checkout-profile",
  });
  expect(source.volumes["watcher-state"]).toEqual({});
});
it("refuses a secret mount that differs from the validated env file", async () => {
  const { render } = await watcher({
    ...secrets,
    WATCHER_PROVER_KEY_FILE: "/node/prover",
  });
  await expect(render()).rejects.toThrow("/run/secrets/prover_key");
});
it("refuses watcher ports that are implicit or already taken", async () => {
  const { config, processes } = await watcher();
  const endpoints = { env: secrets, l1Directory: "/stack/cardano" };
  await expect(
    renderWatcherCompose(processes, {
      ...endpoints,
      operationsEndpoint: "http://127.0.0.1",
    }),
  ).rejects.toThrow("explicit port");
  await expect(
    renderWatcherCompose(processes, {
      ...endpoints,
      operationsEndpoint: `http://127.0.0.1:${config.da.ports.committeeApiBase}`,
    }),
  ).rejects.toThrow("must differ");
});

/**
 * The operator template the Preprod stack example names, at the compiled
 * deployment profile's finality depth, which the watcher requires.
 */
const exampleTemplate = () => {
  const template = JSON.parse(
    readFileSync(
      new URL(
        "../../mg-challenger/watcher-process.example.json",
        import.meta.url,
      ),
      "utf8",
    ),
  );
  template.watcherConfig.l1.finality.depth =
    DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth;
  return template;
};
const runFacts = {
  genesisIdentitySha256: "11".repeat(32),
  publicDaMultiaddr:
    "/dns4/retained.example/tcp/443/p2p/12D3KooWDpJ7As7BWAwRMfu1VU2WCqNjvq387JEYKDBj4kx6nXTN",
  stackLoopbackPeers: false,
};
it("starts the stack watcher at the run's L1 origin, never the template's", () => {
  const template = exampleTemplate();
  const l1Origin = { slot: 4242, blockHash: "ab".repeat(32) };
  const { config } = stackWatcherProcessConfig(template, {
    ...runFacts,
    l1Origin,
  });
  expect(config.watcherConfig.l1.origin).toEqual(l1Origin);
  expect(config.watcherConfig.l1.source.chainSync.genesisIdentitySha256).toBe(
    runFacts.genesisIdentitySha256,
  );
  expect(config.watcherConfig.da.peers.map((peer) => peer.multiaddr)).toEqual([
    runFacts.publicDaMultiaddr,
  ]);
});
it("writes a watcher configuration the watcher itself accepts", () => {
  const { input } = stackWatcherProcessConfig(exampleTemplate(), {
    ...runFacts,
    l1Origin: { slot: 4242, blockHash: "ab".repeat(32) },
  });
  const written = JSON.parse(JSON.stringify(input));
  expect(parseWatcherProcessConfig(written).watcherConfig.da.peers).toEqual([
    expect.objectContaining({ multiaddr: runFacts.publicDaMultiaddr }),
  ]);
});
it("starts a preprod-testing stack's watcher on the stack's own loopback retained DA", () => {
  const loopback =
    "/ip4/127.0.0.1/tcp/39003/p2p/12D3KooWDpJ7As7BWAwRMfu1VU2WCqNjvq387JEYKDBj4kx6nXTN";
  const { config } = stackWatcherProcessConfig(exampleTemplate(), {
    ...runFacts,
    publicDaMultiaddr: loopback,
    l1Origin: { slot: 4242, blockHash: "ab".repeat(32) },
    stackLoopbackPeers: true,
  });
  expect(config.watcherConfig.targetNetwork).toBe("Preprod");
  expect(config.watcherConfig.da.peers.map((peer) => peer.multiaddr)).toEqual([
    loopback,
  ]);
});
it("refuses to generate the stack watcher's configuration without the run's L1 origin", () => {
  expect(() =>
    stackWatcherProcessConfig(exampleTemplate(), {
      ...runFacts,
      l1Origin: undefined,
    }),
  ).toThrow("the deployment's L1 origin (l1.origin) is unknown");
});
