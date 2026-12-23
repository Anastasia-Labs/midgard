/**
 * The monitoring a public stack generates, read by the images it runs:
 * `promtool` and `amtool` load the generated files at the paths, and as the
 * user, the services give them. This catches a scrape job, rule file, secret
 * or route that Prometheus or Alertmanager would refuse or send elsewhere;
 * the rules themselves are tested by config/public-alert-rules.test.yml.
 */
import { execFile } from "node:child_process";
import {
  copyFile,
  mkdir,
  readFile,
  symlink,
  writeFile,
} from "node:fs/promises";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

import { afterEach, describe, expect, it } from "vitest";

import type { StackConfig } from "../src/full-stack/config.js";
import { publicRuntimeInputs } from "../src/full-stack/public-inputs.js";
import {
  missingAlertWarnings,
  PROMETHEUS_IMAGE,
  publicMonitoringServices,
} from "../src/full-stack/public-monitoring.js";
import { runtimeInputDigest } from "../src/full-stack/runtime.js";
import {
  RecordingProcesses,
  removeStackFixtures,
  stackEnvironment,
  stackFixture,
} from "./full-stack-fixtures.js";

afterEach(removeStackFixtures);

type Service = {
  image: string;
  user: string;
  command: string[];
  volumes: string[];
  ports?: string[];
  network_mode?: string;
  networks?: Record<string, unknown>;
  mem_limit?: string;
  labels: Record<string, string>;
};

const packageRoot = fileURLToPath(new URL("..", import.meta.url));

/** `midgard-user-cli` and the workspace packages it depends on. */
const USER_CLI_PACKAGES = [
  "midgard-user-cli",
  "lucid-midgard",
  "midgard-core",
  "midgard-sdk",
  "midgard-validation",
];

/** A checkout with this one's rules and manifests, whose builds are empty. */
async function builtCheckout(demo: string) {
  const packages = join(packageRoot, "..");
  const build = async (path: string) => {
    await mkdir(dirname(join(demo, path)), { recursive: true });
    await writeFile(join(demo, path), "");
  };
  await build("midgard-node-tools/dist/transfer-check.js");
  await symlink(
    join(packageRoot, "config"),
    join(demo, "midgard-node-tools/config"),
  );
  for (const name of ["mg-sequencer", "mg-challenger"])
    await symlink(join(packages, name), join(demo, name));
  for (const name of USER_CLI_PACKAGES) {
    await build(`${name}/dist/index.js`);
    await copyFile(
      join(packages, name, "package.json"),
      join(demo, name, "package.json"),
    );
  }
}

/** A stack in such a checkout: `services()` generates its monitoring. */
async function monitoredStack(
  edit: (config: StackConfig, directory: string) => void = () => {},
) {
  const { config, directory } = await stackFixture();
  const env = {
    ...stackEnvironment(config),
    MIDGARD_PUBLIC_API_ORIGIN: "https://node.example.test",
    MIDGARD_PUBLIC_READ_IMAGE: "registry.example/mg-node@sha256:00",
    MIDGARD_ATTACHED_NODE_METRICS_HOST_PORT: "9564",
  };
  const file = (name: string) => join(directory, name);
  await builtCheckout(file("demo"));
  config.nodeRoot = file("demo/mg-sequencer");
  for (const [name, text] of [
    ["webhook", "https://alerts.example.test/hook"],
    ["heartbeat", "https://heartbeat.example.test/ping"],
    ["seed", "a seed"],
    ["ca.pem", "a certificate"],
  ] as const)
    await writeFile(file(name), text, { mode: 0o600 });
  config.public = {
    nodeConfigFile: file("node.yaml"),
    tlsCertFile: file("cert.pem"),
    tlsKeyFile: file("key.pem"),
    tlsCaFile: file("ca.pem"),
    trustRootsFile: file("roots.json"),
    blueprintClassificationFile: file("classification.json"),
    releaseDirectory: file("release"),
    ingressHostPort: null,
    alertWebhookUrlFile: file("webhook"),
    alertHeartbeatUrlFile: file("heartbeat"),
    transferCheckSeedFile: file("seed"),
    site: null,
    retainedDaHost: "retained-da.example.test",
  };
  edit(config, directory);
  const servicesDirectory = file("services");
  await mkdir(servicesDirectory);
  const processes = new RecordingProcesses(config, env);
  return {
    config,
    demo: file("demo"),
    inputDigest: () => runtimeInputDigest(processes),
    services: async () =>
      (await publicMonitoringServices(
        processes,
        "http://127.0.0.1:3500",
        servicesDirectory,
      )) as Record<string, Service>,
  };
}

const monitoring = async (...input: Parameters<typeof monitoredStack>) =>
  (await monitoredStack(...input)).services();

/** Runs one of a service's image's tools with that service's user and files. */
const tool = async (service: Service, name: string, ...args: string[]) =>
  (
    await promisify(execFile)("docker", [
      ...["run", "--rm", "--network", "none", "--user", service.user],
      ...service.volumes.flatMap((volume) => ["--volume", volume]),
      ...["--entrypoint", name, service.image, ...args],
    ])
  ).stdout;

/** The host's file behind a path in a service. */
const mounted = (service: Service, path: string) =>
  service.volumes.find((volume) => volume.includes(`:${path}:`))?.split(":")[0];

type Targets = { static_configs: { targets: string[] }[] };

async function prometheusConfig(service: Service) {
  const path = mounted(service, "/etc/prometheus/prometheus.yml")!;
  return JSON.parse(await readFile(path, "utf8")) as {
    alerting: { alertmanagers: Targets[] };
    scrape_configs: (Targets & { job_name: string })[];
  };
}

/** `job target` of every target the generated Prometheus configuration scrapes. */
const targets = async (service: Service) =>
  (await prometheusConfig(service)).scrape_configs.flatMap(
    ({ job_name, static_configs }) =>
      static_configs.flatMap((entry) =>
        entry.targets.map((target) => `${job_name} ${target}`),
      ),
  );

/** The host's file with the URL each receiver sends to. */
async function receiverUrls(service: Service) {
  const path = mounted(service, "/etc/alertmanager/alertmanager.yml")!;
  const { receivers } = JSON.parse(await readFile(path, "utf8")) as {
    receivers: { name: string; webhook_configs: { url_file: string }[] }[];
  };
  return Object.fromEntries(
    receivers.map(({ name, webhook_configs }) => [
      name,
      webhook_configs.map(({ url_file }) => mounted(service, url_file)),
    ]),
  );
}

/** Where the generated Alertmanager configuration sends an alert with the labels. */
async function routes(service: Service) {
  const config = "/etc/alertmanager/alertmanager.yml";
  await tool(service, "amtool", "check-config", config);
  return async (...labels: string[]) =>
    (
      await tool(
        service,
        ...(["amtool", "config", "routes", "test"] as const),
        `--config.file=${config}`,
        ...labels,
      )
    ).trim();
}

describe("a public stack's monitoring", () => {
  it("scrapes every service with the sequencer's, the watcher's and the stack's rules", async () => {
    const {
      "public-prometheus": prometheus,
      "public-alertmanager": alertmanager,
    } = await monitoring();
    const { alerting } = await prometheusConfig(prometheus!);
    expect(alertmanager!.command).toContain(
      `--web.listen-address=${alerting.alertmanagers[0]!.static_configs[0]!.targets[0]}`,
    );
    expect(await targets(prometheus!)).toEqual([
      "midgard_nodes 127.0.0.1:9464",
      // The second operator's node.
      "midgard_nodes 127.0.0.1:9564",
      "watcher 127.0.0.1:3500",
      "mg-node 127.0.0.1:9465",
      // The two members of the example configuration.
      "da-committee 127.0.0.1:8787",
      "da-committee 127.0.0.1:8788",
      "transfer-check 127.0.0.1:9466",
    ]);
    const checked = await tool(
      prometheus!,
      "promtool",
      "check",
      "config",
      "/etc/prometheus/prometheus.yml",
    );
    for (const rules of ["sequencer", "watcher", "stack"])
      expect(checked).toMatch(
        new RegExp(`rules/${rules}.yml\\n  SUCCESS: \\d+ rules found`, "u"),
      );
  });
  it("leaves out the user check when it has no seed", async () => {
    const services = await monitoring((config) => {
      config.public!.transferCheckSeedFile = null;
    });
    expect(Object.keys(services)).toEqual([
      "public-prometheus",
      "public-alertmanager",
    ]);
    expect(await targets(services["public-prometheus"]!)).not.toContainEqual(
      expect.stringContaining("transfer-check"),
    );
  });
  it("sends pages and warnings to the operator and the Watchdog to the heartbeat alone", async () => {
    const { config, services } = await monitoredStack();
    const { "public-alertmanager": alertmanager } = await services();
    expect(await receiverUrls(alertmanager!)).toEqual({
      operator: [config.public!.alertWebhookUrlFile],
      heartbeat: [config.public!.alertHeartbeatUrlFile],
    });
    const route = await routes(alertmanager!);
    expect(await route("alertname=Any", "severity=critical")).toBe("operator");
    expect(await route("alertname=Any", "severity=warning")).toBe("operator");
    expect(await route("alertname=Watchdog", "severity=none")).toBe(
      "heartbeat",
    );
  });
  it("starts without alert URLs, and never sends the Watchdog to the webhook", async () => {
    const { "public-alertmanager": silent } = await monitoring((config) => {
      config.public!.alertWebhookUrlFile = null;
      config.public!.alertHeartbeatUrlFile = null;
    });
    await routes(silent!);
    expect(silent!.volumes.join("\n")).not.toContain("/run/secrets");
    const { "public-alertmanager": noHeartbeat } = await monitoring(
      (config) => {
        config.public!.alertHeartbeatUrlFile = null;
      },
    );
    expect((await receiverUrls(noHeartbeat!)).heartbeat).toEqual([]);
    const route = await routes(noHeartbeat!);
    expect(await route("alertname=Watchdog", "severity=none")).toBe(
      "heartbeat",
    );
  });
  it("publishes nothing beyond the host's loopback and bounds each service's memory", async () => {
    for (const [name, service] of Object.entries(await monitoring())) {
      if (service.network_mode === "host")
        expect(service.command, name).toContainEqual(
          expect.stringMatching(/^--web\.listen-address=127\.0\.0\.1:\d+$/u),
        );
      for (const port of service.ports ?? [])
        expect(port, name).toMatch(/^127\.0\.0\.1:/u);
      expect(service.mem_limit, name).toBeDefined();
    }
  });
  it("gives the user check no node configuration and only the ingress's network", async () => {
    const { "transfer-check": check } = await monitoring();
    expect(check!.networks).toEqual({ public_ingress: {} });
    expect(check!.command).toContain("https://node.example.test:8443");
    // The sequencer's directory holds the stack's .env.
    expect(check!.volumes.join("\n")).not.toContain("mg-sequencer:");
  });
  it.each([
    "midgard-node-tools/dist/transfer-check.js",
    "midgard-user-cli/dist/index.js",
    // One of the packages the CLI depends on.
    "midgard-sdk/dist/index.js",
  ])(
    "generates the services again, and Compose recreates the user check, when %s is rebuilt",
    async (built) => {
      const { services, inputDigest, demo } = await monitoredStack();
      const state = async () => ({
        digest: await inputDigest(),
        labels: (await services())["transfer-check"]!.labels,
      });
      const before = await state();
      expect(await state()).toEqual(before);
      await writeFile(join(demo, built), "a new build");
      const after = await state();
      expect(after.digest).not.toBe(before.digest);
      expect(after.labels).not.toEqual(before.labels);
    },
  );
  it("neither warns a second operator attached to the stack nor reads the stack's monitoring inputs for it", async () => {
    const { config } = await monitoredStack();
    const attached = { ...config, attachedTo: config };
    const own = await publicRuntimeInputs(attached);
    const monitored = [
      config.public!.alertWebhookUrlFile,
      config.public!.alertHeartbeatUrlFile,
      config.public!.transferCheckSeedFile,
      join(config.nodeRoot, "alert-rules.yml"),
    ];
    expect(await publicRuntimeInputs(config)).toEqual(
      expect.arrayContaining([...own, ...monitored]),
    );
    for (const path of monitored) expect(own).not.toContain(path);

    config.public!.alertWebhookUrlFile = null;
    config.public!.alertHeartbeatUrlFile = null;
    expect(missingAlertWarnings(config)).toHaveLength(2);
    expect(missingAlertWarnings(attached)).toEqual([]);
  });
  it("alerts as config/public-alert-rules.test.yml expects", async () => {
    await promisify(execFile)("docker", [
      ...["run", "--rm", "--network", "none", "--entrypoint", "promtool"],
      ...["--volume", `${join(packageRoot, "config")}:/config:ro`],
      ...[PROMETHEUS_IMAGE, "test", "rules"],
      "/config/public-alert-rules.test.yml",
    ]);
  });
});
