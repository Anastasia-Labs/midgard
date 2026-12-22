/**
 * The monitoring a public stack generates, read by the images it runs:
 * `promtool` and `amtool` load the generated files at the paths, and as the
 * user, the services give them. This catches a scrape job, rule file, secret
 * or route that Prometheus or Alertmanager would refuse or send elsewhere;
 * the rules themselves are tested by config/public-alert-rules.test.yml.
 */
import { execFile } from "node:child_process";
import { mkdir, readdir, symlink, writeFile } from "node:fs/promises";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { promisify } from "node:util";

import { afterEach, describe, expect, it } from "vitest";

import type { StackConfig } from "../src/full-stack/config.js";
import {
  PROMETHEUS_IMAGE,
  publicMonitoringServices,
} from "../src/full-stack/public-monitoring.js";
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

/** This checkout's packages, whose user check a test can build. */
async function checkoutWithCheck(demo: string) {
  const packages = join(packageRoot, "..");
  const check = join(demo, "midgard-node-tools/dist/transfer-check.js");
  await mkdir(dirname(check), { recursive: true });
  await writeFile(check, "");
  for (const name of await readdir(packages))
    if (name !== "midgard-node-tools")
      await symlink(join(packages, name), join(demo, name));
  await symlink(
    join(packageRoot, "config"),
    join(demo, "midgard-node-tools/config"),
  );
  return { nodeRoot: join(demo, "mg-sequencer"), check };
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
  };
  const file = (name: string) => join(directory, name);
  const checkout = await checkoutWithCheck(file("demo"));
  config.nodeRoot = checkout.nodeRoot;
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
    retainedDaHost: "retained-da.example.test",
  };
  edit(config, directory);
  const servicesDirectory = file("services");
  await mkdir(servicesDirectory);
  const processes = new RecordingProcesses(config, env);
  return {
    check: checkout.check,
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

/** `job target` of every target the generated Prometheus configuration scrapes. */
async function targets(service: Service) {
  const config = "/etc/prometheus/prometheus.yml";
  await tool(service, "promtool", "check", "config", config);
  const text = await tool(service, "cat", config);
  const { scrape_configs: jobs } = JSON.parse(text) as {
    scrape_configs: {
      job_name: string;
      static_configs: { targets: string[] }[];
    }[];
  };
  return jobs.flatMap(({ job_name, static_configs }) =>
    static_configs.flatMap((entry) =>
      entry.targets.map((target) => `${job_name} ${target}`),
    ),
  );
}

describe("a public stack's monitoring", () => {
  it("scrapes every service with the sequencer's, the watcher's and the stack's rules", async () => {
    const { "public-prometheus": prometheus } = await monitoring();
    expect(await targets(prometheus!)).toEqual([
      "midgard_nodes 127.0.0.1:9464",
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
    const { "public-alertmanager": alertmanager } = await monitoring();
    const config = "/etc/alertmanager/alertmanager.yml";
    await tool(alertmanager!, "amtool", "check-config", config);
    const route = async (...labels: string[]) =>
      (
        await tool(
          alertmanager!,
          ...(["amtool", "config", "routes", "test"] as const),
          `--config.file=${config}`,
          ...labels,
        )
      ).trim();
    expect(await route("alertname=Any", "severity=critical")).toBe("operator");
    expect(await route("alertname=Any", "severity=warning")).toBe("operator");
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
  it("changes the user check's definition, on which Compose recreates it, when its build changes", async () => {
    const { services, check } = await monitoredStack();
    const labels = async () => (await services())["transfer-check"]!.labels;
    const before = await labels();
    expect(await labels()).toEqual(before);
    await writeFile(check, "a new build");
    expect(await labels()).not.toEqual(before);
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
