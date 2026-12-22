import { readdir, readFile, writeFile } from "node:fs/promises";
import { join, resolve } from "node:path";

import { isCelestiaStack, requireCommitteeDa } from "./celestia.js";
import { mountedFilesLabels } from "./compose-yaml.js";
import type { StackConfig } from "./config.js";
import { publicOriginHost } from "./node-tls.js";
import type { StackProcesses } from "./process.js";
import { hostUser, privateDirectory } from "./public-containers.js";
import type { PublicStackInputs } from "./public-inputs.js";

export const PROMETHEUS_IMAGE =
  "prom/prometheus:v3.5.1@sha256:38c3b05c3bc744ff1b0b7b4eb82196026442845e62a1e2073795565da506d7a2";
const ALERTMANAGER_IMAGE =
  "prom/alertmanager:v0.31.1@sha256:88b605de9aba0410775c1eb3438f951115054e0d307f23f274a4c705f51630c1";

export const MONITORING_IMAGES = [PROMETHEUS_IMAGE, ALERTMANAGER_IMAGE];

/** The port mg-node serves its metrics on inside its container. */
export const READ_NODE_METRICS_PORT = 9465;
const TRANSFER_CHECK_METRICS_PORT = 9466;

/** Loopback host ports of the stack's metrics and monitoring, from its `.env`. */
export const monitoringPorts = (env: Record<string, string>) => ({
  sequencer: Number(env.MIDGARD_NODE_METRICS_HOST_PORT ?? 9464),
  readNode: Number(
    env.MIDGARD_PUBLIC_READ_METRICS_HOST_PORT ?? READ_NODE_METRICS_PORT,
  ),
  transferCheck: Number(
    env.MIDGARD_TRANSFER_CHECK_METRICS_HOST_PORT ?? TRANSFER_CHECK_METRICS_PORT,
  ),
  prometheus: Number(env.MIDGARD_PROMETHEUS_HOST_PORT ?? 9090),
  alertmanager: Number(env.MIDGARD_ALERTMANAGER_HOST_PORT ?? 9093),
});

/** The alert rules: each service's own file, and the stack's. */
export const alertRuleFiles = (nodeRoot: string) => ({
  "sequencer.yml": join(nodeRoot, "alert-rules.yml"),
  "watcher.yml": resolve(nodeRoot, "../mg-challenger/alert-rules.yml"),
  "stack.yml": resolve(
    nodeRoot,
    "../midgard-node-tools/config/public-alert-rules.yml",
  ),
});

/**
 * An alert URL file: one https URL, which the refusal never prints. The webhook
 * may also be plain HTTP on this host's loopback, for a forwarder that runs
 * here. The heartbeat may not: it reports the loss of this host.
 */
export async function assertAlertUrlFile(
  key: "alertWebhookUrlFile" | "alertHeartbeatUrlFile",
  path: string,
) {
  const text = (await readFile(path, "utf8")).trim();
  const url = URL.canParse(text) ? new URL(text) : undefined;
  const forwarder =
    key === "alertWebhookUrlFile" &&
    url?.protocol === "http:" &&
    ["127.0.0.1", "localhost"].includes(url.hostname);
  if (url?.protocol !== "https:" && !forwarder)
    throw new Error(
      `public.${key} ${path} must hold one https:// URL${key === "alertWebhookUrlFile" ? ", or an http:// one on 127.0.0.1" : ""}`,
    );
}

/**
 * The inputs of the monitoring that `config` runs. A second operator's instance
 * holds the inputs of the stack it attaches to and runs none.
 */
const monitoredInputs = (config: StackConfig) =>
  config.attachedTo === undefined ? config.public : undefined;

/** What goes unreported without an alert URL, told to the operator at the start. */
export function missingAlertWarnings(config: StackConfig) {
  const inputs = monitoredInputs(config);
  return [
    ...(inputs?.alertWebhookUrlFile === null
      ? [
          "public.alertWebhookUrlFile is null: alerts notify nobody and show only on this host, in Alertmanager",
        ]
      : []),
    ...(inputs?.alertHeartbeatUrlFile === null
      ? [
          "public.alertHeartbeatUrlFile is null: nothing reports it when this host or its monitoring stops",
        ]
      : []),
  ];
}

const prometheusConfig = (
  config: StackConfig,
  env: Record<string, string>,
  operationsEndpoint: string,
) => {
  const ports = monitoringPorts(env);
  const loopback = (port: number) => `127.0.0.1:${port}`;
  const job = (name: string, targets: string[]) => ({
    job_name: name,
    static_configs: [{ targets }],
  });
  return {
    global: { scrape_interval: "15s", evaluation_interval: "15s" },
    alerting: {
      alertmanagers: [
        { static_configs: [{ targets: [loopback(ports.alertmanager)] }] },
      ],
    },
    rule_files: ["/etc/prometheus/rules/*.yml"],
    scrape_configs: [
      job("midgard_nodes", [loopback(ports.sequencer)]),
      job("watcher", [new URL(operationsEndpoint).host]),
      job("mg-node", [loopback(ports.readNode)]),
      ...(isCelestiaStack(config)
        ? []
        : [
            job(
              "da-committee",
              requireCommitteeDa(config).members.map((_, index) =>
                loopback(
                  requireCommitteeDa(config).ports.committeeApiBase + index,
                ),
              ),
            ),
          ]),
      ...(config.public!.transferCheckSeedFile === null
        ? []
        : [job("transfer-check", [loopback(ports.transferCheck)])]),
    ],
  };
};

const SECRETS = {
  webhook: "/run/secrets/alert-webhook-url",
  heartbeat: "/run/secrets/alert-heartbeat-url",
};

/**
 * Pages repeat hourly and warnings daily until they resolve. The Watchdog
 * goes to the heartbeat URL alone, about every four minutes: when it stops, the
 * service behind that URL raises the alarm this host no longer can. A receiver
 * without a URL sends nothing; Alertmanager still lists its alerts.
 */
const alertmanagerConfig = (inputs: PublicStackInputs) => ({
  route: {
    receiver: "operator",
    group_by: ["alertname", "severity"],
    group_wait: "30s",
    group_interval: "5m",
    repeat_interval: "24h",
    routes: [
      {
        matchers: ['alertname="Watchdog"'],
        receiver: "heartbeat",
        group_wait: "0s",
        group_interval: "1m",
        repeat_interval: "4m",
      },
      { matchers: ['severity="critical"'], repeat_interval: "1h" },
    ],
  },
  receivers: [
    {
      name: "operator",
      webhook_configs:
        inputs.alertWebhookUrlFile === null
          ? []
          : [{ url_file: SECRETS.webhook }],
    },
    {
      name: "heartbeat",
      webhook_configs:
        inputs.alertHeartbeatUrlFile === null
          ? []
          : [{ url_file: SECRETS.heartbeat, send_resolved: false }],
    },
  ],
});

const HARDENED = {
  user: hostUser(),
  read_only: true,
  cap_drop: ["ALL"],
  security_opt: ["no-new-privileges:true"],
  restart: "unless-stopped",
};

/** The directories of a workspace package and of every one it depends on. */
async function workspaceClosure(demo: string, root: string) {
  const found = new Set<string>();
  const visit = async (directory: string): Promise<void> => {
    if (found.has(directory)) return;
    found.add(directory);
    const { dependencies = {} } = JSON.parse(
      await readFile(join(demo, directory, "package.json"), "utf8"),
    ) as { dependencies?: Record<string, string> };
    for (const [name, version] of Object.entries(dependencies))
      if (version.startsWith("workspace:"))
        await visit(name.replace("@al-ft/", ""));
  };
  await visit(root);
  return [...found];
}

const TRANSFER_CHECK = "midgard-node-tools/dist/transfer-check.js";
const transferCheckPackages = (demo: string) =>
  workspaceClosure(demo, "midgard-user-cli");

/** The built code the user check runs: its script and its packages. */
async function transferCheckBuild(demo: string) {
  const files = [join(demo, TRANSFER_CHECK)];
  for (const name of await transferCheckPackages(demo)) {
    const dist = join(demo, name, "dist");
    for (const file of (await readdir(dist, { recursive: true })).sort())
      if (file.endsWith(".js")) files.push(join(dist, file));
  }
  return files;
}

/** The files whose contents the monitoring services read or are given. */
export async function monitoringInputs(config: StackConfig) {
  const inputs = monitoredInputs(config);
  if (inputs === undefined) return [];
  return [
    ...[
      inputs.alertWebhookUrlFile,
      inputs.alertHeartbeatUrlFile,
      inputs.transferCheckSeedFile,
    ].filter((path) => path !== null),
    ...(inputs.transferCheckSeedFile === null
      ? []
      : await transferCheckBuild(resolve(config.nodeRoot, ".."))),
    ...Object.values(alertRuleFiles(config.nodeRoot)),
  ];
}

/**
 * The user check (transfer-check.ts), from this checkout's build in the read
 * node's image. It reaches the ingress by the public origin's name, over a
 * network that leads to nothing else of the stack.
 */
async function transferCheckService(
  { config, env }: StackProcesses,
  seedFile: string,
) {
  const demo = resolve(config.nodeRoot, "..");
  const seed = "/run/secrets/transfer-check-seed";
  const ca = "/run/public/tls-ca.pem";
  return {
    image: env.MIDGARD_PUBLIC_READ_IMAGE!,
    pull_policy: "missing",
    ...HARDENED,
    entrypoint: ["node", `/checkout/${TRANSFER_CHECK}`],
    command: [
      ...["--node-endpoint", `https://${publicOriginHost(env)}:8443`],
      ...["--wallet-seed-phrase-file", seed],
      ...["--metrics-port", String(TRANSFER_CHECK_METRICS_PORT)],
    ],
    environment: { NODE_EXTRA_CA_CERTS: ca },
    labels: await mountedFilesLabels([
      ...(await transferCheckBuild(demo)),
      seedFile,
      config.public!.tlsCaFile,
    ]),
    volumes: [
      ...[
        "node_modules",
        "midgard-node-tools/package.json",
        "midgard-node-tools/node_modules",
        TRANSFER_CHECK,
        ...(await transferCheckPackages(demo)),
      ].map((path) => `${join(demo, path)}:/checkout/${path}:ro`),
      `${seedFile}:${seed}:ro`,
      `${config.public!.tlsCaFile}:${ca}:ro`,
    ],
    ports: [
      `127.0.0.1:${monitoringPorts(env).transferCheck}:${TRANSFER_CHECK_METRICS_PORT}`,
    ],
    networks: { public_ingress: {} },
    mem_limit: "1g",
  };
}

/**
 * Prometheus and Alertmanager for a public stack, and the user check when it
 * is configured. Both run on the host network, bound to the loopback: the
 * watcher and the DA members serve their metrics only there.
 */
export async function publicMonitoringServices(
  processes: StackProcesses,
  operationsEndpoint: string,
  servicesDirectory: string,
) {
  const { config, env } = processes;
  const inputs = config.public!;
  const ports = monitoringPorts(env);
  const generated = async (name: string, value: unknown) => {
    const path = join(servicesDirectory, name);
    // YAML reads JSON.
    await writeFile(path, `${JSON.stringify(value, null, 2)}\n`, {
      mode: 0o600,
    });
    return path;
  };
  const prometheus = await generated(
    "prometheus.yml",
    prometheusConfig(config, env, operationsEndpoint),
  );
  const alertmanager = await generated(
    "alertmanager.yml",
    alertmanagerConfig(inputs),
  );
  const alertUrls = [
    [inputs.alertWebhookUrlFile, SECRETS.webhook],
    [inputs.alertHeartbeatUrlFile, SECRETS.heartbeat],
  ].filter((entry): entry is [string, string] => entry[0] !== null);
  const rules = Object.entries(alertRuleFiles(config.nodeRoot));
  const data = (name: string) =>
    privateDirectory(join(config.runDirectory, name));
  const services: Record<string, unknown> = {
    "public-prometheus": {
      image: PROMETHEUS_IMAGE,
      pull_policy: "missing",
      ...HARDENED,
      network_mode: "host",
      command: [
        "--config.file=/etc/prometheus/prometheus.yml",
        "--storage.tsdb.path=/prometheus",
        `--web.listen-address=127.0.0.1:${ports.prometheus}`,
      ],
      labels: await mountedFilesLabels([
        prometheus,
        ...rules.map(([, path]) => path),
      ]),
      volumes: [
        `${prometheus}:/etc/prometheus/prometheus.yml:ro`,
        ...rules.map(
          ([name, path]) => `${path}:/etc/prometheus/rules/${name}:ro`,
        ),
        `${await data("prometheus-data")}:/prometheus`,
      ],
      mem_limit: "1g",
    },
    "public-alertmanager": {
      image: ALERTMANAGER_IMAGE,
      pull_policy: "missing",
      ...HARDENED,
      network_mode: "host",
      command: [
        "--config.file=/etc/alertmanager/alertmanager.yml",
        "--storage.path=/alertmanager",
        `--web.listen-address=127.0.0.1:${ports.alertmanager}`,
        // One instance: no gossip port.
        "--cluster.listen-address=",
      ],
      labels: await mountedFilesLabels([
        alertmanager,
        ...alertUrls.map(([path]) => path),
      ]),
      volumes: [
        `${alertmanager}:/etc/alertmanager/alertmanager.yml:ro`,
        ...alertUrls.map(([path, secret]) => `${path}:${secret}:ro`),
        `${await data("alertmanager-data")}:/alertmanager`,
      ],
      mem_limit: "256m",
    },
  };
  if (inputs.transferCheckSeedFile !== null)
    services["transfer-check"] = await transferCheckService(
      processes,
      inputs.transferCheckSeedFile,
    );
  return services;
}
