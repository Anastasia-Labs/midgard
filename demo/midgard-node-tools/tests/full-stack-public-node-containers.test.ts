import { execFile } from "node:child_process";
import { randomBytes } from "node:crypto";
import { appendFile, mkdir, readFile, stat, writeFile } from "node:fs/promises";
import { dirname, join } from "node:path";
import { promisify } from "node:util";

import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { PUBLIC_NODE_SECRET_NAMES } from "mg-sequencer/commands/listen-public-http";
import { afterAll, beforeAll, describe, expect, it } from "vitest";

import { requireCommitteeDa } from "../src/full-stack/celestia.js";
import type { StackConfig } from "../src/full-stack/config.js";
import { writePrivateEnv } from "../src/full-stack/da-services.js";
import { publicRolesPath } from "../src/full-stack/process.js";
import {
  preparePublicImages,
  publicNodeEnvironment,
  publicNodeServices,
  publicPostgresPasswordPath,
} from "../src/full-stack/public-runtime.js";
import { runtimeInputDigest } from "../src/full-stack/runtime.js";
import {
  createPublicReleaseFixture,
  nodeRoot,
  publicStack,
  removePublicReleaseFixture,
  ROLE_IMAGES,
} from "./full-stack-public-release.fixtures.js";

// Runs in the `preprod-public-release` project, which compiles the
// preprod-public profile against a blueprint built for it.

let fixture: Awaited<ReturnType<typeof createPublicReleaseFixture>>;
beforeAll(async () => {
  fixture = await createPublicReleaseFixture();
}, 300_000);
afterAll(removePublicReleaseFixture);

/**
 * `docker compose config` over the files the stack passes to Compose
 * (StackProcesses.compose), in the stack's node directory with its env file:
 * the base and Kupmios node files, the public overlay and, once generated, the
 * runtime services file.
 */
async function composeConfig(
  config: StackConfig,
  servicesFile: string | undefined,
  ...output: string[]
): Promise<string> {
  const { stdout } = await promisify(execFile)(
    "docker",
    [
      "compose",
      "--project-directory",
      config.nodeRoot,
      "--env-file",
      config.envFile,
      ...[
        join(nodeRoot, "docker-compose.yaml"),
        join(nodeRoot, "docker-compose.kupmios.yaml"),
        publicRolesPath(config),
        ...(servicesFile === undefined ? [] : [servicesFile]),
      ].flatMap((file) => ["-f", file]),
      "config",
      ...output,
    ],
    { env: { PATH: process.env.PATH!, HOME: process.env.HOME! } },
  );
  return stdout.trim();
}

/**
 * The Compose model Docker renders. Each env_file is resolved into the
 * environment a container receives.
 */
async function renderedCompose(config: StackConfig, servicesFile?: string) {
  const model = await composeConfig(config, servicesFile, "--format", "json");
  return JSON.parse(model) as {
    services: Record<
      string,
      {
        image?: string;
        ports?: { host_ip?: string; target: number; published: string }[];
        command?: string[];
        environment?: Record<string, string>;
        volumes?: { source: string; target: string; read_only?: boolean }[];
        networks?: Record<string, { aliases?: string[] } | null>;
      }
    >;
    networks?: Record<string, { name: string; external?: boolean }>;
  };
}

/** Compose's configuration hash of one service. */
const renderedHash = (
  config: StackConfig,
  servicesFile: string,
  service: string,
) => composeConfig(config, servicesFile, "--hash", service);

describe("public node containers", () => {
  it.each([
    [
      "without public.ingressHostPort, the API port on every interface",
      null,
      undefined,
    ],
    [
      "with public.ingressHostPort, the API port on the loopback",
      18443,
      "127.0.0.1",
    ],
  ])(
    "publishes the node API only through the TLS ingress, %s",
    async (_, ingressHostPort, apiHost) => {
      const stack = await publicStack(
        `ports-${ingressHostPort}`,
        ingressHostPort,
      );
      const { config } = stack.processes;
      await preparePublicImages(stack.processes);
      const services = join(config.runDirectory, "services");
      await mkdir(services, { recursive: true });
      await writeFile(join(services, "producer.json"), "{}");
      const node = await publicNodeServices(stack.processes, {
        servicesDirectory: services,
        envFile: [{ path: join(services, "node.env"), required: false }],
        producer: join(services, "producer.json"),
      });
      const compose = join(services, "compose.json");
      await writeFile(
        compose,
        JSON.stringify({ services: node.services, networks: node.networks }),
      );
      const model = await renderedCompose(config, compose);
      const ports = (service: string) =>
        model.services[service]!.ports!.map((port) => ({
          host: port.host_ip,
          published: Number(port.published),
          target: port.target,
        }));
      // The node publishes no HTTP port: it has no TCP listener. Metrics and
      // DA stay on the loopback.
      expect(
        ports("midgard-node").map(({ host, target }) => ({ host, target })),
      ).toEqual([
        { host: "127.0.0.1", target: 9464 },
        { host: "127.0.0.1", target: 39002 },
      ]);
      expect(ports("public-ingress")).toEqual([
        {
          host: apiHost,
          published: Number(new URL(config.endpoint).port),
          target: 8443,
        },
        ...(ingressHostPort === null
          ? []
          : [{ host: undefined, published: ingressHostPort, target: 8443 }]),
      ]);
      expect(ports("postgres").map(({ host }) => host)).toEqual(["127.0.0.1"]);
      // The two share only the socket directory, private to the host user;
      // the ingress has a network of its own, with no route to the node.
      const socketDirectory = join(services, "http-socket");
      expect((await stat(socketDirectory)).mode & 0o777).toBe(0o700);
      for (const service of ["midgard-node", "public-ingress"])
        expect(model.services[service]!.volumes).toContainEqual(
          expect.objectContaining({
            source: socketDirectory,
            target: "/run/midgard-http",
          }),
        );
      expect(Object.keys(model.services["public-ingress"]!.networks!)).toEqual([
        "public_ingress",
      ]);
      expect(
        Object.keys(model.services["midgard-node"]!.networks!),
      ).not.toContain("public_ingress");
      expect(model.services["midgard-node"]!.image).toBe(ROLE_IMAGES.node);
      expect(model.services["public-ingress"]!.image).toBe(ROLE_IMAGES.ingress);
      expect(model.services.postgres!.image).toBe(ROLE_IMAGES.postgres);
      // The read node serves its API only on the socket directory it shares
      // with the ingress, and its metrics on the loopback. It dials the node by
      // its libp2p identity and holds no secret.
      const reader = model.services["public-mg-node"]!;
      expect(node.startServices).toContain("public-mg-node");
      expect(reader.image).toBe(ROLE_IMAGES.read);
      expect(ports("public-mg-node")).toEqual([
        { host: "127.0.0.1", published: 9465, target: 9465 },
      ]);
      expect(reader.environment ?? {}).toEqual({});
      expect(Object.keys(reader.networks!)).toEqual(["midgard_net"]);
      const readSocketDirectory = join(services, "read-socket");
      expect((await stat(readSocketDirectory)).mode & 0o777).toBe(0o700);
      for (const service of ["public-mg-node", "public-ingress"])
        expect(model.services[service]!.volumes).toContainEqual(
          expect.objectContaining({
            source: readSocketDirectory,
            target: "/run/midgard-read",
          }),
        );
      const transport =
        stack.processes.env[requireCommitteeDa(config).producerTransportEnv]!;
      const { peerId } = await loadDaLibp2pIdentity(transport);
      expect(reader.command).toContain(
        `/dns4/midgard-node/tcp/39002/p2p/${peerId}`,
      );
      expect(JSON.stringify(reader)).not.toContain(transport);
      expect(reader.command).toContain("--archive");
      for (const [flag, value] of [
        ["--manifest", "/run/public/release/deployment-manifest.json"],
        ["--http-socket", "/run/midgard-read/read.sock"],
        ["--metrics-listen", "0.0.0.0:9465"],
        ["--min-fee-a", stack.processes.env.MIN_FEE_A],
        ["--min-fee-b", stack.processes.env.MIN_FEE_B],
      ] as const)
        expect(reader.command![reader.command!.indexOf(flag) + 1]).toBe(value);
      expect(
        await readFile(join(services, "public-ingress.conf"), "utf8"),
      ).toContain("server unix:/run/midgard-read/read.sock;");
    },
  );

  it("runs the website on its own socket behind the ingress, with a faucet record that outlives the container", async () => {
    const stack = await publicStack("site", null);
    const { config } = stack.processes;
    const faucetSeedFile = join(config.runDirectory, "../private/faucet.seed");
    await writeFile(faucetSeedFile, "faucet words", { mode: 0o600 });
    const image = `registry.example.test/midgard-app@sha256:${"5".repeat(64)}`;
    config.public!.site = {
      origin: "https://app.example.test",
      walletUrl: "https://wallet.example.test",
      explorerUrl: "https://explorer.example.test",
      image,
      faucetSeedFile,
    };
    await preparePublicImages(stack.processes);
    const services = join(config.runDirectory, "services");
    await mkdir(services, { recursive: true });
    const node = await publicNodeServices(stack.processes, {
      servicesDirectory: services,
      envFile: [{ path: join(services, "node.env"), required: false }],
    });
    const compose = join(services, "compose.json");
    await writeFile(
      compose,
      JSON.stringify({ services: node.services, networks: node.networks }),
    );
    const model = await renderedCompose(config, compose);
    const site = model.services["public-site"]!;
    expect(node.startServices).toContain("public-site");
    expect(site.image).toBe(image);
    // Only the ingress reaches it: no port, and a socket the two share.
    expect(site.ports ?? []).toEqual([]);
    const socketDirectory = join(services, "site-socket");
    expect((await stat(socketDirectory)).mode & 0o777).toBe(0o700);
    for (const service of ["public-site", "public-ingress"])
      expect(model.services[service]!.volumes).toContainEqual(
        expect.objectContaining({
          source: socketDirectory,
          target: "/run/midgard-site",
        }),
      );
    expect(
      await readFile(join(services, "public-ingress.conf"), "utf8"),
    ).toContain(`server unix:${site.environment!.MIDGARD_APP_SOCKET};`);
    const ledger = site.environment!.MIDGARD_APP_FAUCET_LEDGER_FILE!;
    expect(site.volumes).toContainEqual(
      expect.objectContaining({
        source: join(config.runDirectory, "site-data"),
        target: dirname(ledger),
      }),
    );
    expect(JSON.stringify(site)).not.toContain("faucet words");
  });

  it("keeps every secret out of node.env and the containers' environment", async () => {
    const stack = await publicStack("secrets", null);
    const { processes } = stack;
    const { config } = processes;
    // An operator's .env copied from .env.example also names a node DA identity.
    const daIdentity = `seed:${randomBytes(32).toString("hex")}`;
    await appendFile(
      config.envFile,
      `DA_LIBP2P_PRIVATE_KEY_SOURCE=${daIdentity}\n`,
    );
    processes.env.DA_LIBP2P_PRIVATE_KEY_SOURCE = daIdentity;
    const secrets = [
      ...PUBLIC_NODE_SECRET_NAMES.map((name) => processes.env[name]!),
      processes.env[requireCommitteeDa(config).producerTransportEnv]!,
      daIdentity,
      ...Object.entries(processes.env)
        .filter(([name, value]) => name.startsWith("STACK_") && value !== "")
        .map(([, value]) => value),
    ];
    await preparePublicImages(processes);
    // Postgres reads its password from a private file, not its environment.
    const password = publicPostgresPasswordPath(config);
    expect(await readFile(password, "utf8")).toBe(
      processes.env.POSTGRES_PASSWORD,
    );
    expect((await stat(password)).mode & 0o777).toBe(0o600);
    await stack.release.execute(undefined);
    // The node's part of the services file the configuration step generates,
    // with the node.env the services step writes.
    const services = join(config.runDirectory, "services");
    await mkdir(services, { recursive: true });
    await writeFile(join(services, "producer.json"), "{}");
    const compose = join(services, "compose.json");
    const node = await publicNodeServices(processes, {
      servicesDirectory: services,
      envFile: [{ path: join(services, "node.env"), required: false }],
      producer: join(services, "producer.json"),
    });
    await writeFile(
      compose,
      JSON.stringify({ services: node.services, networks: node.networks }),
    );
    /** What the node and Postgres hold in their environment. */
    const environments = async () => {
      const model = await renderedCompose(config, compose);
      expect(model.services.postgres!.environment).toMatchObject({
        POSTGRES_PASSWORD_FILE: "/run/secrets/postgres-password",
      });
      expect(model.services.postgres!.environment).not.toHaveProperty(
        "POSTGRES_PASSWORD",
      );
      expect(model.services.postgres!.volumes).toContainEqual(
        expect.objectContaining({
          source: password,
          target: "/run/secrets/postgres-password",
          read_only: true,
        }),
      );
      return JSON.stringify(
        ["midgard-node", "postgres"].map(
          (service) => model.services[service]!.environment ?? {},
        ),
      );
    };
    // The services step runs the node image for its owner pin before it
    // writes node.env.
    const beforeNodeEnv = await environments();
    await writeFile(
      join(services, "committee-0.json"),
      JSON.stringify({
        deployment: {
          fingerprint: deploymentManifestHubOraclePolicyId(fixture.manifest),
        },
        da_committee: { members: [{ signer_index: 0, peer_id: "peer-0" }] },
      }),
    );
    await writeFile(
      join(config.runDirectory, "runtime.json"),
      JSON.stringify({
        inputDigest: await runtimeInputDigest(processes),
        compose,
        operationsEndpoint: "http://127.0.0.1:1",
        committeeServices: ["da-committee-0"],
      }),
    );
    // It writes node.env before it waits for the committee.
    processes.responses["native-owner-pin"] = { sha: "c".repeat(64) };
    await expect(stack.services.execute(undefined)).rejects.toThrow(
      "committee readiness",
    );
    const nodeEnv = await readFile(join(services, "node.env"), "utf8");
    const afterNodeEnv = await environments();
    for (const secret of secrets) {
      expect(nodeEnv).not.toContain(secret);
      expect(beforeNodeEnv).not.toContain(secret);
      expect(afterNodeEnv).not.toContain(secret);
    }
    // The node reads them from its private configuration file instead.
    const nodeConfig = join(services, "node-config.json");
    expect((await stat(nodeConfig)).mode & 0o777).toBe(0o600);
  });

  it("recreates the node when its private node configuration changes", async () => {
    const stack = await publicStack("node-config", null);
    const { processes } = stack;
    const { config } = processes;
    await preparePublicImages(processes);
    const services = join(config.runDirectory, "services");
    await mkdir(services, { recursive: true });
    await writeFile(join(services, "producer.json"), "{}");
    const compose = join(services, "compose.json");
    /** Compose's configuration hash of the node as the configuration step generates it: `up -d` recreates its container exactly when this changes. */
    const hash = async () => {
      const node = await publicNodeServices(processes, {
        servicesDirectory: services,
        envFile: [{ path: join(services, "node.env"), required: false }],
        producer: join(services, "producer.json"),
      });
      await writeFile(
        compose,
        JSON.stringify({ services: node.services, networks: node.networks }),
      );
      return renderedHash(config, compose, "midgard-node");
    };
    const before = await hash();
    // A rotated admin key: the same mounts and image, a different node-config.json.
    processes.env.ADMIN_API_KEY = randomBytes(32).toString("hex");
    expect(await hash()).not.toBe(before);
  });

  it("shares L2 transactions with the instance attached on its host, dialing that node's libp2p listener on a network the two nodes share", async () => {
    const stack = await publicStack("l2-peers", null);
    const { processes } = stack;
    const { config } = processes;
    await preparePublicImages(processes);
    const services = join(config.runDirectory, "services");
    await mkdir(services, { recursive: true });
    await writeFile(join(services, "producer.json"), "{}");
    const compose = join(services, "compose.json");
    /** The node's services and node.env as the configuration and services steps generate them, rendered. */
    const generated = async () => {
      const node = await publicNodeServices(processes, {
        servicesDirectory: services,
        envFile: [{ path: join(services, "node.env"), required: false }],
        producer: join(services, "producer.json"),
      });
      await writeFile(
        compose,
        JSON.stringify({ services: node.services, networks: node.networks }),
      );
      await writePrivateEnv(
        join(services, "node.env"),
        await publicNodeEnvironment(processes, { L2_TX_PEERS: "" }),
      );
      return renderedCompose(config, compose);
    };
    // Alone on its host, the stack shares with no one.
    const alone = await generated();
    expect(alone.services["midgard-node"]!.environment).toMatchObject({
      L2_TX_PEERS: "",
    });
    expect(Object.keys(alone.networks!).sort()).toEqual([
      "midgard_net",
      "public_ingress",
    ]);
    // Operator-2 attaches on the host: the stack admits its producer on the loopback.
    const { peerId } = await loadDaLibp2pIdentity(`seed:${"0b".repeat(32)}`);
    requireCommitteeDa(config).admittedProducers = [
      `/ip4/127.0.0.1/tcp/39012/p2p/${peerId}`,
    ];
    const model = await generated();
    const node = model.services["midgard-node"]!;
    // The node dials operator-2's node by its name on the network and the
    // peer id the stack admits.
    expect(node.environment).toMatchObject({
      L2_TX_PEERS: `/dns4/l2-peer-attached/tcp/39002/p2p/${peerId}`,
    });
    // One network, named for this stack so operator-2's Compose project
    // joins it, holds the node under the name operator-2's node dials. The
    // stack's project creates it; the ingress stays off it.
    expect(node.networks).toEqual({
      midgard_net: null,
      l2_peers: { aliases: ["l2-peer-stack"] },
    });
    expect(model.networks!.l2_peers!.external).not.toBe(true);
    // The read node hears both soft feeds: each node signs only its own shifts.
    expect(model.services["public-mg-node"]).toMatchObject({
      command: expect.arrayContaining([
        expect.stringMatching(/^\/dns4\/midgard-node\/tcp\/39002\/p2p\//),
        `/dns4/l2-peer-attached/tcp/39002/p2p/${peerId}`,
      ]),
      networks: { l2_peers: {} },
    });
    expect(Object.keys(model.services["public-ingress"]!.networks!)).toEqual([
      "public_ingress",
    ]);
  });

  it("refuses to share with more than one instance attached on its host", async () => {
    const stack = await publicStack("l2-peers-two", null);
    const { processes } = stack;
    const { config } = processes;
    await preparePublicImages(processes);
    const services = join(config.runDirectory, "services");
    await mkdir(services, { recursive: true });
    await writeFile(join(services, "producer.json"), "{}");
    const peers = await Promise.all(
      ["0b", "0c"].map((byte) =>
        loadDaLibp2pIdentity(`seed:${byte.repeat(32)}`),
      ),
    );
    requireCommitteeDa(config).admittedProducers = peers.map(
      ({ peerId }, index) =>
        `/ip4/127.0.0.1/tcp/${39012 + index}/p2p/${peerId}`,
    );
    await expect(
      publicNodeServices(processes, {
        servicesDirectory: services,
        envFile: [{ path: join(services, "node.env"), required: false }],
        producer: join(services, "producer.json"),
      }),
    ).rejects.toThrow("at most one instance attached on its host");
  });
});
