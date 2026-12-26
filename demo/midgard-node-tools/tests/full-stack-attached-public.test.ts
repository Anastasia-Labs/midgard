import { createHash } from "node:crypto";
import { copyFile, mkdir, readdir, readFile, rm } from "node:fs/promises";
import { join } from "node:path";

import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { PUBLIC_NODE_SECRET_NAMES } from "mg-sequencer/commands/listen-public-http";
import { afterAll, afterEach, beforeAll, describe, expect, it } from "vitest";

import { parseAttachedStackConfig } from "../src/full-stack/attached-config.js";
import { parseStackConfig } from "../src/full-stack/config.js";
import { trustNodeTls } from "../src/full-stack/node-tls.js";
import { publicNodeServices } from "../src/full-stack/public-runtime.js";
import {
  attachedFixture,
  removeAttachedFixtures,
  runAttached,
  SHARED_RELEASE,
} from "./full-stack-attached.fixtures.js";
import { RecordingProcesses } from "./full-stack-fixtures.js";
import {
  createPublicTls,
  removePublicTls,
  tls,
} from "./full-stack-public-config.fixtures.js";
import {
  createPublicReleaseFixture,
  nodeRoot,
  removePublicReleaseFixture,
} from "./full-stack-public-release.fixtures.js";

// Runs in the `preprod-public-release` project: this build compiles the
// preprod-public profile against a blueprint built for it, which a public
// deployment manifest needs. The preprod-rehearsal profile takes the same
// public route; full-stack-attached-public-config.test.ts loads it.
let genuine: Record<string, unknown>;
beforeAll(async () => {
  await createPublicTls();
  genuine = (await createPublicReleaseFixture()).manifest as unknown as Record<
    string,
    unknown
  >;
}, 300_000);
afterAll(async () => {
  await removePublicTls();
  await removePublicReleaseFixture();
});
afterEach(removeAttachedFixtures);

/**
 * Operator-2's recorded workflow beside a deployed public stack. This build's
 * allow-list holds only the real operators' keys, so the run starts from the
 * configuration and environment loading leaves (its own node secrets and the
 * stack's release settings; full-stack-attached-public-config.test.ts).
 */
async function attachedPublicRun() {
  const fixture = await attachedFixture({ public: { manifest: genuine } });
  const read = async (path: string) =>
    JSON.parse(await readFile(path, "utf8")) as unknown;
  const config = parseAttachedStackConfig(
    await read(fixture.path),
    parseStackConfig(await read(fixture.primary.path)),
  );
  const env = { ...fixture.env };
  for (const name of SHARED_RELEASE) env[name] = fixture.primary.env[name]!;
  return runAttached(fixture, { config, env, intentDigest: "ab".repeat(32) });
}

/** Every file under a directory, with a digest of its bytes. */
async function snapshot(directory: string) {
  const entries = await readdir(directory, { recursive: true });
  return Promise.all(
    entries.sort().map(async (name) => {
      const bytes = await readFile(join(directory, name)).catch(() => null);
      return [
        name,
        bytes === null
          ? "directory"
          : createHash("sha256").update(bytes).digest("hex"),
      ];
    }),
  );
}

describe("a public stack's second-instance workflow", () => {
  it("runs operator-2's node from the stack's release image behind its own TLS ingress on loopback only, reading the release read-only", async () => {
    const { fixture, processes, run, rendered } = await attachedPublicRun();
    const inputs = fixture.primary.config.public!;
    // The controller trusts the stack's CA for the stack's origin.
    trustNodeTls(inputs.tlsCaFile, tls.host);
    const release = await snapshot(inputs.releaseDirectory);
    const journal = await run();
    expect(journal.steps.services?.status).toBe("complete");
    // It builds nothing: it runs the stack's release images.
    expect(processes.calls.map((call) => call.id)).not.toContain(
      "services-build",
    );
    const started = processes.calls
      .filter((call) => call.args.includes("up"))
      .flatMap((call) =>
        call.args
          .slice(call.args.indexOf("up") + 1)
          .filter((arg) => !arg.startsWith("-")),
      );
    expect(started).toEqual(["postgres", "midgard-node", "public-ingress"]);
    const model = rendered();
    // The stack's read node serves this deployment's L2 reads.
    expect(model.services).not.toHaveProperty("public-mg-node");
    const node = model.services["midgard-node"]!;
    const ingress = model.services["public-ingress"]!;
    expect(node.image).toBe(fixture.primary.env.MIDGARD_PUBLIC_NODE_IMAGE);
    expect(model.services.postgres!.image).toBe(
      fixture.primary.env.MIDGARD_PUBLIC_POSTGRES_IMAGE,
    );
    // Every host port is on the loopback only; the API's is the ingress's,
    // and the node itself publishes no HTTP port.
    expect(node.ports!.map((port) => port.target)).not.toContain(3000);
    expect(
      [...node.ports!, ...ingress.ports!].map((port) => port.host_ip),
    ).toEqual(["127.0.0.1", "127.0.0.1", "127.0.0.1"]);
    expect(ingress.ports!.map((port) => port.target)).toEqual([8443]);
    for (const source of [inputs.tlsCertFile, inputs.tlsKeyFile])
      expect(
        ingress.volumes!.find((volume) => volume.source === source)?.read_only,
      ).toBe(true);
    for (const source of [
      inputs.releaseDirectory,
      inputs.trustRootsFile,
      // The stack's Cardano node socket: the node connects, never writes.
      join(fixture.primary.directory, "cardano/ipc"),
    ])
      expect(
        node.volumes!.find((volume) => volume.source === source)?.read_only,
      ).toBe(true);
    // No node secret reaches node.env; and the stack's release is unchanged.
    const nodeEnv = await readFile(
      join(fixture.attached.runDirectory as string, "services/node.env"),
      "utf8",
    );
    for (const name of PUBLIC_NODE_SECRET_NAMES)
      expect(nodeEnv.includes(fixture.env[name]!)).toBe(false);
    expect(await snapshot(inputs.releaseDirectory)).toEqual(release);
  });
  it("shares L2 transactions with the stack, each node dialing the other's libp2p listener on the network the stack's project creates", async () => {
    const { fixture, run, rendered } = await attachedPublicRun();
    const inputs = fixture.primary.config.public!;
    trustNodeTls(inputs.tlsCaFile, tls.host);
    await run();
    const model = rendered();
    const node = model.services["midgard-node"]!;
    // Operator-2's node dials the stack's by the stack's producer identity.
    const primary = fixture.primary.config;
    const primaryEnv = {
      ...fixture.primary.env,
      ...(fixture.primary as { secrets?: Record<string, string> }).secrets,
    };
    const stackPeer = await loadDaLibp2pIdentity(
      primaryEnv[primary.da.producerTransportEnv]!,
    );
    const peer = `/dns4/l2-peer-stack/tcp/39002/p2p/${stackPeer.peerId}`;
    expect(node.environment).toMatchObject({
      L2_TX_PEERS: peer,
      LEDGER_SNAPSHOT_PEERS: peer,
    });
    // The stack's services, as its configuration step generates them.
    const primaryServices = join(primary.runDirectory, "services");
    await mkdir(join(primary.nodeRoot, "scripts"), { recursive: true });
    await copyFile(
      join(nodeRoot, "scripts/public-ingress.mjs"),
      join(primary.nodeRoot, "scripts/public-ingress.mjs"),
    );
    const stack = await publicNodeServices(
      new RecordingProcesses(primary, primaryEnv),
      {
        servicesDirectory: primaryServices,
        envFile: [{ path: join(primaryServices, "node.env"), required: false }],
        producer: join(primaryServices, "producer.json"),
      },
    );
    // One network holds both nodes, each under the name the other dials:
    // the stack's project creates it and operator-2's joins it.
    const stackNetwork = (
      stack.networks as Record<string, { name?: string; external?: boolean }>
    ).l2_peers!;
    expect(stackNetwork.external).toBeUndefined();
    expect(model.networks!.l2_peers).toMatchObject({
      name: stackNetwork.name,
      external: true,
    });
    expect(node.networks!.l2_peers).toEqual({ aliases: ["l2-peer-attached"] });
    expect(
      (stack.services["midgard-node"] as { networks: unknown }).networks,
    ).toEqual({ l2_peers: { aliases: ["l2-peer-stack"] } });
  });
  it("refuses to start before the stack signed its public release, creating nothing in its place", async () => {
    const { fixture, processes, run } = await attachedPublicRun();
    const release = fixture.primary.config.public!.releaseDirectory;
    await rm(release, { recursive: true });
    await expect(run()).rejects.toThrow(
      `The stack this instance attaches to has not signed its public release in ${release} yet`,
    );
    await expect(readdir(release)).rejects.toThrow("ENOENT");
    // Docker never saw operator-2's services: no Compose call names a file
    // of its services directory.
    const services = join(fixture.attached.runDirectory as string, "services");
    expect(
      processes.calls
        .filter((call) => call.args.some((arg) => arg.startsWith(services)))
        .map((call) => call.id),
    ).toEqual([]);
  });
});
