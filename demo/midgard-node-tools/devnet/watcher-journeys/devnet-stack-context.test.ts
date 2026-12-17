import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, describe, expect, it } from "vitest";

import { holdService } from "../../src/devnet-stack/service-hold.js";
import {
  devnetStackDrillRoles,
  devnetStackJourneyTimingPaths,
  devnetStackNodeEndpoint,
  openDevnetStackJourneyContext,
} from "./devnet-stack-context.js";
import { devnetStackOperatorNodeControl } from "./devnet-stack-node-control.js";

const directories: string[] = [];
afterAll(() =>
  Promise.all(
    directories.map((directory) =>
      rm(directory, { recursive: true, force: true }),
    ),
  ),
);

/** A run directory with the controller's `run.env` at a chosen port offset. */
const runDirectoryAt = async (ogmiosPort: number) => {
  const runDirectory = await mkdtemp(join(tmpdir(), "devnet-stack-context-"));
  directories.push(runDirectory);
  await writeFile(
    join(runDirectory, "run.env"),
    [
      "MIDGARD_ISOLATED_CHAIN_RUN_ID=unit",
      `MIDGARD_ISOLATED_CHAIN_RUN_DIR=${runDirectory}`,
      "MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT=midgard_isolated_chain_unit",
      "MIDGARD_ISOLATED_CHAIN_NETWORK_MAGIC=424242",
      `MIDGARD_ISOLATED_CHAIN_OGMIOS_PORT=${ogmiosPort.toString()}`,
      "MIDGARD_ISOLATED_CHAIN_KUPO_PORT=2442",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT=5544",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_USER=unit",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_PASSWORD=unit",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE=unit",
      "MIDGARD_ISOLATED_CHAIN_CARDANO_NODE_IMAGE=unit",
      "MIDGARD_ISOLATED_CHAIN_POSTGRES_IMAGE=unit",
      "",
    ].join("\n"),
  );
  return runDirectory;
};

/** A supervisor's record, as it appends it: node 2's own, or the run's. */
const recordEvents = async (
  runDirectory: string,
  events: readonly Record<string, unknown>[],
  node = 2,
) => {
  const logs = join(
    runDirectory,
    node === 1 ? "stack/logs" : `stack/node-${node.toString()}/logs`,
  );
  await mkdir(logs, { recursive: true });
  await writeFile(
    join(logs, "supervisor.ndjson"),
    events.map((event) => `${JSON.stringify(event)}\n`).join(""),
  );
};

describe("devnet stack journey attachment", () => {
  it("reads timing from the run's own node configuration and manifest", () => {
    expect(devnetStackJourneyTimingPaths("/srv/devnets/one")).toEqual({
      nodeConfigPath: "/srv/devnets/one/config/host-config.json",
      manifestPath:
        "/srv/devnets/one/deploymentInfo/contract-deployment-info.json",
    });
  });

  it("finds each node at its own port of the run's offset", async () => {
    const run = await runDirectoryAt(2337);
    expect(devnetStackNodeEndpoint(run, 1)).toBe("http://127.0.0.1:3000");
    expect(devnetStackNodeEndpoint(run, 2)).toBe("http://127.0.0.1:3002");
    expect(devnetStackNodeEndpoint(await runDirectoryAt(2437), 2)).toBe(
      "http://127.0.0.1:3102",
    );
  });

  it("attaches with the further node as the adversary until a journey run records its roles", async () => {
    const run = await runDirectoryAt(2337);
    expect(devnetStackDrillRoles(run, "drill-1")).toEqual({
      adversaryNode: 2,
      honestNode: 1,
    });
    const directory = join(run, "stack/fault-journeys/drill-1");
    await mkdir(directory, { recursive: true });
    await writeFile(
      join(directory, "drill-roles.json"),
      JSON.stringify({ adversaryNode: 1, honestNode: 2 }),
    );
    expect(devnetStackDrillRoles(run, "drill-1")).toEqual({
      adversaryNode: 1,
      honestNode: 2,
    });
    // Another journey run of the same stack has its own roles.
    expect(devnetStackDrillRoles(run, "drill-2").adversaryNode).toBe(2);
  });

  it("refuses a run directory nothing was deployed in, naming what is missing", async () => {
    const runDirectory = await runDirectoryAt(2337);
    await expect(
      openDevnetStackJourneyContext(runDirectory, "drill-1"),
    ).rejects.toThrow(
      `${runDirectory}/deploymentInfo/contract-deployment-info.json is missing`,
    );
    await expect(
      openDevnetStackJourneyContext(runDirectory, "../escape"),
    ).rejects.toThrow(/run id/u);
  });
});

describe("the adversary's node on a devnet stack", () => {
  it("reports a further node with no live supervisor as not running", async () => {
    const control = devnetStackOperatorNodeControl(
      await runDirectoryAt(2337),
      2,
    );
    expect(await control.runningServices()).toEqual([]);
    // Nothing to stop is not a failure: the hold then proves it stopped.
    await control.stop();
  });

  it("reports the stack's own node as stopped only while the run's supervisor holds it", async () => {
    const runDirectory = await runDirectoryAt(2337);
    const control = devnetStackOperatorNodeControl(runDirectory, 1);
    // Unheld, the run's supervisor may start it at any moment.
    expect(await control.runningServices()).toEqual(["midgard-node"]);
    await control.stop();
    expect(await control.runningServices()).toEqual([]);
    // Held, but the process its supervisor last started still runs.
    await mkdir(join(runDirectory, "stack/services"), { recursive: true });
    await writeFile(
      join(runDirectory, "stack/services/node.json"),
      JSON.stringify({ pid: process.pid }),
    );
    holdService(join(runDirectory, "stack/services"), "node");
    expect(await control.runningServices()).toEqual(["midgard-node"]);
  });

  it("reads the stack's own node's exit code from the run's supervisor", async () => {
    const runDirectory = await runDirectoryAt(2337);
    const control = devnetStackOperatorNodeControl(runDirectory, 1);
    await recordEvents(
      runDirectory,
      [
        { event: "start", service: "node", pid: 10 },
        { event: "held", service: "node", pid: 10 },
        { event: "exit", service: "node", pid: 10, code: 143, signal: null },
        { event: "start", service: "mg-node", pid: 11 },
        { event: "start", service: "node", pid: 12 },
        { event: "exit", service: "node", pid: 12, code: 0, signal: null },
        { event: "stopped", service: "node" },
      ],
      1,
    );
    expect(await control.exitCode()).toBe(0);
  });

  it("reads the node's exit code from its supervisor's record of the last start", async () => {
    const runDirectory = await runDirectoryAt(2337);
    const control = devnetStackOperatorNodeControl(runDirectory, 2);
    expect(await control.exitCode()).toBeUndefined();
    const earlier = [
      { event: "start", service: "node-2", pid: 10 },
      { event: "exit", service: "node-2", pid: 10, code: 7, signal: null },
    ];
    await recordEvents(runDirectory, earlier);
    expect(await control.exitCode()).toBe(7);
    // A restarted node is running again, whatever its earlier run ended with.
    const restarted = [
      ...earlier,
      { event: "start", service: "node-2", pid: 11 },
    ];
    await recordEvents(runDirectory, restarted);
    expect(await control.exitCode()).toBeUndefined();
    await recordEvents(runDirectory, [
      ...restarted,
      { event: "exit", service: "node-2", pid: 11, code: 0, signal: null },
      { event: "stopped", service: "node-2" },
    ]);
    expect(await control.exitCode()).toBe(0);
    // A node a signal ended did not shut itself down cleanly.
    await recordEvents(runDirectory, [
      { event: "start", service: "node-2", pid: 12 },
      {
        event: "exit",
        service: "node-2",
        pid: 12,
        code: null,
        signal: "SIGKILL",
      },
    ]);
    expect(await control.exitCode()).not.toBe(0);
    expect(await control.exitCode()).toBeDefined();
  });

  it("tells a refused /readyz from one that answers", async () => {
    // The run's offset places node 2 on a port this test serves.
    const server = createServer((_request, response) => {
      response.writeHead(503, { "content-type": "application/json" });
      response.end(JSON.stringify({ ready: false, reasons: ["starting"] }));
    });
    await new Promise<void>((resolve) =>
      server.listen(0, "127.0.0.1", resolve),
    );
    const { port } = server.address() as { port: number };
    // Node 2 listens on 3002 + (ogmios port - 2337).
    const control = devnetStackOperatorNodeControl(
      await runDirectoryAt(port - 3002 + 2337),
      2,
    );
    try {
      expect(await control.readReadiness()).toEqual({
        reachable: true,
        httpStatus: 503,
        body: { ready: false, reasons: ["starting"] },
      });
    } finally {
      await new Promise((resolve) => server.close(resolve));
    }
    expect(await control.readReadiness()).toEqual({ reachable: false });
  });
});
