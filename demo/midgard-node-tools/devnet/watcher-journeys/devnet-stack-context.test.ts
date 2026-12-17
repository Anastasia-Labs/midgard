import { mkdir, mkdtemp, rm, writeFile } from "node:fs/promises";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { afterAll, describe, expect, it } from "vitest";

import {
  devnetStackJourneyTimingPaths,
  devnetStackOperator2Endpoint,
  devnetStackOperatorNodeControl,
  openDevnetStackJourneyContext,
} from "./devnet-stack-context.js";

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

/** Node 2's supervisor record, as its supervisor appends it. */
const recordEvents = async (
  runDirectory: string,
  events: readonly Record<string, unknown>[],
) => {
  const logs = join(runDirectory, "stack/node-2/logs");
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

  it("finds operator-2's node at node 2's port of the run's offset", async () => {
    expect(devnetStackOperator2Endpoint(await runDirectoryAt(2337))).toBe(
      "http://127.0.0.1:3002",
    );
    expect(devnetStackOperator2Endpoint(await runDirectoryAt(2437))).toBe(
      "http://127.0.0.1:3102",
    );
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

describe("operator-2's node on a devnet stack", () => {
  it("reports a node with no live supervisor as not running", async () => {
    const control = devnetStackOperatorNodeControl(await runDirectoryAt(2337));
    expect(await control.runningServices()).toEqual([]);
    // Nothing to stop is not a failure: the hold then proves it stopped.
    await control.stop();
  });

  it("reads the node's exit code from its supervisor's record of the last start", async () => {
    const runDirectory = await runDirectoryAt(2337);
    const control = devnetStackOperatorNodeControl(runDirectory);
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
