import { execFile, spawn } from "node:child_process";
import { existsSync, readFileSync } from "node:fs";
import { join } from "node:path";

import { furtherNodeLayout } from "../../src/devnet-stack/further-nodes.js";
import {
  STACK_NODE_SERVICE,
  stackNodeHold,
} from "../../src/devnet-stack/further-nodes-cli.js";
import { makeLayout } from "../../src/devnet-stack/layout.js";
import { alive, lockOwner } from "../../src/devnet-stack/lock.js";
import { devnetStackNodeEndpoint } from "./devnet-stack-context.js";
import { isJourneyOperationsConnectionRefused } from "./operations.js";
import {
  OPERATOR_NODE_SERVICE,
  OPERATOR_READINESS_READ_TIMEOUT_MS,
  type OperatorNodeControl,
  type OperatorNodeReadiness,
} from "./operator-pause.js";
import { JourneyTransportError } from "./transport-failure.js";
import type { WatcherEvidenceExec } from "./watcher-evidence-reader.js";

/** How long one devnet-stack controller command may run before it is killed. */
const CONTROLLER_COMMAND_TIMEOUT_MS = 120_000;

/** The supervisor's record of a service's last start and what followed it. */
const lastRun = (eventsPath: string, service: string) => {
  if (!existsSync(eventsPath)) return undefined;
  const events = readFileSync(eventsPath, "utf8")
    .split("\n")
    .filter((line) => line.trim() !== "")
    .map(
      (line) =>
        JSON.parse(line) as {
          event?: string;
          service?: string;
          code?: number | null;
        },
    )
    .filter((event) => event.service === service);
  const started = events.map((event) => event.event).lastIndexOf("start");
  if (started === -1) return undefined;
  return events.slice(started + 1).find((event) => event.event === "exit");
};

/**
 * The adversary's node as the devnet stack runs it. A further node is a
 * `node-<n>` service under its own supervisor, which this stops (the
 * supervisor stops its service). The stack's own node is the `node` service
 * of the run's supervisor, which this holds (`service-hold.ts`). Either is
 * started again through the run's controller (`join-node --no-register
 * --no-wait`). Its data, database and journal stay. Its exit code is the one
 * its supervisor recorded for the service's last start.
 */
export const devnetStackOperatorNodeControl = (
  runDirectory: string,
  node: number,
): OperatorNodeControl => {
  const layout = makeLayout(runDirectory);
  const own = node === 1 ? layout : furtherNodeLayout(layout, node);
  const service = node === 1 ? STACK_NODE_SERVICE : `node-${node.toString()}`;
  const endpoint = devnetStackNodeEndpoint(runDirectory, node);
  const stackNode = stackNodeHold(layout);
  const startCommand = [
    process.execPath,
    join(layout.toolsRoot, "dist/devnet-stack.js"),
    "join-node",
    "--run-dir",
    runDirectory,
    "--node",
    node.toString(),
    "--no-register",
    "--no-wait",
  ];
  const stopFurtherNode = async () => {
    const pid = lockOwner(own.supervisorPid);
    if (pid === undefined) return;
    process.kill(pid, "SIGTERM");
    const deadline = performance.now() + CONTROLLER_COMMAND_TIMEOUT_MS;
    while (alive(pid)) {
      if (performance.now() >= deadline)
        throw new Error(
          `Node ${node.toString()}'s supervisor ${pid.toString()} did not stop within ${CONTROLLER_COMMAND_TIMEOUT_MS.toString()} ms`,
        );
      await new Promise((resolve) => setTimeout(resolve, 250));
    }
  };
  return Object.freeze({
    name: `${runDirectory} ${service}`,
    stop:
      node === 1
        ? () => stackNode.hold(CONTROLLER_COMMAND_TIMEOUT_MS)
        : stopFurtherNode,
    start: () =>
      new Promise<void>((resolve, reject) => {
        execFile(
          startCommand[0]!,
          startCommand.slice(1),
          {
            cwd: "/",
            encoding: "utf8",
            timeout: CONTROLLER_COMMAND_TIMEOUT_MS,
          },
          (error, _stdout, stderr) => {
            if (error === null) resolve();
            else
              reject(
                new Error(
                  `Could not start node ${node.toString()} of ${runDirectory}: ${stderr.trim().split("\n").slice(-5).join(" | ") || error.message}`,
                  { cause: error },
                ),
              );
          },
        );
      }),
    startCommand,
    runningServices: () =>
      Promise.resolve(
        node === 1
          ? // Held, the run's supervisor starts it no more; its last process
            // must be gone too.
            stackNode.held() && stackNode.stopped()
            ? []
            : [OPERATOR_NODE_SERVICE]
          : // A further node's supervisor outlives its service only while it
            // restarts it, so a live supervisor is a node that runs or is
            // about to.
            lockOwner(own.supervisorPid) === undefined
            ? []
            : [OPERATOR_NODE_SERVICE],
      ),
    exitCode: () => {
      const exit = lastRun(own.supervisorEvents, service);
      // A service a signal ended has no code; it did not exit cleanly.
      return Promise.resolve(exit === undefined ? undefined : (exit.code ?? 1));
    },
    readReadiness: async (): Promise<OperatorNodeReadiness> => {
      let response: Response;
      try {
        response = await fetch(new URL("/readyz", endpoint), {
          signal: AbortSignal.timeout(OPERATOR_READINESS_READ_TIMEOUT_MS),
        });
      } catch (cause) {
        if (isJourneyOperationsConnectionRefused(cause))
          return { reachable: false };
        throw cause;
      }
      const text = await response.text();
      let body: unknown = text;
      try {
        body = JSON.parse(text);
      } catch {
        // A non-JSON answer still proves something is serving the port.
      }
      return { reachable: true, httpStatus: response.status, body };
    },
  });
};

/**
 * The devnet stack's watcher, a host process: the reader script runs with
 * this Node in the watcher's own package directory, where the watcher's
 * process resolves `./dist/index.js`, and reads the journal that process
 * writes. A reader that did not run is a `JourneyTransportError`.
 */
export const devnetStackWatcherEvidenceExec = (
  runDirectory: string,
): WatcherEvidenceExec => {
  const { watcherRoot } = makeLayout(runDirectory);
  return ({ script, request }) =>
    new Promise((resolve, reject) => {
      const child = spawn(
        process.execPath,
        ["--input-type=module", "-e", script, request],
        { cwd: watcherRoot, stdio: ["ignore", "pipe", "pipe"] },
      );
      const stdout: Buffer[] = [];
      const stderr: Buffer[] = [];
      const timer = setTimeout(() => child.kill("SIGKILL"), 120_000);
      child.stdout.on("data", (chunk: Buffer) => stdout.push(chunk));
      child.stderr.on("data", (chunk: Buffer) => stderr.push(chunk));
      child.on("error", (cause) => {
        clearTimeout(timer);
        reject(
          new JourneyTransportError(
            `Could not read the devnet stack watcher's evidence: ${cause.message}`,
            { cause },
          ),
        );
      });
      child.on("close", (code) => {
        clearTimeout(timer);
        if (code === 0) resolve(Buffer.concat(stdout).toString("utf8"));
        else
          reject(
            new JourneyTransportError(
              `Could not read the devnet stack watcher's evidence: ${Buffer.concat(stderr).toString("utf8").trim().split("\n").slice(-5).join(" | ") || `the reader exited with code ${String(code)}`}`,
            ),
          );
      });
    });
};
