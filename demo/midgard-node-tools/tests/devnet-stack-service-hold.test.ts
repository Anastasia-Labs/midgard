import { existsSync, mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { expect, it } from "vitest";

import {
  holdService,
  releaseService,
  serviceHeld,
} from "../src/devnet-stack/service-hold.js";
import {
  DEFAULT_POLICY,
  superviseServices,
  type SupervisorPaths,
} from "../src/devnet-stack/supervisor.js";

const policy = {
  ...DEFAULT_POLICY,
  initialBackoffMs: 20,
  maxBackoffMs: 40,
  prestartRetryMs: 20,
  probeIntervalMs: 20,
  stopGraceMs: 2_000,
  holdPollMs: 10,
};
const pause = (ms: number) => new Promise((resolve) => setTimeout(resolve, ms));
const until = async (condition: () => boolean) => {
  const deadline = Date.now() + 10_000;
  while (!condition()) {
    if (Date.now() >= deadline)
      throw new Error("supervisor condition timed out");
    await pause(10);
  }
};
const pathsAt = (runDir: string): SupervisorPaths => ({
  runDir,
  pidDir: join(runDir, "stack/services"),
  events: join(runDir, "events.ndjson"),
  serviceLog: (name) => join(runDir, `${name}.log`),
});
const count = (paths: SupervisorPaths, event: string, service: string) =>
  !existsSync(paths.events)
    ? 0
    : readFileSync(paths.events, "utf8")
        .trim()
        .split("\n")
        .map((line) => JSON.parse(line) as Record<string, unknown>)
        .filter((entry) => entry.event === event && entry.service === service)
        .length;
const service = (dir: string, name: string, script: string) => ({
  name,
  command: process.execPath,
  args: ["-e", script],
  cwd: dir,
  env: {},
});
const RUNS = "setInterval(() => {}, 1000)";

it("stops a held service, keeps it stopped, and starts it again once released", async () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-hold-"));
  const paths = pathsAt(dir);
  const abort = new AbortController();
  const running = superviseServices(
    [service(dir, "node", RUNS), service(dir, "other", RUNS)],
    paths,
    abort.signal,
    policy,
  );
  try {
    await until(() => count(paths, "start", "node") === 1);
    holdService(paths.pidDir, "node");
    await until(() => count(paths, "exit", "node") === 1);
    expect(count(paths, "held", "node")).toBe(1);
    await pause(200);
    expect(count(paths, "start", "node")).toBe(1);
    // The hold stops no other service.
    expect(count(paths, "exit", "other")).toBe(0);
    releaseService(paths.pidDir, "node");
    await until(() => count(paths, "start", "node") === 2);
  } finally {
    abort.abort();
    await running;
    rmSync(dir, { recursive: true, force: true });
  }
});

it("holds a service that stopped itself and starts it again once released", async () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-hold-"));
  const paths = pathsAt(dir);
  const abort = new AbortController();
  const running = superviseServices(
    [service(dir, "node", "process.exit(0)"), service(dir, "other", RUNS)],
    paths,
    abort.signal,
    policy,
  );
  try {
    await until(() => count(paths, "stopped", "node") === 1);
    expect(serviceHeld(paths.pidDir, "node")).toBe(true);
    await pause(200);
    // Its own stop holds it; only the release starts it.
    expect(count(paths, "start", "node")).toBe(1);
    releaseService(paths.pidDir, "node");
    await until(() => count(paths, "stopped", "node") === 2);
    expect(count(paths, "start", "node")).toBe(2);
  } finally {
    abort.abort();
    await running;
    rmSync(dir, { recursive: true, force: true });
  }
});

it("does not start a service held before the supervisor started", async () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-hold-"));
  const paths = pathsAt(dir);
  const abort = new AbortController();
  holdService(paths.pidDir, "node");
  const running = superviseServices(
    [service(dir, "node", RUNS), service(dir, "other", RUNS)],
    paths,
    abort.signal,
    policy,
  );
  try {
    await until(() => count(paths, "start", "other") === 1);
    await pause(200);
    expect(count(paths, "start", "node")).toBe(0);
    // The events say why it is not running.
    expect(count(paths, "held", "node")).toBe(1);
    releaseService(paths.pidDir, "node");
    await until(() => count(paths, "start", "node") === 1);
  } finally {
    abort.abort();
    await running;
    rmSync(dir, { recursive: true, force: true });
  }
});

it("ends once every service it runs has stopped itself, leaving each held", async () => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-hold-"));
  const paths = pathsAt(dir);
  try {
    await superviseServices(
      [service(dir, "node", "process.exit(0)")],
      paths,
      new AbortController().signal,
      policy,
    );
    expect(count(paths, "stopped", "node")).toBe(1);
    expect(count(paths, "supervisor-stop", undefined as never)).toBe(1);
    expect(serviceHeld(paths.pidDir, "node")).toBe(true);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
