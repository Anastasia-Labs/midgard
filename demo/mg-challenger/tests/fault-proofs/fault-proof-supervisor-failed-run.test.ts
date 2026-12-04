import { mkdtemp, rm } from "node:fs/promises";

import { afterEach, describe, expect, it, vi } from "vitest";

import { unsafeCreateWatcherFaultProofSupervisorForTest } from "../../src/fault-proofs/fault-proof-supervisor.create-watcher-fault-proof-supervisor.js";
import { makeWatcherDeploymentAuthorityFixture } from "../support/deployment-authority-fixture.build-watcher-deployment-authority-fixture.js";

// The jobs here are double spends, so the installed
// scope is narrowed to that family for this file only.
vi.mock("../../src/fault-proofs/fault-proof-application.js", async (load) => {
  const actual =
    await load<
      typeof import("../../src/fault-proofs/fault-proof-application.js")
    >();
  return {
    ...actual,
    WATCHER_INSTALLED_WORKFLOW_CATEGORIES: Object.freeze(["doubleSpend"]),
  };
});

const directories: string[] = [];
afterEach(async () => {
  await Promise.all(
    directories
      .splice(0)
      .map(async (path) => rm(path, { recursive: true, force: true })),
  );
});

const deploymentIdentity = makeWatcherDeploymentAuthorityFixture().result;
const QUEUE_KEY = Uint8Array.from({ length: 32 }, () => 0x5a);
const ROLLBACK_GENERATION = "3";
const createProcess = (
  root: string,
  run: (mode: "run" | "resume") => Promise<unknown>,
) =>
  unsafeCreateWatcherFaultProofSupervisorForTest({
    journalRoot: root,
    hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
    unsafeQueueAuthenticationKeyForTest: QUEUE_KEY,
    run: async (job) => await run(job.mode),
  });

describe("fault-proof supervisor over a run that failed before its journal", () => {
  it("requeues the job in the next process instead of reading a durable finish", async () => {
    const root = await mkdtemp("/var/tmp/midgard-fault-supervisor-failed-");
    directories.push(root);
    const job = Object.freeze({
      mode: "run" as const,
      category: "doubleSpend" as const,
      headerHash: "11".repeat(28),
      decisionDigest: "22".repeat(32),
      rollbackGeneration: ROLLBACK_GENERATION,
    });
    const failed = createProcess(root, async () => {
      throw new Error("workflow failed before its first journal entry");
    });
    await failed.recoverExisting(null);
    await expect(failed.unsafeRunOrResumeForTest(job)).rejects.toThrow(
      "workflow failed before its first journal entry",
    );
    expect(failed.status().phase).toBe("blocked");
    await failed.close();

    const modes: string[] = [];
    const next = createProcess(root, async (mode) => {
      modes.push(mode);
      return mode;
    });
    // The queue recorded the objective before the run failed, so the next
    // process recovers it as a fresh run: it has no journal to resume.
    await expect(next.recoverExisting(null)).resolves.toBe(1);
    await vi.waitFor(() => expect(modes).toEqual(["run"]));
    await expect(next.unsafeRunOrResumeForTest(job)).resolves.toBe("run");
    await next.close();
    expect(modes).toEqual(["run", "run"]);
  }, 60_000);
});
