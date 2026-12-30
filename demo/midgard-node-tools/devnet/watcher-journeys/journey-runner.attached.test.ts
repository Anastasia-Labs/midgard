import { mkdir, readFile } from "node:fs/promises";
import { join } from "node:path";
import { setTimeout as pause } from "node:timers/promises";

import { afterAll, afterEach, describe, expect, it, vi } from "vitest";

import {
  createPublicTls,
  removePublicTls,
  tls,
} from "../../tests/full-stack-public-config.fixtures.js";
import { writeJourneyArtifact } from "./artifacts.js";
import {
  closeStackWatchers,
  fingerprint,
  liveStatus,
  removeStackDirectories,
  runningStackWatcher,
  STACK_GENESIS,
  STACK_REQUIRED_BOND_LOVELACE,
} from "./attached-journey-session.test-support.js";
import type {
  JourneyBlock,
  JourneyFixtureStage,
  StagedJourney,
} from "./fixture.js";
import { attachedJourneyMode } from "./journey-runner.attached-mode.js";
import { runJourneyCampaign } from "./journey-runner.js";
import { runAutonomousWatcherJourney } from "./journey-runner.run-autonomous-watcher-journey.js";
import { openAttachedJourneySession } from "./journey-session.open-attached-journey-session.js";
import {
  composedPublicOperator2,
  stopComposedServices,
} from "./public-operator2.test-support.js";
import { STACK_DA_REFUSED_CATEGORIES } from "./stack-da-publication.js";

afterAll(removeStackDirectories);
afterEach(async () => {
  vi.unstubAllEnvs();
  await stopComposedServices();
  await closeStackWatchers();
});

const readJson = async (path: string) =>
  JSON.parse(await readFile(path, "utf8")) as Record<string, unknown>;

// These fixtures stage by hand; only a time limit reads a staging's cover.
const stackShiftCoverMs = () => {
  throw new Error("A hand-staged fixture has no staging shift cover");
};

describe("journey runner on an attached stack", () => {
  it("checks outstanding evidence even when every family has a passed result", async () => {
    const stack = await runningStackWatcher(liveStatus());
    const session = await openAttachedJourneySession(
      stack.context,
      stack.options(),
    );
    try {
      const directory = join(stack.runDirectory, "work/journeys/doubleSpend");
      await mkdir(directory);
      await writeJourneyArtifact(join(directory, "result.json"), {
        status: "passed",
        executionPolicy: "authenticated-inclusion",
        hubOraclePolicyId: fingerprint,
        completion: {},
      });
      await writeJourneyArtifact(
        join(directory, "pending-evidence-stamp.json"),
        {
          hubOraclePolicyId: fingerprint,
          releaseFinalityPolicyDigest: "stale-policy",
        },
      );
      const unexpected = async (): Promise<never> => {
        throw new Error("a completed family was restaged");
      };
      const resume = () =>
        runJourneyCampaign(
          session,
          [{ category: "doubleSpend", stackShiftCoverMs, stage: unexpected }],
          unexpected,
        );
      await expect(resume()).rejects.toThrow(/stale-policy/);
      await writeJourneyArtifact(
        join(directory, "finalized-evidence-stamp.json"),
        {},
      );
      await resume();
    } finally {
      await session.close();
    }
  });

  it("reads the stack's genesis, holds operator-2, and launches nothing", async () => {
    const stack = await runningStackWatcher(liveStatus());
    const session = await openAttachedJourneySession(
      stack.context,
      stack.options(),
    );
    const directory = join(stack.runDirectory, "work/journeys/doubleSpend");
    let seen: Record<string, unknown> | undefined;
    // The family's own staging, as every family stages: the runner hands it
    // the stack's context, the session's replayed ledger and the stack's
    // confirmed transactions.
    const stage = async (input: JourneyFixtureStage) => {
      seen = {
        operator2: [...stack.operator2.calls],
        context: input.context,
        directory: input.directory,
        ledgerAt: input.ledgerAt,
        readsConfirmedTransactions:
          typeof input.readConfirmedTransaction === "function",
        timing: await readJson(join(directory, "timing-plan.json")),
      };
      throw new Error("staged");
    };
    await expect(
      runAutonomousWatcherJourney(
        stack.runDirectory,
        { category: "doubleSpend", stackShiftCoverMs, stage },
        { session },
      ),
    ).rejects.toThrow("staged");
    expect(seen).toMatchObject({
      // Operator-2's node stopped before the drill signed anything as it.
      operator2: ["stop"],
      context: stack.context,
      directory,
      ledgerAt: session.ledgerAt,
      readsConfirmedTransactions: true,
      timing: {
        cadence: {
          slotLengthSeconds: STACK_GENESIS.slotLength,
          activeSlotsCoeff: STACK_GENESIS.activeSlotsCoeff,
          confirmationDepth: session.releaseFinality.policy.confirmationDepth,
        },
      },
    });
    expect(await readJson(join(directory, "failure.json"))).toMatchObject({
      activeStage: "invalid commitment and DA attestations",
      error: { message: "staged" },
    });
    // The failed run closed its session, which started operator-2 again.
    expect(stack.operator2.calls).toEqual(["stop", "start"]);
    // Only the stack watcher's own operations endpoint was asked anything.
    expect(new Set(stack.requests)).toEqual(new Set(["/v1/status"]));
  });

  it.each([...STACK_DA_REFUSED_CATEGORIES])(
    "refuses %s before it can stop operator-2 or stage an uncommittable block",
    async (category) => {
      const stack = await runningStackWatcher(liveStatus());
      await expect(
        openAttachedJourneySession(
          stack.context,
          stack.options(undefined, [{ category }]),
        ),
      ).rejects.toThrow(
        `An honest committee refuses ${category} before commit`,
      );
      expect(stack.operator2.calls).toEqual([]);
      expect(stack.requests).toEqual([]);
    },
  );

  describe("watching a fault after a committee commit", () => {
    const headerHash = "34".repeat(28);
    const fault = { headerHash } as JourneyBlock;
    const stageCommitted = async (
      input: JourneyFixtureStage,
    ): Promise<StagedJourney> => {
      expect(input.beforeFaultCommit).toBeDefined();
      await input.onFaultCommitted?.(fault);
      return {
        predecessor: fault,
        current: fault,
        target: { kind: "attested", txHash: "cd".repeat(32) },
        commitHonestSuccessor: () =>
          Promise.reject(
            new Error("the stack's own node commits the successor"),
          ),
      };
    };
    const awaitingDa = {
      ready: false,
      reasons: ["landed_block_awaiting_da"],
      l1Follower: {
        readiness: [
          {
            reason: "landed_block_awaiting_da",
            detail: `block ${headerHash} awaits its DA payload`,
          },
        ],
      },
    };

    it("on a public stack, reads our node over HTTPS, and holds and resumes operator-2 behind its ingress", async () => {
      await createPublicTls();
      try {
        const stackTls = {
          caFile: join(tls.directory, "ca.pem"),
          certFile: join(tls.directory, "node.pem"),
          keyFile: join(tls.directory, "node.key"),
          servername: tls.host,
        };
        // Operator-2's public instance, running: its ingress fronts its node.
        const operator2 = await composedPublicOperator2(stackTls);
        await operator2.up();
        vi.stubEnv("PATH", operator2.path);
        // Operator-2 holds the bond its one family may post.
        const stack = await runningStackWatcher(liveStatus(), {
          tls: stackTls,
          operator2Lovelace: STACK_REQUIRED_BOND_LOVELACE,
        });
        stack.served.nodeReadyz = awaitingDa;
        // The journey's own Compose control of operator-2, not a stand-in.
        const session = await openAttachedJourneySession(stack.context, {
          exec: stack.exec,
          operator2: {
            composeProject: operator2.composeProject,
            endpoint: operator2.endpoint,
          },
          families: [{ category: "zeroInput" }],
        });
        try {
          const before = (await operator2.invocations()).length;
          const directory = join(stack.runDirectory, "work/journeys/zeroInput");
          await mkdir(directory, { recursive: true });
          const mode = attachedJourneyMode(session, directory);
          try {
            await mode.stageFixture(
              {
                category: "zeroInput",
                stackShiftCoverMs,
                stage: stageCommitted,
              },
              { directory, onStage: () => {} },
            );
          } finally {
            await mode.close?.();
          }
          // Our node's hold was read over its HTTPS port.
          expect(stack.nodeRequests).toContain("/readyz");
          // Held: no service of operator-2's runs and nothing answers its
          // endpoint, the ingress included.
          await expect(session.operator2.assertStopped()).resolves.toEqual(
            expect.objectContaining({
              runningServices: ["postgres"],
              readyz: "connection_refused",
            }),
          );
          // Resumed: the ingress answers its own 503 until the node serves.
          await expect(session.operator2.resume()).resolves.toEqual(
            expect.objectContaining({
              terminal: "ready",
              observedReasons: [[]],
            }),
          );
          const answers = await operator2.ingressAnswers();
          expect(answers).toContain("503 unavailable");
          expect(answers.at(-1)).toBe("200");
          expect((await operator2.invocations()).slice(before)).toEqual(
            expect.arrayContaining([
              "stop midgard-node public-ingress",
              "start midgard-node public-ingress",
            ]),
          );
        } finally {
          await session.close();
        }
      } finally {
        await removePublicTls();
      }
    }, 60_000);

    it("stops watching the node when public DA preflight fails", async () => {
      const stack = await runningStackWatcher(liveStatus());
      stack.served.nodeReadyz = awaitingDa;
      const session = await openAttachedJourneySession(
        stack.context,
        stack.options(),
      );
      try {
        await expect(
          runAutonomousWatcherJourney(
            stack.runDirectory,
            {
              category: "doubleSpend",
              stackShiftCoverMs,
              stage: stageCommitted,
            },
            { session },
          ),
        ).rejects.toThrow();
      } finally {
        await session.close();
      }
      expect(
        await readJson(
          join(stack.runDirectory, "work/journeys/doubleSpend/failure.json"),
        ),
      ).toMatchObject({ activeStage: "production public DA preflight" });
      expect(stack.nodeRequests).toContain("/readyz");
      const reads = stack.nodeRequests.length;
      // A watch still running reads /readyz again within its 5 s interval.
      await pause(6_000);
      expect(stack.nodeRequests).toHaveLength(reads);
    }, 30_000);
  });
});
