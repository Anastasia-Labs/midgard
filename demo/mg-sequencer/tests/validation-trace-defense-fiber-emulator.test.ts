/**
 * The defending operator's tick on the real deployment in the emulator,
 * over the node's follower, intent journal and landed rows, with the
 * operator's own wallet (its pocket selected) playing:
 *
 * - a case opened on our block is answered by a Defend, held under the
 *   state-queue lease until it lands, well before the operator's side clock
 *   runs out; both the Defend and the operator's next commit authenticate our
 *   active-operator node as a read-only reference input without spending it;
 * - while a signed commit is unresolved no Defend is built, and the due
 *   Defend does not count as waiting, also when the commit was signed while
 *   the Defend waited for the control plane; once the commit lands and is
 *   reconciled, the Defend lands while referencing the same untouched active
 *   node;
 * - a case on our block with no active-operator node of ours names a
 *   state that fails readiness, and nothing is built;
 * - once our side clock has run out no Defend is built, commits do not
 *   pause, and the case is named late;
 * - with no L1 follower view the tick does nothing and names nothing.
 */
import { MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS } from "@al-ft/midgard-core";
import {
  commitSceneSuccessor,
  falseClaimMaterial,
  openFalseClaim,
} from "@al-ft/midgard-fault-proofs/test-support/validation-trace-defender-scene";
import { SqlClient } from "@effect/sql";
import {
  generateEmulatorAccount,
  getAddressDetails,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { StateQueueMutationLeasesDB } from "../src/database/index.js";
import { shouldSkipForDueValidationTraceDefense } from "../src/fibers/block-commitment.validation-trace-defense-pause.js";
import { FollowerWriteFixture } from "../src/services/follower-write-gate.js";
import { IntentJournalWithoutFollower } from "../src/services/intent-journal.js";
import { VALIDATION_TRACE_DEFENSE_LEASE_HOLDER } from "../src/validation-trace-defense/health.js";
import type { DefenseMaterialWorker } from "../src/validation-trace-defense/material.js";
import { validationTraceDefenseTick } from "../src/validation-trace-defense/tick.js";
import { awaitEmulatorTipPastDeadline } from "./helpers/emulator-observed-tip.js";
import { testDatabases } from "./helpers/l1-events-store.js";
import { prepareUnderTestLease } from "./helpers/mutation-lease.js";
import {
  insertCommitIntent,
  land,
  ownLandedRow,
} from "./helpers/own-block-facts.js";
import { header, journalFixture } from "./helpers/own-journal-fixture.js";
import {
  type DefenseScene,
  inputsOf,
  openDefenseScene,
  outRefOf,
  referenceInputsOf,
  startedAtOf,
} from "./helpers/validation-trace-defense-scene.js";

const databases = testDatabases();
const opened: DefenseScene[] = [];
afterEach(async () => {
  await Promise.all(opened.splice(0).map(({ env }) => env.close()));
});
afterAll(async () => {
  await databases.dropAll();
});

/** The scene with a false claim opened on our passing block. */
const openWithClaim = async () => {
  const s = await openDefenseScene(databases);
  opened.push(s);
  const claim = await openFalseClaim(
    s.scene,
    await falseClaimMaterial(s.scene),
    40,
  );
  await s.env.follow();
  return { s, claim };
};

/** The Defend that left `caseUnit`'s live case output. */
const defendOf = (s: DefenseScene, caseUnit: string) => {
  const caseOutput = s.liveByUnit(caseUnit);
  if (caseOutput === undefined) throw new Error("the case is not live");
  return { hash: caseOutput.txHash, ...s.landed(caseOutput.txHash) };
};

/**
 * Journals a signed commit of `commitHeader` on the scene's tail block,
 * anchored at the follower's tip, with its commit intent: the node's live
 * journal, unresolved.
 */
const prepareSignedCommit = async (s: DefenseScene, commitHeader: Buffer) => {
  const intended = Buffer.alloc(32, 0x5c);
  await s.inNode(
    Effect.gen(function* () {
      yield* prepareUnderTestLease({
        ...journalFixture(commitHeader),
        preparedTxHash: intended,
      });
      const sql = yield* SqlClient.SqlClient;
      const [tip] = yield* sql<{ hash: Buffer; height: number; slot: number }>`
        SELECT hash, height, slot FROM l1_blocks
        ORDER BY height DESC LIMIT 1`;
      yield* sql`UPDATE pending_block_finalizations
        SET intended_tx_hash = ${intended},
          base_tail_header_hash = ${tailOf(s)},
          commit_anchor_hash = ${tip!.hash},
          commit_anchor_height = ${tip!.height},
          commit_anchor_slot = ${tip!.slot}
        WHERE header_hash = ${commitHeader}`;
      yield* insertCommitIntent(
        commitHeader,
        intended,
        Buffer.from("84a0a0f5f6", "hex"),
      );
    }).pipe(Effect.provideService(FollowerWriteFixture, true)),
  );
};

/** The scene's tail block: the one the next commit builds on. */
const tailOf = (s: DefenseScene) =>
  Buffer.from(s.scene.forced.evidence.headerHash, "hex");

/** A material worker running the ES module `source`, bound by `timeoutMs`. */
const workerOf = (
  source: string,
  timeoutMs = 60_000,
): DefenseMaterialWorker => ({
  entry: new URL(`data:text/javascript,${encodeURIComponent(source)}`),
  timeoutMs,
});

describe("the validation-trace defender's tick", () => {
  it("lands the Defend of a case on our block before our clock runs out, referencing our active node without spending it", async () => {
    const { s, claim } = await openWithClaim();
    const activeNodeBefore = s.liveByUnit(s.scene.operator.nodeUnit)!;
    const holders: (string | undefined)[] = [];
    const played = await s.tick(s.port, async () => {
      const lease = await s.inNode(StateQueueMutationLeasesDB.retrieveActive());
      holders.push(lease?.holder);
    });
    expect(played).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "landed" },
    ]);
    // The Defend held the state-queue lease until it landed, and released it.
    expect(holders).toStrictEqual([VALIDATION_TRACE_DEFENSE_LEASE_HOLDER]);
    expect(
      await s.inNode(StateQueueMutationLeasesDB.retrieveActive()),
    ).toBeUndefined();
    const defend = defendOf(s, claim.caseUnit);
    expect(defend.hash).not.toBe(claim.caseUtxo.txHash);
    expect(inputsOf(defend.cbor)).toContain(outRefOf(claim.caseUtxo));
    expect(defend.at).toBeLessThan(
      startedAtOf(claim.caseUtxo) + MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    );
    // The Defend authenticated our active node as a read-only reference input.
    const defendedNode = s.liveByUnit(s.scene.operator.nodeUnit)!;
    expect(outRefOf(defendedNode)).toBe(outRefOf(activeNodeBefore));
    expect(referenceInputsOf(defend.cbor)).toContain(
      outRefOf(activeNodeBefore),
    );
    expect(inputsOf(defend.cbor)).not.toContain(outRefOf(activeNodeBefore));

    // Defended: no Defend is due, and readiness is clean; the next tick
    // plays our first reveal.
    expect(await s.tick()).toStrictEqual([
      expect.objectContaining({ kind: "reveal", outcome: "submitted" }),
    ]);
    const health = await s.health();
    expect(health.dueDefends).toStrictEqual([]);
    expect((await s.readiness()).reasons).toStrictEqual([]);
    expect(await s.inNode(shouldSkipForDueValidationTraceDefense)).toBe(false);

    const commit = await commitSceneSuccessor(s.scene);
    await s.env.follow();
    // Commits also authenticate our active node via reference input without spending it.
    expect(outRefOf(commit.activeNode)).toBe(outRefOf(activeNodeBefore));
  });

  it("builds no Defend while a signed commit is unresolved, and defends over the commit once it is reconciled", async () => {
    const { s, claim } = await openWithClaim();
    const commitHeader = header("defender-commit-in-flight");
    await prepareSignedCommit(s, commitHeader);
    // The commit's fiber may hold the L1 control plane meanwhile: the
    // Defend does not wait on it.
    const plane = await s.holdControlPlane();
    const sentBefore = s.env.sent.length;
    expect(await s.tick()).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "commit_in_flight" },
    ]);
    await plane.release();
    expect(s.env.sent.length).toBe(sentBefore);
    const waiting = await s.health();
    expect(waiting.dueDefends.map(({ subject }) => subject)).toStrictEqual([
      claim.caseUnit,
    ]);
    expect(waiting.defendFirstDue.has(claim.caseUnit)).toBe(false);

    // The commit lands, and the node processes its landing: its journal is
    // landed.
    const commit = await commitSceneSuccessor(s.scene);
    await s.env.follow();
    await s.inNode(
      land(
        ownLandedRow(
          commitHeader.toString("hex"),
          s.scene.forced.evidence.headerHash,
        ),
      ),
    );

    expect(await s.tick()).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "landed" },
    ]);
    const defend = defendOf(s, claim.caseUnit);
    expect(referenceInputsOf(defend.cbor)).toContain(
      outRefOf(commit.activeNode),
    );
    expect(inputsOf(defend.cbor)).not.toContain(outRefOf(commit.activeNode));
    expect(outRefOf(s.liveByUnit(s.scene.operator.nodeUnit)!)).toBe(
      outRefOf(commit.activeNode),
    );
    expect(defend.at).toBeLessThan(
      startedAtOf(claim.caseUtxo) + MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS,
    );
  });

  it("builds no Defend over a commit signed while it waited for the control plane", async () => {
    const { s, claim } = await openWithClaim();
    const plane = await s.holdControlPlane();
    const sentBefore = s.env.sent.length;
    const ticking = s.inNode(validationTraceDefenseTick(s.port));
    await s.defendWaitsForPlane();
    // The commit holding the control plane signs and journals its block.
    await prepareSignedCommit(s, header("defender-commit-under-plane"));
    await plane.release();
    expect(await ticking).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "commit_in_flight" },
    ]);
    expect(s.env.sent.length).toBe(sentBefore);
    expect(s.liveByUnit(claim.caseUnit)!.txHash).toBe(claim.caseUtxo.txHash);
  });

  it("names a case on our block with no active node of ours as failing readiness, and builds nothing", async () => {
    const { s, claim } = await openWithClaim();
    const stranger = getAddressDetails(
      generateEmulatorAccount({ lovelace: 0n }).address,
    ).paymentCredential!.hash;
    const sentBefore = s.env.sent.length;
    expect(await s.tick({ ...s.port, ourVkh: stranger })).toStrictEqual([]);
    expect(s.env.sent.length).toBe(sentBefore);
    const health = await s.health();
    expect(health.dueDefends).toStrictEqual([]);
    expect(health.states).toContainEqual(
      expect.objectContaining({
        state: "validation-trace-defense-not-active",
        subject: claim.caseUnit,
        failsReadiness: true,
      }),
    );
    expect((await s.readiness()).reasons).toContainEqual(
      expect.stringMatching(/^validation-trace-defense-not-active:/u),
    );
    // With our node, the same case is answered.
    expect(await s.tick()).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "landed" },
    ]);
    expect((await s.readiness()).reasons).toStrictEqual([]);
  });

  it("retries a case whose material worker fails or never answers, keeps nothing for it, and defends once the worker builds", async () => {
    const { s, claim } = await openWithClaim();
    const hung = "validation-trace-defense-hung-worker";
    const heard = new BroadcastChannel(hung);
    let beats = 0;
    heard.onmessage = () => {
      beats += 1;
    };
    try {
      for (const failing of [
        workerOf('throw new Error("the build cannot start");'),
        workerOf('import "node:no-such-module";'),
        workerOf("process.exit(3);"),
        workerOf(""),
        workerOf(
          `const beat = new BroadcastChannel(${JSON.stringify(hung)}); setInterval(() => beat.postMessage("alive"), 10);`,
          500,
        ),
      ]) {
        const sentBefore = s.env.sent.length;
        expect(
          await s.tick({ ...s.port, materialWorker: failing }),
        ).toStrictEqual([]);
        expect(s.env.sent.length).toBe(sentBefore);
        expect((await s.health()).states).toMatchObject([
          {
            state: "validation-trace-defense-material-unavailable",
            subject: claim.caseUnit,
            detail: expect.stringMatching(/the defense material worker/u),
          },
        ]);
        expect(s.port.cache.has(claim.caseUnit)).toBe(false);
      }
      // The worker that never answered was ended at its bound.
      expect(beats).toBeGreaterThan(0);
      await new Promise((resolve) => setTimeout(resolve, 100));
      const ended = beats;
      await new Promise((resolve) => setTimeout(resolve, 300));
      expect(beats).toBe(ended);
    } finally {
      heard.close();
    }
    expect(await s.tick()).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "landed" },
    ]);
  });

  it("builds no Defend once our side clock has run out, and names it late", async () => {
    const { s, claim } = await openWithClaim();
    const { emulator } = s.scene.h;
    const deadline =
      startedAtOf(claim.caseUtxo) + MIDGARD_VALIDATION_DISPUTE_SIDE_CLOCK_MS;
    // Past it even for the earliest lower bound the tip admits: the Defend's
    // bound sits the submit margin behind the observed tip.
    awaitEmulatorTipPastDeadline(emulator, deadline);
    const sentBefore = s.env.sent.length;
    expect(await s.tick()).toStrictEqual([
      { kind: "defend", subject: claim.caseUnit, outcome: "past_deadline" },
    ]);
    expect(s.env.sent.length).toBe(sentBefore);
    expect(s.liveByUnit(claim.caseUnit)!.txHash).toBe(claim.caseUtxo.txHash);
    expect(
      await s.inNode(StateQueueMutationLeasesDB.retrieveActive()),
    ).toBeUndefined();
    // Past its deadline the Defend is no longer due: commits do not pause.
    expect((await s.health()).dueDefends).toStrictEqual([]);
    expect(await s.inNode(shouldSkipForDueValidationTraceDefense)).toBe(false);
    expect((await s.readiness()).reasons).toStrictEqual([
      `validation-trace-defense-late:${claim.caseUnit}:${deadline.toString()}`,
    ]);
  });

  it("does nothing and names nothing with no L1 follower view", async () => {
    const { s } = await openWithClaim();
    const sentBefore = s.env.sent.length;
    const played = await s.inNode(
      validationTraceDefenseTick(s.port).pipe(
        Effect.provide(IntentJournalWithoutFollower),
      ),
    );
    expect(played).toStrictEqual([]);
    expect(s.env.sent.length).toBe(sentBefore);
    const health = await s.health();
    expect(health.following).toBe(false);
    expect(health.states).toStrictEqual([]);
    expect(health.dueDefends).toStrictEqual([]);
    expect(await s.readiness()).toStrictEqual({ reasons: [], details: [] });
    expect(await s.inNode(shouldSkipForDueValidationTraceDefense)).toBe(false);
  });
});
