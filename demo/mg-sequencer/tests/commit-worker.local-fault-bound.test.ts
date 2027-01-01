import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { LOCAL_FAULT_RUN_LIMIT } from "@al-ft/midgard-fault-proofs/local-fault-bound";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import {
  COMMIT_WORKER_FAILED,
  COMMIT_WORKER_SOURCE,
} from "../src/fibers/block-commitment.worker-readiness.js";
import type { WorkerOutput } from "../src/workers/utils/commit-block-header.js";
import {
  attempt,
  attempts,
  exhausted,
  freshProcess,
  NOT_LOCAL,
  order,
  reasons,
  servingExit,
  SUBMITTED,
  take,
  U,
  unreadableRow,
} from "./commit-worker.withdrawal-attempt.fixture.js";

/**
 * This node's commit attempts while its Ed25519 verifier faults on a due
 * withdrawal. Each attempt classifies the withdrawal as the block build does,
 * fails at the worker's boundary and reaches the parent as its output. A
 * fault is retried; `LOCAL_FAULT_RUN_LIMIT` attempts failing on it without a
 * successful commit between them exit the node non-zero, and a restarted node
 * meets the same bound again. Only a successful commit resets the count: waits
 * and failures that are not local faults leave it, and are never counted. A
 * withdrawal row this node cannot classify is a local fault in the same bound
 * (`commit-worker.unclassifiable-withdrawal.test.ts`).
 */
/** The reason the node exits under, from source `commit_worker`. */
const EXIT_REASON = "commit_worker_verifier_unavailable";

const injected = vi.hoisted(() => ({ fault: undefined as Error | undefined }));

vi.mock(
  "../../midgard-core/node_modules/sodium-native",
  async (importOriginal) => {
    const actual = (await importOriginal<{ default: object }>()).default;
    return {
      default: new Proxy(actual, {
        get: (target, key, receiver) =>
          key === "crypto_sign_verify_detached" && injected.fault !== undefined
            ? () => {
                throw injected.fault;
              }
            : (Reflect.get(target, key, receiver) as unknown),
      }),
    };
  },
);

beforeAll(() => ledgerEd25519SignatureReady());

afterEach(() => {
  injected.fault = undefined;
});

/** Outputs that wait or do nothing: none proves a commit went through. */
const WAITS: readonly WorkerOutput[] = [
  {
    type: "AwaitingCommitBaseOutput",
    baseHeaderHash: "44".repeat(28),
    detail: "foreign tail not applied yet",
  },
  { type: "NothingToCommitOutput" },
  {
    type: "AwaitingNextCommitWindowOutput",
    heldHeaderHash: "55".repeat(28),
    detail: "abandoned signed journal holds the header",
  },
  {
    type: "SkippedSubmissionOutput",
  },
  {
    type: "RegisteredDueWorkOutput",
    dueWork: {
      kind: "commit_scheduler_refresh",
      key: "commit",
      callerLabel: "commit",
      reason: "waiting for a slot",
      observedSlot: 0,
      dueSlot: 1,
      dueAtMs: 0,
      waitMs: 0,
      slotSource: "test",
      dependencyKey: "commit",
      invalidationKey: "commit",
    },
  },
];

describe("commit attempts under a verifier fault", () => {
  it("retries a fault below the bound, and a successful commit resets the count", async () => {
    const entry = await order();
    injected.fault = new Error("injected verifier fault");
    const globals = await freshProcess();
    const outputs = await attempts(globals, entry, LOCAL_FAULT_RUN_LIMIT - 1);
    expect(outputs.every((output) => output?.type === "FailureOutput")).toBe(
      true,
    );
    expect(await exhausted(globals)).toBe(false);
    expect(await reasons(globals)).toEqual([
      { source: COMMIT_WORKER_SOURCE, reason: COMMIT_WORKER_FAILED },
    ]);

    injected.fault = undefined;
    const cleared = await attempt(globals, entry, U, SUBMITTED);
    expect(cleared.output).toEqual(SUBMITTED);
    expect(cleared.validities).toEqual(["WithdrawalIsValid"]);
    expect(await reasons(globals)).toEqual([]);
    // The next fault starts a new run.
    injected.fault = new Error("injected verifier fault, again");
    await attempts(globals, entry, LOCAL_FAULT_RUN_LIMIT - 1);
    expect(await exhausted(globals)).toBe(false);
    await attempt(globals, entry);
    expect(await exhausted(globals)).toBe(true);
  }, 60_000);

  it("exits at the bound when the fault is interleaved with waits", async () => {
    injected.fault = new Error("injected verifier fault");
    const globals = await freshProcess();
    const entry = await order();
    for (let index = 0; index < LOCAL_FAULT_RUN_LIMIT - 1; index += 1) {
      take(globals, WAITS[index % WAITS.length]!);
      expect((await attempt(globals, entry)).output).toMatchObject({
        type: "FailureOutput",
        localFault: "verifier_unavailable",
      });
    }
    // Every wait was taken at least once, and none reset the count.
    for (const wait of WAITS) take(globals, wait);
    expect(await exhausted(globals)).toBe(false);
    await attempt(globals, entry);
    expect(await exhausted(globals)).toBe(true);
  }, 60_000);

  it("exits at the bound when the fault is interleaved with failures that are not local faults", async () => {
    injected.fault = new Error("injected verifier fault");
    const globals = await freshProcess();
    const entry = await order();
    for (let index = 0; index < LOCAL_FAULT_RUN_LIMIT - 1; index += 1) {
      expect(take(globals, NOT_LOCAL)).toEqual(NOT_LOCAL);
      await attempt(globals, entry);
    }
    take(globals, NOT_LOCAL);
    expect(await exhausted(globals)).toBe(false);
    await attempt(globals, entry);
    expect(await exhausted(globals)).toBe(true);
  }, 60_000);

  it("counts the fault and a withdrawal row this node cannot classify in one bound", async () => {
    injected.fault = new Error("injected verifier fault");
    const globals = await freshProcess();
    const entry = await order();
    // Event info that is not Data fails the attempt before any signature.
    const other = await unreadableRow();
    for (let index = 0; index < LOCAL_FAULT_RUN_LIMIT / 2; index += 1) {
      expect((await attempt(globals, other)).output).toMatchObject({
        type: "FailureOutput",
        localFault: "withdrawal_unclassifiable",
      });
      if (index < LOCAL_FAULT_RUN_LIMIT / 2 - 1)
        expect((await attempt(globals, entry)).output).toMatchObject({
          type: "FailureOutput",
          localFault: "verifier_unavailable",
        });
    }
    expect(await exhausted(globals)).toBe(false);
    await attempt(globals, entry);
    expect(await exhausted(globals)).toBe(true);
  }, 60_000);

  it("exits non-zero once the fault persists for the bound, and a fresh process meets it again", async () => {
    injected.fault = new Error("injected persistent verifier fault");
    const entry = await order();
    for (const label of ["first process", "restarted process"]) {
      const globals = await freshProcess();
      await attempts(globals, entry, LOCAL_FAULT_RUN_LIMIT - 1);
      expect(await exhausted(globals), label).toBe(false);
      await attempt(globals, entry);
      expect(await exhausted(globals), label).toBe(true);

      const { spent, messages } = await servingExit(globals);
      expect(spent, label).toMatchObject({
        source: COMMIT_WORKER_SOURCE,
        reason: EXIT_REASON,
      });
      expect(messages, label).toEqual([
        `node_transient_budget_exhausted stage=serving source=${COMMIT_WORKER_SOURCE} reason=${EXIT_REASON}; a transient failure outlived its bound; the node exits non-zero`,
      ]);
    }
  }, 60_000);

  it("leaves a failure that is not a local fault as it was: retried, never counted", async () => {
    injected.fault = new Error("injected verifier fault");
    const globals = await freshProcess();
    for (let index = 0; index < 2 * LOCAL_FAULT_RUN_LIMIT; index += 1)
      expect(take(globals, NOT_LOCAL)).toEqual(NOT_LOCAL);
    expect(await exhausted(globals)).toBe(false);
    expect(await reasons(globals)).toEqual([
      { source: COMMIT_WORKER_SOURCE, reason: COMMIT_WORKER_FAILED },
    ]);
  }, 60_000);
});
