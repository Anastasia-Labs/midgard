import {
  findLedgerSignatureVerifierUnavailable,
  ledgerEd25519SignatureReady,
} from "@al-ft/midgard-core";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import * as LedgerUtils from "../src/database/utils/ledger.js";
import * as WithdrawalsDB from "../src/database/withdrawals.js";
import {
  applyCommitWorkerReadiness,
  COMMIT_WORKER_FAILED,
  COMMIT_WORKER_SOURCE,
} from "../src/fibers/block-commitment.worker-readiness.js";
import { ledgerEntryToInsertBatchOp } from "../src/mpf/ledger-delta.js";
import { computeLedgerMpfRootFromLedgerEntries } from "../src/mpf/ledger-hydration.js";
import { processMpfs } from "../src/mpf/process.process-mpfs.js";
import { Globals } from "../src/services/globals.globals.js";
import { activeLivenessReasons } from "../src/services/liveness-halt.js";
import { captureCommitWorkerFailure } from "../src/workers/commit-block-header.run-commit-block-header-worker-program.js";
import { insertWithdrawals } from "./helpers/event-rows.js";
import { ledgerOf } from "./helpers/ledger-of.js";
import { at, hex, order, run, U } from "./process-mpfs-withdrawal.fixture.js";
import { resetApplicationTables } from "./utils.js";

/**
 * This node's own block, built while its Ed25519 verifier faults on a due
 * withdrawal: the build fails, naming the verifier's fault, before any
 * withdrawal is classified or written. The worker reports the failure and
 * the parent raises `commit_worker_failed`, so the next commit tick retries
 * it (bounded: `commit-worker.local-fault-bound.test.ts`). Nothing is judged
 * and nothing is dropped; once the fault clears the same withdrawal is
 * classified and projected.
 */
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

// The native owner is replaced by the in-process trace builder over the same
// base ledger; the withdrawal classification stays real.
const base = vi.hoisted(() => ({
  entries: [] as { readonly key: Buffer; readonly value: Buffer }[],
}));
vi.mock("../src/mpf/transition-trace.js", async () => {
  const actual = await vi.importActual<
    typeof import("../src/mpf/transition-trace.js")
  >("../src/mpf/transition-trace.js");
  const { MidgardMpf: Mpf } = await vi.importActual<
    typeof import("../src/mpf/store.midgard-mpf.js")
  >("../src/mpf/store.midgard-mpf.js");
  return {
    ...actual,
    buildNativeTransitionTraceResult: ({
      nativeMpf,
      ...rest
    }: Parameters<typeof actual.buildNativeTransitionTraceResult>[0]) =>
      Effect.gen(function* () {
        const ledgerMpf = yield* Mpf.createScratchFromList(
          "own-withdrawal-fault-ledger",
          base.entries,
        );
        const result = yield* actual.buildTransitionTraceResult({
          ledgerMpf,
          ...rest,
        });
        nativeMpf.candidateRoot = result.finalUtxosRoot;
        nativeMpf.eventLog = Buffer.alloc(0);
        nativeMpf.eventLogDigest = "00".repeat(32);
        nativeMpf.eventRoots = [];
        return result;
      }),
  };
});

beforeAll(() => ledgerEd25519SignatureReady());

afterEach(() => {
  injected.fault = undefined;
});

const BASE = [U];

const rowsOf = Effect.gen(function* () {
  const sql = yield* SqlClient.SqlClient;
  return yield* sql`SELECT status, validity, settlement_event_info FROM withdrawal_utxos`;
});

/** Builds this node's block over `BASE` with the due withdrawal in it. */
const build = (baseRoot: string) =>
  Effect.gen(function* () {
    const produced = yield* Effect.either(
      processMpfs([], {
        txDeltas: { deltas: new Map(), material: new Map() },
        currentBlockStartTime: at(0),
        fixedBlockEndTime: at(10),
        baseLedger: yield* Effect.promise(() => ledgerOf(BASE)),
        nativeMpf: {
          handle: { baseRoot },
          ownerBinarySha256: "00".repeat(32),
        } as never,
      }),
    );
    return { produced, rows: yield* rowsOf };
  });

describe("this node's block under a verifier fault on a due withdrawal", () => {
  it("fails the build with the local fault, judges and drops nothing, then builds once it clears", async () => {
    base.entries = BASE.map(ledgerEntryToInsertBatchOp);
    const baseRoot = await Effect.runPromise(
      computeLedgerMpfRootFromLedgerEntries(BASE),
    );
    const withdrawal = await order(0x01);
    await run(
      Effect.zipRight(resetApplicationTables, insertWithdrawals([withdrawal])),
    );

    const fault = new Error("injected verifier fault during block building");
    injected.fault = fault;
    const faulted = await run(build(baseRoot));
    expect(faulted.produced._tag).toBe("Left");
    if (faulted.produced._tag !== "Left") return;
    const failure = faulted.produced.left;
    expect(failure._tag).toBe("DatabaseError");
    expect(failure.message).toBe(
      `Ed25519 verification is unavailable: ${fault.message}`,
    );
    // The typed fault is the cause, carrying the verifier's own error.
    const local = findLedgerSignatureVerifierUnavailable(failure.cause);
    expect(local).toBe(failure.cause);
    expect((local as { cause?: unknown } | undefined)?.cause).toBe(fault);
    // The worker reports it as a failed attempt on a local fault, which the
    // parent raises as `commit_worker_failed` and the next commit tick
    // retries, within a bound.
    const output = await Effect.runPromise(
      captureCommitWorkerFailure(Effect.fail(failure)),
    );
    expect(output).toMatchObject({
      type: "FailureOutput",
      localFault: "verifier_unavailable",
    });
    expect(output.type === "FailureOutput" && output.error).toContain(
      fault.message,
    );
    const reasons = await Effect.runPromise(
      Effect.gen(function* () {
        const globals = yield* Globals;
        yield* applyCommitWorkerReadiness(globals, output);
        return (yield* activeLivenessReasons(globals)).map(
          ({ source, reason }) => ({ source, reason }),
        );
      }).pipe(Effect.provide(Globals.Default)),
    );
    expect(reasons).toEqual([
      { source: COMMIT_WORKER_SOURCE, reason: COMMIT_WORKER_FAILED },
    ]);
    // No verdict and no drop: the order is still due, unclassified.
    expect(faulted.rows).toEqual([
      {
        status: WithdrawalsDB.Status.Awaiting,
        validity: null,
        settlement_event_info: null,
      },
    ]);

    injected.fault = undefined;
    const retried = await run(build(baseRoot));
    expect(retried.produced._tag).toBe("Right");
    if (retried.produced._tag !== "Right") return;
    expect(
      retried.produced.right.includedWithdrawalEntries.map((row) => [
        hex(row[WithdrawalsDB.Columns.ID]),
        row[WithdrawalsDB.Columns.VALIDITY],
      ]),
    ).toEqual([
      [hex(withdrawal[WithdrawalsDB.Columns.ID]), "WithdrawalIsValid"],
    ]);
    expect(retried.rows.map((row) => [row.validity, row.status])).toEqual([
      ["WithdrawalIsValid", WithdrawalsDB.Status.Projected],
    ]);
    expect(retried.produced.right.ledgerDelta.spent.map(hex)).toEqual([
      hex(U[LedgerUtils.Columns.OUTREF]),
    ]);
  }, 120_000);
});
