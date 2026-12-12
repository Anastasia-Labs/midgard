import { randomUUID } from "node:crypto";
import { inspect } from "node:util";

import { SqlClient } from "@effect/sql";
import { Effect, Ref } from "effect";
import { expect, it, vi } from "vitest";

import * as Pending from "../src/database/pendingBlockFinalizations.js";
import * as Leases from "../src/database/stateQueueMutationLeases.js";
import { classifyCommitWorkerOutputAgainstLeaseJournal } from "../src/fibers/commit-worker-failure-classification.js";
import { Database } from "../src/services/database.js";
import {
  FollowerWrite,
  runAtFollowerView,
} from "../src/services/follower-write-gate.js";
import { Globals } from "../src/services/globals.globals.js";
import { IntentJournal } from "../src/services/intent-journal.js";
import { MempoolLedgerCache } from "../src/services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { captureCommitWorkerFailure } from "../src/workers/commit-block-header.run-commit-block-header-worker-program.js";
import type { WorkerOutput } from "../src/workers/utils/commit-block-header.js";
import {
  canonicalSlotConfigForLucid,
  commitWorkerProgram,
  ContractDeploymentIdentity,
  getStateQueueDatumEndTime,
  SDK,
  serializeStateQueueUTxO,
} from "./deposit-flow-emulator-shared.js";
import {
  landAndMergeLostCommit,
  prepareCommitResponseLoss,
} from "./helpers/commit-response-loss.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";

/** The real worker, follower-change driver, parent failure classifier and SQL
 * mutation lease, in process; provider acceptance and response loss are real
 * emulator actions (no worker IPC, listen, merge contention or restart). */
it("fails the parent operation lease after accepted response loss while a later lease preserves the signed intent, then applies it at landing", async () => {
  const h = await openProductionLifecycle();
  const { fixture, lucidService, globals, production } = h;
  const lucid = fixture.operatorLucid;
  const observingSubmit = fixture.emulator.submitTx;
  const attempts: { token: string; output?: WorkerOutput }[] = [];
  const runParentComposedAttempt = async (latestBlock: SDK.StateQueueUTxO) => {
    const availableConfirmedBlock = await Effect.runPromise(
      serializeStateQueueUTxO(latestBlock),
    );
    const currentBlockStartTimeMs = await getStateQueueDatumEndTime(
      latestBlock.datum,
    );
    return Effect.runPromise(
      Leases.tryWithLease(
        "history-parent-lease-fixture",
        (stateQueueLeaseToken) => {
          const attempt: (typeof attempts)[number] = {
            token: stateQueueLeaseToken,
          };
          attempts.push(attempt);
          return runAtFollowerView(
            Effect.gen(function* () {
              const permit = yield* FollowerWrite;
              const native = yield* Ref.get(globals.NATIVE_MPF_OWNER);
              if (native === undefined)
                return yield* Effect.die("Missing native owner");
              const port = native.createWorkerPort();
              const output = yield* commitWorkerProgram(
                fixture.contracts,
                lucidService,
                {
                  data: {
                    availableConfirmedBlock,
                    currentBlockStartTimeMs,
                    forcedValidationSlotConfig: canonicalSlotConfigForLucid(
                      lucidService.api,
                    ),
                    ledgerStoreLeaseOwner: `commit:${randomUUID()}`,
                    mempoolTxsCountSoFar: 0,
                    sizeOfProcessedTxsSoFar: 0,
                    stateQueueLeaseToken,
                  },
                  history: permit,
                  nativeMpf: {
                    port,
                    durableRoot: (yield* Effect.promise(() =>
                      native.diagnostics(),
                    )).durableRoot,
                    ownerBinarySha256:
                      production.nodeConfig.MPF_NATIVE_OWNER_BINARY_SHA256,
                  },
                },
                undefined,
                production.nodeConfig,
              ).pipe(
                Effect.provideService(MempoolLedgerCache, production.cache),
                Effect.ensuring(Effect.sync(() => port.close())),
                captureCommitWorkerFailure,
              );
              attempt.output = output;
              // The real parent classifies before publishing a promotion or globals.
              // These two attempts must fail before any successful output publication.
              return yield* classifyCommitWorkerOutputAgainstLeaseJournal(
                globals,
                output,
                stateQueueLeaseToken,
              );
            }),
          ).pipe(Effect.provideService(Globals, globals));
        },
      ).pipe(
        Effect.either,
        Effect.provideService(
          ContractDeploymentIdentity,
          ContractDeploymentIdentity.make(
            fixture.runtimeOverrides!.deploymentIdentity,
          ),
        ),
        Effect.provide(Database.layer),
        Effect.provideService(IntentJournal, production.journal),
      ),
    );
  };
  const readLease = (token: string) =>
    Effect.runPromise(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const rows =
          yield* sql<Leases.Entry>`SELECT * FROM state_queue_mutation_leases WHERE token = ${token}`;
        expect(rows).toHaveLength(1);
        return rows[0]!;
      }).pipe(Effect.provide(Database.layer)),
    );
  // Compare all journal rows, including child payloads, rather than only status.
  const readJournalSnapshot = () =>
    Effect.runPromise(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const tables = yield* sql<{
          tablename: string;
        }>`SELECT tablename FROM pg_tables WHERE schemaname = current_schema() AND (tablename = 'pending_block_finalizations' OR tablename LIKE 'pending_block_finalization_%') ORDER BY tablename`;
        expect(tables.length).toBeGreaterThan(1);
        const snapshot: Record<string, readonly unknown[]> = {};
        for (const { tablename } of tables) {
          snapshot[tablename] =
            yield* sql`SELECT to_jsonb(t) AS row FROM ${sql(tablename)} t ORDER BY to_jsonb(t)::text`;
        }
        return snapshot;
      }).pipe(Effect.provide(Database.layer)),
    );

  try {
    const loss = await prepareCommitResponseLoss(h);
    const { latestBefore } = loss;
    const receiptsBefore = h.receipts.length;
    // The node's journal records the commit's signed bytes before they
    // reach the provider, over the wallet view the node signs with.
    const firstAttempt = await runParentComposedAttempt(latestBefore);
    expect(firstAttempt._tag).toBe("Left");
    if (firstAttempt._tag !== "Left")
      throw new Error("Parent must reject retained-intent worker failure");
    expect(inspect(firstAttempt.left, { depth: 10 })).toContain(
      "Commitment worker failed after durable mutation preparation may have started",
    );
    expect(attempts).toHaveLength(1);
    const firstLease = await readLease(attempts[0]!.token);
    expect(firstLease[Leases.Columns.STATUS]).toBe(Leases.Status.Failed);
    expect(firstLease[Leases.Columns.RELEASED_AT]).not.toBeNull();
    expect(firstLease[Leases.Columns.LAST_ERROR]).toContain(
      "durable mutation preparation",
    );
    const output = attempts[0]!.output;
    if (output === undefined)
      throw new Error("Worker did not return typed failure");
    const commit = await loss.expectUnlanded(output, receiptsBefore);
    const { pending, accepted } = commit;
    expect(pending.row[Pending.Columns.STATE_QUEUE_LEASE_TOKEN]).toBe(
      attempts[0]!.token,
    );
    const retainedJournal = await readJournalSnapshot();
    const secondAttempt = await runParentComposedAttempt(latestBefore);
    expect(attempts).toHaveLength(2);
    expect(attempts[1]!.token).not.toBe(attempts[0]!.token);
    expect(secondAttempt._tag).toBe("Right");
    if (secondAttempt._tag !== "Right" || secondAttempt.right._tag !== "Ran") {
      throw new Error(
        "A later operation must acquire the lease and run the real worker",
      );
    }
    expect(secondAttempt.right.value.type).toBe("FailureOutput");
    if (secondAttempt.right.value.type !== "FailureOutput")
      throw new Error("Replacement attempt must refuse durable preparation");
    // The lost response's retained signed intent is reconciled before the
    // candidate build's first queue read and stops any preparation.
    expect(secondAttempt.right.value.error).toContain(
      Pending.LIVE_JOURNAL_REFUSAL,
    );
    expect(attempts[1]!.output?.type).toBe("FailureOutput");
    expect(loss.calls).toBe(1);
    const afterSecondJournal = await readJournalSnapshot();
    expect(afterSecondJournal).toEqual(retainedJournal);
    const secondLease = await readLease(attempts[1]!.token);
    expect(secondLease[Leases.Columns.STATUS]).toBe(Leases.Status.Released);
    expect(secondLease[Leases.Columns.RELEASED_AT]).not.toBeNull();
    expect((await lucid.transactionStatus(accepted.txHash)).status).toBe(
      "pending",
    );
    expect(h.receipts).toHaveLength(receiptsBefore);
    loss.restore();
    await landAndMergeLostCommit(h, commit);
    expect(loss.calls).toBe(1);
  } finally {
    fixture.emulator.submitTx = observingSubmit;
    try {
      await h.close();
    } finally {
      vi.useRealTimers();
    }
  }
});
