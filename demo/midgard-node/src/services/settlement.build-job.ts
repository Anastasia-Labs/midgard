import { randomUUID } from "node:crypto";

import type { DepthParameters } from "@al-ft/midgard-l1-follower";
import { SqlClient } from "@effect/sql";
import { CML, type LucidEvolution } from "@lucid-evolution/lucid";
import { Cause, Effect, Layer, Option, Schedule } from "effect";

import { payoutStatusProgram } from "../commands/reserve-inspection.js";
import {
  addReserveFundsToPayoutProgram,
  concludePayoutProgram,
  initializePayoutProgram,
} from "../commands/reserve-payout.add-reserve-funds-to-payout-program.js";
import { absorbConfirmedDepositToReserveProgram } from "../commands/reserve-payout.retry-after-retirement-protection.js";
import * as Journal from "../database/settlement.js";
import { ReservePayoutTransport } from "../transactions/reserve-payout.js";
import { TxSignError } from "../transactions/utils.await-required-output-visibility.js";
import {
  readWalletView,
  selectNodeWallet,
  signOverWalletView,
} from "../transactions/utils.wallet-view.js";
import { NodeConfig } from "./config.js";
import { Database } from "./database.js";
import {
  IntentJournal,
  IntentJournalLive,
  journaledIntent,
} from "./intent-journal.js";
import { FollowerLucidAndContracts } from "./l1-adapter.follower.js";
import { Lucid } from "./lucid.js";
import { ContractDeploymentIdentity } from "./midgard-contracts.make-midgard-contract-runtime.js";
import {
  reconcileAttempt,
  type SettlementHealth,
  settlementWaitUntil,
  settlementWalletAddress,
} from "./settlement.reconcile-attempt.js";
import { settledDepth } from "./settlement.settled-on-l1.js";
import {
  noOpenAttempt,
  settleAttempts,
  settlementDepthParameters,
  settlementLevelAtDepth,
} from "./settlement.status.js";
import {
  settlementCall,
  settlementCauseDetail,
  settlementCheck,
  settlementJobError,
} from "./settlement-call.js";
import {
  clearSettlementReconcileFailures,
  recordSettlementReconcileFailure,
  SETTLEMENT_JOB_BASE_BACKOFF_MS,
  type SettlementReconcileBackoff,
  settlementReconcileBackoff,
  settlementReconcileStuck,
  settlementReconcileWait,
  settlementRetryDelayMs,
} from "./settlement-retry.js";

const buildJob = (
  owner: Journal.SettlementOwner,
  job: Journal.SettlementJob,
  lucid: LucidEvolution,
  parameters: DepthParameters,
) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const journal = yield* IntentJournal;
    // The job's plan opens before its first L1 read.
    const plan = yield* journal.openPlan;
    let phase = job.phase;
    if (phase === "complete") return;
    // Another operator may have settled the event: the job completes once
    // that settlement is cd deep, as it does from its own attempts, and
    // waits, counting no failure, while it is shallower. A rollback that
    // undoes it leaves nothing settled, and the job goes on below. One more
    // than k deep, whose facts the follower has pruned, is final.
    const settled = yield* settledDepth(job.kind, job.event_id);
    if (settled !== null) {
      const done =
        settled === "pruned" ||
        settlementLevelAtDepth(settled, parameters) !== "open";
      yield* Journal.updateJob(
        owner,
        job,
        done ? "complete" : job.phase,
        done ? 0 : SETTLEMENT_JOB_BASE_BACKOFF_MS,
      );
      return;
    }
    if (job.kind === "withdrawal") {
      const payout = yield* payoutStatusProgram(job.event_id);
      if (payout.payoutOutRef !== null)
        phase = payout.phase === "funded" ? "conclude" : "fund";
      else phase = "initialize";
    }
    const selectedPhase = phase;
    const command =
      selectedPhase === "absorb"
        ? absorbConfirmedDepositToReserveProgram({ eventId: job.event_id })
        : selectedPhase === "initialize"
          ? initializePayoutProgram({ eventId: job.event_id })
          : selectedPhase === "fund"
            ? addReserveFundsToPayoutProgram({ eventId: job.event_id })
            : concludePayoutProgram({ eventId: job.event_id });
    yield* command.pipe(
      Effect.provideService(ReservePayoutTransport, {
        prepare: (tx, required) =>
          Effect.gen(function* () {
            // Signed over the settlement wallet's view, so a step that
            // spends the predicted change of a live own intent gets its
            // witness; the fee inputs are the body inputs that view holds.
            const witnessed = yield* signOverWalletView(lucid, tx);
            const signed = yield* settlementCall(
              "sign settlement transaction",
              () => witnessed.complete(),
            );
            const { utxos: walletUtxos } = yield* readWalletView(
              lucid,
              owner.walletAddress,
            );
            const signedCbor = signed.toCBOR();
            const signedTx = CML.Transaction.from_cbor_hex(signedCbor);
            const selectedInputs = new Set<string>();
            try {
              const body = signedTx.body();
              try {
                const bodyInputs = body.inputs();
                try {
                  for (let i = 0; i < bodyInputs.len(); i += 1) {
                    const input = bodyInputs.get(i);
                    const txId = input.transaction_id();
                    selectedInputs.add(`${txId.to_hex()}#${input.index()}`);
                    txId.free();
                    input.free();
                  }
                } finally {
                  bodyInputs.free();
                }
              } finally {
                body.free();
              }
            } finally {
              signedTx.free();
            }
            const attempt: Journal.SettlementAttempt = {
              hub_oracle_policy_id: owner.hubOraclePolicyId,
              kind: job.kind,
              event_id: job.event_id,
              phase: selectedPhase,
              tx_hash: signed.toHash(),
              signed_cbor: signedCbor,
              required_outputs: [...required],
              status: "pending",
              fee_inputs: walletUtxos
                .map((u) => `${u.txHash}#${u.outputIndex}`)
                .filter((out) => selectedInputs.has(out)),
            };
            // The exact bytes are journaled in one transaction with the
            // attempt checkpoint: this gate opens it and records the intent
            // inside it (`PreBroadcastGate`), so a refusal of either stops
            // the attempt and leaves neither. S6 sends the journaled bytes
            // from there.
            yield* journal.record(
              journaledIntent(
                "settlement",
                `settlement:${job.kind}:${job.event_id}:${selectedPhase}`,
                plan,
                Buffer.from(job.event_id, "hex"),
              ),
              attempt.signed_cbor,
              attempt.tx_hash,
              { kind: "record_only" },
              (journalInsert) =>
                sql
                  .withTransaction(
                    journalInsert.pipe(
                      Effect.zipRight(
                        Journal.saveAttempt(
                          owner,
                          attempt,
                          noOpenAttempt(owner, parameters),
                        ),
                      ),
                    ),
                  )
                  .pipe(Effect.provideService(SqlClient.SqlClient, sql)),
            );
            return attempt.tx_hash;
          }).pipe(
            Effect.provideService(SqlClient.SqlClient, sql),
            Effect.provideService(IntentJournal, journal),
            Effect.mapError(
              (cause) =>
                new TxSignError({
                  message:
                    "Settlement preparation or durable checkpoint failed",
                  txHash: tx.toHash(),
                  cause,
                }),
            ),
          ),
      }),
    );
  });

export const settlementTick = (
  owner: Journal.SettlementOwner,
  lucid: LucidEvolution,
  report: (health: SettlementHealth) => void,
  reconcileBackoff: SettlementReconcileBackoff = settlementReconcileBackoff(),
) => {
  return Effect.gen(function* () {
    yield* Journal.assertOwner(owner);
    const parameters = yield* settlementDepthParameters;
    // Every open attempt's outcome is derived from the intent journal at
    // the follower's cursor; the oldest one not yet confirmed blocks new
    // work until it lands cd deep or is proven expired.
    const blocker = yield* settleAttempts(owner, parameters);
    if (blocker !== undefined) {
      const { attempt } = blocker;
      const waitUntil = settlementReconcileWait(
        reconcileBackoff,
        attempt.tx_hash,
        Date.now(),
      );
      if (waitUntil !== undefined) {
        // A tick that only waits proves nothing about the worker run, so it
        // never counts toward clearing the supervisor's failure streak.
        report({
          tickCompleted: false,
          observedAt: Date.now(),
          state: "error",
          detail: `settlement reconcile retry at ${new Date(waitUntil).toISOString()}: ${reconcileBackoff.lastError ?? ""}`,
        });
        return;
      }
      const result = yield* Effect.exit(
        reconcileAttempt(owner, attempt, blocker.status, lucid).pipe(
          Effect.mapError((cause) =>
            settlementJobError(attempt, `${attempt.phase} reconcile`, cause),
          ),
        ),
      );
      if (result._tag === "Failure") {
        recordSettlementReconcileFailure(
          reconcileBackoff,
          Date.now(),
          settlementCauseDetail(result.cause).slice(0, 2000),
        );
        return yield* Effect.failCause(result.cause);
      }
      clearSettlementReconcileFailures(reconcileBackoff);
      report({
        observedAt: Date.now(),
        state: "waiting",
        detail: result.value,
      });
      return;
    }
    const job = yield* Journal.nextJob(owner);
    if (job !== undefined) {
      const result = yield* Effect.exit(
        buildJob(owner, job, lucid, parameters),
      );
      if (result._tag === "Failure") {
        // Name the job and phase in the stored error and the health report,
        // so an operator (and the devnet journey) can tell which event's
        // settlement is failing and what the failing call answered.
        const detail = settlementJobError(
          job,
          job.phase,
          settlementCauseDetail(result.cause),
        ).message.slice(0, 2000);
        const failure = Cause.failureOption(result.cause);
        const due = Option.isSome(failure)
          ? settlementWaitUntil(failure.value, Date.now())
          : undefined;
        if (due !== undefined) {
          yield* Journal.updateJob(owner, job, job.phase, due - Date.now());
          report({
            observedAt: Date.now(),
            state: "waiting",
            detail: `settlement eligibility wait until ${new Date(due).toISOString()}`,
          });
          return;
        }
        yield* Journal.updateJob(
          owner,
          job,
          job.phase,
          settlementRetryDelayMs(job.failures),
          detail,
        );
        return yield* Effect.fail(new Error(detail));
      }
    }
    const deferred =
      job === undefined ? yield* Journal.nextDeferredJob(owner) : undefined;
    report({
      observedAt: Date.now(),
      state: deferred?.last_error
        ? "error"
        : deferred === undefined
          ? "running"
          : "waiting",
      detail:
        deferred === undefined
          ? job === undefined
            ? "settlement queue drained"
            : "settlement progress checkpointed"
          : `settlement deferred until ${deferred.due_at}${deferred.last_error === null ? "" : `: ${deferred.last_error}`}`,
    });
  });
};

/** A restarted node holds a new token; its previous process's lease still
 * runs for up to a minute. Only that live lease is waited out, reported as
 * 'starting' so the node's supervisor does not mistake it for a worker that
 * stays up. Any other refusal (a changed settlement wallet, a database
 * error), or a lease that outlives the wait, fails the run with its cause. */
const acquireOwnership = (
  owner: Journal.SettlementOwner,
  report: (health: SettlementHealth) => void,
) =>
  Journal.renew(owner).pipe(
    Effect.catchAll((error) =>
      Effect.gen(function* () {
        const failure = (leaseHeld: boolean, cause: Error = error) => ({
          leaseHeld,
          error: cause,
        });
        const boundWallet =
          error instanceof Journal.SettlementOwnershipRefused
            ? yield* Journal.boundWalletAddress(owner.hubOraclePolicyId).pipe(
                Effect.mapError((cause) => failure(false, cause)),
              )
            : undefined;
        if (boundWallet !== owner.walletAddress)
          return yield* Effect.fail(failure(false));
        report({
          observedAt: Date.now(),
          state: "starting",
          detail: `waiting for the previous settlement ownership lease: ${error.message.split("\n", 1)[0]}`,
        });
        return yield* Effect.fail(failure(true));
      }),
    ),
    Effect.retry({
      schedule: Schedule.spaced("5 seconds").pipe(Schedule.upTo("70 seconds")),
      while: ({ leaseHeld }) => leaseHeld,
    }),
    Effect.mapError(({ error }) => error),
  );

/** One serial transaction stream; waits happen between ticks, never in a node
 * control-plane or ledger lease. Local UPLC evaluation runs in the worker. */
export const settlementProgram = (
  post: (health: SettlementHealth) => void,
  ownerToken: string = randomUUID(),
  reconcileBackoff: SettlementReconcileBackoff = settlementReconcileBackoff(),
) =>
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const journal = yield* IntentJournal;
    // Each report hands the node the refusal holds this worker's journal
    // could not write; the node's journal takes them over.
    const report = (health: SettlementHealth) => {
      const holds = journal.handOff();
      post(
        holds.length === 0 ? health : { ...health, intentRefusalHolds: holds },
      );
    };
    const identity = yield* ContractDeploymentIdentity;
    if (
      identity.kind !== "manifest" ||
      identity.hubOraclePolicyId === undefined
    )
      return yield* Effect.fail(
        new Error(
          "Automatic settlement requires a canonical deployment manifest",
        ),
      );
    const walletAddress = yield* settlementCheck(
      "settlement wallet address",
      () => settlementWalletAddress(config),
    );
    const baseLucid = yield* Lucid;
    selectNodeWallet(baseLucid.api, config.L1_SETTLEMENT_SEED_PHRASE!);
    // This client belongs exclusively to the worker; commands cannot switch it
    // back to the commitment wallet.
    const settlementLucid = new Lucid({
      ...baseLucid,
      switchToOperatorsMainWallet: Effect.void,
    });
    const owner: Journal.SettlementOwner = {
      hubOraclePolicyId: identity.hubOraclePolicyId,
      walletAddress,
      token: ownerToken,
    };
    yield* acquireOwnership(owner, report);
    // Every tick's report names a stuck blocking reconcile.
    const runReport = (health: SettlementHealth) => {
      const stuck = settlementReconcileStuck(reconcileBackoff);
      report(
        stuck === undefined ? health : { ...health, reconcileStuck: stuck },
      );
    };
    // A report from inside a tick means the tick ran to its end without
    // failing, unless it says otherwise; the supervisor clears a worker's
    // failure streak only on such reports.
    const tickReport = (health: SettlementHealth) =>
      runReport({ tickCompleted: true, ...health });
    const tick = settlementTick(
      owner,
      baseLucid.api,
      tickReport,
      reconcileBackoff,
    ).pipe(
      Effect.provideService(Lucid, settlementLucid),
      Effect.timeout("120 seconds"),
      Effect.catchAllCause((cause) =>
        Effect.sync(() => {
          runReport({
            observedAt: Date.now(),
            state: "error",
            detail: settlementCauseDetail(cause),
          });
        }),
      ),
    );
    yield* Effect.all(
      [
        Effect.repeat(tick, Schedule.spaced("5 seconds")),
        Effect.repeat(Journal.renew(owner), Schedule.spaced("10 seconds")),
      ],
      { concurrency: "unbounded" },
    );
  });

export const settlementWorkerLayer = Layer.mergeAll(
  FollowerLucidAndContracts,
  IntentJournalLive,
).pipe(
  Layer.provideMerge(Database.workerLayer),
  Layer.provideMerge(NodeConfig.layer),
);
