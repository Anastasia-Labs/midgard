import { mkdir } from "node:fs/promises";
import { join } from "node:path";

import { Effect, Runtime } from "effect";
import type { Database } from "mg-sequencer/services/database";

import { createE2ERunSummary } from "../e2e/summary.parse-e2-erun-summary.js";
import {
  updateE2ERunSummary,
  writeSummaryJsonAtomic,
  writeSummaryMarkdownAtomic,
} from "../e2e/summary.render-summary-markdown.js";
import {
  collectorStep,
  fetchJson,
  type FinalizeSummaryOptions,
  type FinalizeSummaryResult,
  hasEmptyHeaders,
  isReady,
  loadStressSummary,
} from "./e2e-finalize-summary.collector-step.js";
import { collectDbCounts } from "./e2e-finalize-summary.db-counts.js";
import {
  readStackAttempts,
  stackAttemptQualityGate,
  stackFreshDeploymentGate,
} from "./e2e-finalize-summary.stack-attempts.js";
import {
  collectStackDatabase,
  stackDatabaseGates,
  stackSettlementTargets,
  withdrawalOnL1,
} from "./e2e-finalize-summary.stack-database.js";
import { readStackRun } from "./e2e-finalize-summary.stack-run.js";
import { stressEvidenceFromSummary } from "./e2e-finalize-summary.stress-evidence-from-summary.js";
import { timestampForPath } from "./e2e-stress-l2-throughput/runtime.js";

export const finalizeE2ESummaryProgram = (
  options: FinalizeSummaryOptions,
): Effect.Effect<FinalizeSummaryResult, never, Database> =>
  Effect.gen(function* () {
    const startedAt = new Date().toISOString();
    const mode = options.mode ?? "unknown";
    const { expectation } = options.stackRun;
    const runPromise = Runtime.runPromise(yield* Effect.runtime<Database>());
    const stackRun = yield* Effect.promise(() =>
      readStackRun(expectation, (eventId) =>
        runPromise(
          withdrawalOnL1(
            options.stackRun.depositPolicyId,
            options.stackRun.withdrawalPolicyId,
            eventId,
          ),
        ),
      ),
    );
    const stackAttempts =
      mode === "fresh"
        ? yield* Effect.promise(() =>
            readStackAttempts(expectation.runDirectory),
          )
        : undefined;
    const stackDatabase = yield* collectStackDatabase(
      options.stackRun.depositPolicyId,
      options.stackRun.withdrawalPolicyId,
      stackSettlementTargets(stackRun.journal, expectation.cycles),
    );
    const runId = stackRun.journal?.runId ?? `e2e-run-${timestampForPath()}`;
    const outDir = options.outDir ?? join("logs", runId);
    const rawLogPath = join(outDir, "collector.log");
    yield* Effect.promise(() => mkdir(outDir, { recursive: true }));

    const nodeUrl = options.stackRun.endpoint.replace(/\/+$/, "");
    const adminHeaders: Readonly<Record<string, string>> =
      options.adminApiKey === undefined || options.adminApiKey.length === 0
        ? {}
        : { "x-midgard-admin-key": options.adminApiKey };
    const stressSummaryPath = options.stressSummaryPath;

    const [readyz, stateQueue, counts, stressSummary] = yield* Effect.all(
      [
        Effect.promise(() => fetchJson(`${nodeUrl}/readyz`)),
        Effect.promise(() => fetchJson(`${nodeUrl}/stateQueue`, adminHeaders)),
        collectDbCounts(),
        stressSummaryPath === undefined
          ? Effect.succeed(undefined)
          : Effect.promise(() => loadStressSummary(stressSummaryPath)),
      ],
      { concurrency: "unbounded" },
    );
    const finishedAt = new Date().toISOString();

    const pendingUnfinished =
      counts.get("pending_finalizations_unfinished") ?? 0n;
    const volatileResidue =
      (counts.get("mempool") ?? 0n) + (counts.get("processed_mempool") ?? 0n);
    const finalized = counts.get("pending_finalizations_finalized") ?? 0n;
    const txBearingHeaders =
      counts.get("pending_finalization_tx_headers") ?? 0n;
    const finalizedTxBearingHeaders =
      counts.get("pending_finalizations_finalized_tx_headers") ?? 0n;
    const consumedDeposits = counts.get("deposits_consumed") ?? 0n;
    const acceptedL2Txs = counts.get("accepted_l2_txs") ?? 0n;
    const committedL2Txs = counts.get("committed_l2_txs") ?? 0n;
    const confirmedLedgerRows = counts.get("confirmed_ledger") ?? 0n;
    const finalizedDaManifests = counts.get("finalized_da_manifests") ?? 0n;
    const stressEvidence = stressEvidenceFromSummary({
      ...(stressSummary === undefined ? {} : { stressSummary }),
      ...(stressSummaryPath === undefined ? {} : { stressSummaryPath }),
    });
    const transactions = [...stressEvidence.transactions];
    // Each journey cycle consumes one deposit and admits one L2 transfer; a
    // withdrawal is an L1 order, not an L2 admission.
    const journeyCycles = BigInt(expectation.cycles);
    const expectedL2Count =
      stressSummary === undefined
        ? journeyCycles
        : journeyCycles + BigInt(stressEvidence.acceptedStressCount);
    // Stack attempts stay out of `steps`: their commands are reconciled by the
    // stack journal, not by transaction evidence the summary would derive.
    const allSteps = [
      collectorStep({
        startedAt,
        finishedAt,
        rawLogPath,
      }),
    ];

    const base = createE2ERunSummary({
      runId,
      mode,
      now: new Date(startedAt),
    });
    const summary = updateE2ERunSummary(
      base,
      {
        steps: allSteps,
        transactions,
        http: [
          {
            label: "readyz",
            method: "GET",
            url: `${nodeUrl}/readyz`,
            statusCode: readyz.statusCode,
            semanticStatus:
              readyz.statusCode === 200 && isReady(readyz.body)
                ? "satisfied"
                : "failed",
            source: "e2e-finalize-summary",
          },
          {
            label: "stateQueue",
            method: "GET",
            url: `${nodeUrl}/stateQueue`,
            statusCode: stateQueue.statusCode,
            semanticStatus:
              stateQueue.statusCode === 200 && hasEmptyHeaders(stateQueue.body)
                ? "satisfied"
                : "failed",
            source: "e2e-finalize-summary",
          },
        ],
        db: [
          ...stackRun.db,
          ...(stackAttempts === undefined
            ? []
            : [stackFreshDeploymentGate(stackAttempts)]),
          ...stackDatabaseGates({
            journal: stackRun.journal,
            cycles: expectation.cycles,
            hubOraclePolicyId: expectation.hubOraclePolicyId,
            observation: stackDatabase,
          }),
          {
            label: "finalization_residue",
            status:
              pendingUnfinished === 0n && volatileResidue === 0n
                ? "satisfied"
                : "failed",
            source: "postgres",
            details: Object.fromEntries(
              [
                "pending_finalizations_unfinished",
                "mempool",
                "processed_mempool",
              ].map((label) => [label, (counts.get(label) ?? 0n).toString()]),
            ),
          },
          {
            label: "deposits_consumed",
            status: consumedDeposits === journeyCycles ? "satisfied" : "failed",
            source: "postgres",
            details: {
              consumed: consumedDeposits.toString(),
              expected: journeyCycles.toString(),
            },
          },
          {
            label: "finalized_headers",
            status:
              finalizedTxBearingHeaders >= txBearingHeaders
                ? "satisfied"
                : "failed",
            source: "postgres",
            details: {
              finalized: finalized.toString(),
              finalizedTxBearing: finalizedTxBearingHeaders.toString(),
              expectedTxBearingMinimum: txBearingHeaders.toString(),
            },
          },
          {
            label: "accepted_l2_txs",
            status:
              (stressSummary === undefined
                ? acceptedL2Txs === expectedL2Count
                : acceptedL2Txs >= expectedL2Count) &&
              committedL2Txs >= expectedL2Count
                ? "satisfied"
                : "failed",
            source: "postgres",
            details:
              stressSummary === undefined
                ? {
                    accepted: acceptedL2Txs.toString(),
                    expectedAccepted: expectedL2Count.toString(),
                    committed: committedL2Txs.toString(),
                    expectedCommittedMinimum: expectedL2Count.toString(),
                  }
                : {
                    accepted: acceptedL2Txs.toString(),
                    expectedAcceptedMinimum: expectedL2Count.toString(),
                    committed: committedL2Txs.toString(),
                    expectedCommittedMinimum: expectedL2Count.toString(),
                  },
          },
          {
            label: "confirmed_ledger",
            status:
              confirmedLedgerRows > 0n &&
              finalizedDaManifests === finalized &&
              consumedDeposits === journeyCycles
                ? "satisfied"
                : "failed",
            source: "postgres",
            details: {
              confirmedLedger: confirmedLedgerRows.toString(),
              finalizedDaManifests: finalizedDaManifests.toString(),
              expectedFinalizedDaManifests: finalized.toString(),
              consumedDeposits: consumedDeposits.toString(),
            },
          },
          ...stressEvidence.db,
        ],
        cleanRunGates: [
          ...(stackAttempts === undefined
            ? []
            : [stackAttemptQualityGate(stackAttempts)]),
          ...stressEvidence.cleanRunGates,
        ],
        rawEvidence: [
          {
            label: "stack-journal",
            path: join(expectation.runDirectory, "stack-journal.json"),
          },
          {
            label: "stack-journey-summary",
            path: join(expectation.runDirectory, "journey-summary.json"),
          },
          ...(options.nodeLogPath === undefined
            ? []
            : [{ label: "node-log", path: options.nodeLogPath }]),
          ...stressEvidence.rawEvidence,
        ],
        notes: [
          "Generated by e2e-finalize-summary from the e2e-stack run records, live endpoints and database counts.",
          ...stressEvidence.notes,
        ],
      },
      new Date(finishedAt),
    );

    const summaryJsonPath = join(outDir, "summary.json");
    const summaryMarkdownPath = join(outDir, "summary.md");
    yield* Effect.promise(() =>
      writeSummaryJsonAtomic(summaryJsonPath, summary),
    );
    yield* Effect.promise(() =>
      writeSummaryMarkdownAtomic(summaryMarkdownPath, summary),
    );
    return {
      summaryJsonPath,
      summaryMarkdownPath,
      verdict: summary.verdict,
      functionalVerdict: summary.functionalVerdict,
      cleanRunVerdict: summary.cleanRunVerdict,
      nextSafeAction: summary.nextSafeAction,
    };
  });
