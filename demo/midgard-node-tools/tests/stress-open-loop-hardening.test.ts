import { readFile, writeFile } from "node:fs/promises";

import { createTrackedTempDirFactory } from "@al-ft/midgard-test-support/temp-files";
import { describe, expect, it } from "vitest";

import { compactSummaryForStdout } from "../src/commands/e2e-stress-l2-throughput/artifact-files.js";
import { parseE2EL2StressConfig } from "../src/commands/e2e-stress-l2-throughput/config.parse-e2-el2-stress-config.js";
import { openLoopRouteEngineEnv } from "../src/commands/e2e-stress-l2-throughput/engine.js";
import { hasConfirmedReconciliationFailure } from "../src/commands/e2e-stress-l2-throughput/reconciliation.js";
import { runE2EL2StressThroughput } from "../src/commands/e2e-stress-l2-throughput/run.js";
import { parseE2EL2StressSummary } from "../src/commands/e2e-stress-l2-throughput/summary-artifact.parse-e2-el2-stress-summary.js";
import {
  makeOpenLoopCorpusRow as corpusRow,
  makeTestClock as makeClock,
  writeOpenLoopCorpus as writeCorpus,
} from "./support/open-loop-test-fixtures.js";

const makeTempDir = createTrackedTempDirFactory("midgard-stress-hardening-");
const makeRecord = (
  txHash: string,
  atMs: number,
  overrides: Record<string, unknown> = {},
) => ({
  txHash,
  scheduledAtMs: atMs,
  submittedAtMs: atMs,
  scheduleSlipMs: 0,
  latencyMs: 2,
  statusCode: 202,
  responseTxId: txHash,
  error: null,
  ...overrides,
});
const writeRecords = async (
  paths: {
    readonly submitRecordsNdjson: string;
    readonly engineEventsNdjson: string;
    readonly engineReportJson: string;
    readonly noopCalibrationJson: string;
  },
  records: readonly Record<string, unknown>[],
  report: Record<string, unknown>,
) => {
  await writeFile(
    paths.submitRecordsNdjson,
    `${records.map((r) => JSON.stringify(r)).join("\n")}\n`,
    "utf8",
  );
  await writeFile(paths.engineEventsNdjson, "", "utf8");
  await writeFile(paths.engineReportJson, JSON.stringify(report), "utf8");
  await writeFile(paths.noopCalibrationJson, "{}\n", "utf8");
};

describe("open-loop stress hardening invariants", () => {
  it("handles fractional latencies, engine calibration schema, warmup stage ordering, and submit latency percentiles", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock(10);
    const rows = [corpusRow(1), corpusRow(2)];
    const corpusPath = await writeCorpus(outDir, rows);
    const config = parseE2EL2StressConfig({
      route: "mg-node",
      endpoint: "http://127.0.0.1:3001",
      loadModel: "open-loop-upper-bound",
      corpusPath,
      corpusSliceId: "slice-a",
      targetRateTps: "50",
      openLoopDurationMs: "1000",
      openLoopMaxInFlight: "16",
      outDir,
    });
    expect(openLoopRouteEngineEnv(config).STRESS_SUBMIT_SOCKET_PATH).toBe("");

    let submittedAtValues: number[] = [];
    const result = await runE2EL2StressThroughput(config, {
      submitTransfer: async () => {
        throw new Error("unused");
      },
      runCanonicalEngine: async ({ paths }) => {
        submittedAtValues = rows.map(() => clock.now().getTime());
        await writeRecords(
          paths,
          rows.map((row, index) => ({
            txHash: row.txHash,
            scheduledAtMs: submittedAtValues[index]! + 0.25,
            submittedAtMs: submittedAtValues[index]!,
            scheduleSlipMs: 0.5,
            latencyMs: index === 0 ? 2.75 : 14.5,
            statusCode: 202,
            responseTxId: row.txHash,
            error: null,
          })),
          {
            calibration: {
              noOp: {
                endpoint: "http://127.0.0.1:3999/noop",
                warmupRequestCount: 16,
                warmupFailures: 0,
                offeredCount: 100,
                submittedCount: 100,
                failedCount: 0,
                targetRateTps: 100,
                maxInFlight: 16,
                maxObservedInFlight: 4,
                scheduledStarts: 100,
                missedStarts: 0,
                startedAtIso: "2026-01-01T00:00:00.000Z",
                finishedAtIso: "2026-01-01T00:00:01.000Z",
                durationMs: 1000,
                schedulingDurationMs: 995,
                achievedRateTps: 100,
                submittedOfferedRatio: 1,
                scheduleSlipMs: { p50: 0.1, p95: 0.2, p99: 0.3, max: 0.5 },
                minRequiredRateTps: 99,
                p95ScheduleSlipLimitMs: 100,
                p99ScheduleSlipLimitMs: 250,
                passed: true,
                cpuUserMicros: 100,
                cpuSystemMicros: 50,
                eventLoopUtilization: 0.05,
                effectiveClientCapacity: {
                  observedMaxInFlight: 4,
                  workloadFloor: 2,
                  submitConcurrency: 16,
                  httpConnections: 16,
                },
                notes: [],
              },
            },
            stages: [
              { name: "warmup", inFlightHighWater: 1 },
              {
                name: "measured-open",
                inFlightHighWater: 11,
                scheduledStarts: 2,
                missedStarts: 0,
                missedStartRatio: 0,
                drain: { completed: true },
                evaluation: { passed: true, reasons: [] },
              },
            ],
          },
        );
        return { exitCode: 0, signal: null };
      },
      collectStageMetricSources: async ({ txHashes }) => ({
        l2Acceptances: txHashes.map((txHash, index) => ({
          txHash,
          acceptedAt: new Date(submittedAtValues[index]! + 5).toISOString(),
        })),
        l2Rejections: [],
        l1Commits: txHashes.map((txHash, index) => ({
          txHash,
          headerHash: "aa".repeat(28),
          status: "applied",
          createdAt: new Date(submittedAtValues[index]! + 6).toISOString(),
          observedConfirmedAt: new Date(
            submittedAtValues[index]! + 8,
          ).toISOString(),
        })),
        immutableObservations: txHashes.map((txHash, index) => ({
          txHash,
          headerHash: "aa".repeat(28),
          observedAt: new Date(submittedAtValues[index]! + 8).toISOString(),
        })),
        residue: [],
      }),
      now: clock.now,
      sleep: async () => undefined,
    });

    expect(result.summary.openLoop?.submission.maxObservedInFlight).toBe(11);
    expect(result.summary.latencyMs.submitP50).toBe(2.75);
    expect(result.summary.latencyMs.submitP95).toBe(14.5);
    expect(result.summary.reconciliation?.drainCompleted).toBe(true);
    const persisted = JSON.parse(
      await readFile(result.summaryJsonPath, "utf8"),
    ) as unknown;
    expect(parseE2EL2StressSummary(persisted)).toEqual(result.summary);
    expect(compactSummaryForStdout(result.summary)).toBe(result.summary);
  });

  it("preserves summaries on 429 failures and reconciles mismatched 2xx without violating metrics bounds", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock(10);
    const rows = [corpusRow(10), corpusRow(11), corpusRow(12)];
    const corpusPath = await writeCorpus(outDir, rows);
    const config = parseE2EL2StressConfig({
      route: "mg-node",
      endpoint: "http://127.0.0.1:3001",
      loadModel: "open-loop-upper-bound",
      corpusPath,
      corpusSliceId: "slice-a",
      targetRateTps: "50",
      openLoopDurationMs: "1000",
      openLoopMaxInFlight: "8",
      outDir,
    });
    let submittedAtValues: number[] = [];
    const result = await runE2EL2StressThroughput(config, {
      submitTransfer: async () => {
        throw new Error("unused");
      },
      runCanonicalEngine: async ({ paths }) => {
        submittedAtValues = rows.map(() => clock.now().getTime());
        await writeRecords(
          paths,
          [
            makeRecord(rows[0]!.txHash, submittedAtValues[0]!, {
              latencyMs: 3,
            }),
            makeRecord(rows[1]!.txHash, submittedAtValues[1]!, {
              latencyMs: 3,
              statusCode: 429,
              responseTxId: null,
            }),
            makeRecord(rows[2]!.txHash, submittedAtValues[2]!, {
              latencyMs: 3,
              responseTxId: rows[0]!.txHash,
              error: "duplicate_or_mismatched_response",
            }),
          ],
          {
            calibration: { noOp: null },
            stages: [{ name: "measured-open", drain: { completed: true } }],
          },
        );
        return { exitCode: 1, signal: null };
      },
      collectStageMetricSources: async ({ txHashes }) => ({
        l2Acceptances: txHashes.map((txHash) => ({
          txHash,
          acceptedAt: new Date(submittedAtValues[0]! + 5).toISOString(),
        })),
        l2Rejections: [],
        l1Commits: [],
        immutableObservations: [],
        residue: [],
      }),
      now: clock.now,
      sleep: async () => undefined,
    });

    expect(result.summary.classification).toBe("duplicate_submission");
    expect(result.summary.submittedCount).toBe(1);
    expect(result.summary.submissionFailedCount).toBe(2);
    expect(result.summary.reconciliation?.submitted2xxCount).toBe(2);
    expect(result.summary.metrics.l2Admission.count).toBe(1);
    expect(result.summary.transactions[1]?.selectedInputs).toEqual([]);
    expect(result.summary.transactions[1]?.acceptance.status).toBe(
      "not_submitted",
    );
    expect(() =>
      parseE2EL2StressSummary({
        ...result.summary,
        reconciliation: {
          ...result.summary.reconciliation!,
          submitted2xxCount: 0,
          accountedCount: 0,
        },
      }),
    ).toThrow("metric windows contradict the run summary");
  });

  it("classifies missed starts as client_overloaded, incomplete drain as validation_bottleneck, and missing landed mg-node txs as mg_node_reconciliation_failed", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock(10);
    const rows = [corpusRow(20), corpusRow(21)];
    const corpusPath = await writeCorpus(outDir, rows);

    const runScenario = async ({
      stage,
      mgNodeNotFound = 0,
      dbCommitted = [rows[0]!.txHash],
      dbRejected = [rows[1]!.txHash],
      observerOverloaded = false,
      omitDb = false,
    }: {
      readonly stage: Record<string, unknown>;
      readonly mgNodeNotFound?: number;
      readonly dbCommitted?: readonly string[];
      readonly dbRejected?: readonly string[];
      readonly observerOverloaded?: boolean;
      readonly omitDb?: boolean;
    }) => {
      const subDir = await makeTempDir();
      const config = parseE2EL2StressConfig({
        route: "mg-node",
        endpoint: "http://127.0.0.1:3001",
        loadModel: "open-loop-upper-bound",
        corpusPath,
        corpusSliceId: "slice-a",
        targetRateTps: "5000",
        openLoopDurationMs: "30000",
        openLoopMaxInFlight: "64",
        outDir: subDir,
      });
      let submittedAtValues: number[] = [];
      let checkedByMgNode: readonly string[] = [];
      const result = await runE2EL2StressThroughput(config, {
        submitTransfer: async () => {
          throw new Error("unused");
        },
        runCanonicalEngine: async ({ paths }) => {
          submittedAtValues = rows.map(() => clock.now().getTime());
          await writeRecords(
            paths,
            rows.map((row, index) =>
              makeRecord(row.txHash, submittedAtValues[index]!),
            ),
            { calibration: { noOp: null }, stages: [stage] },
          );
          return { exitCode: 1, signal: null };
        },
        ...(observerOverloaded
          ? {
              collectAggregateObserverSample: async () => {
                throw new Error("observer failure");
              },
            }
          : {}),
        collectStageMetricSources: async () => {
          const submittedAtByHash = new Map(
            rows.map((row, index) => [row.txHash, submittedAtValues[index]!]),
          );
          const atFor = (txHash: string, offsetMs: number) =>
            new Date(
              (submittedAtByHash.get(txHash) ?? submittedAtValues[0]!) +
                offsetMs,
            ).toISOString();
          return {
            l2Acceptances: omitDb
              ? []
              : dbCommitted.map((txHash) => ({
                  txHash,
                  acceptedAt: atFor(txHash, 5),
                })),
            l2Rejections: omitDb
              ? []
              : dbRejected.map((txHash) => ({
                  txHash,
                  rejectedAt: atFor(txHash, 5),
                })),
            l1Commits: omitDb
              ? []
              : dbCommitted.map((txHash) => ({
                  txHash,
                  headerHash: "cc".repeat(28),
                  status: "applied",
                  createdAt: atFor(txHash, 6),
                  observedConfirmedAt: atFor(txHash, 7),
                })),
            immutableObservations: omitDb
              ? []
              : dbCommitted.map((txHash) => ({
                  txHash,
                  headerHash: "cc".repeat(28),
                  observedAt: atFor(txHash, 7),
                })),
            residue: [],
          };
        },
        collectMgNodeReconciliation: async ({ txHashes }) => {
          checkedByMgNode = txHashes;
          return {
            source: "projection_sqlite",
            checkedCount: txHashes.length,
            committedCount: Math.max(0, txHashes.length - mgNodeNotFound),
            acceptedSoftCount: 0,
            notFoundCount: mgNodeNotFound,
          };
        },
        now: clock.now,
        sleep: async () => undefined,
      });
      return { result, checkedByMgNode };
    };

    const cleanStage = {
      name: "measured-open",
      scheduledStarts: 2,
      missedStarts: 0,
      drain: { completed: true },
    };
    const missed = await runScenario({
      stage: {
        ...cleanStage,
        missedStarts: 149_998,
        missedStartRatio: 149_998 / 150_000,
      },
    });
    expect(missed.result.summary.classification).toBe("client_overloaded");
    expect(
      missed.result.summary.openLoop?.corpus.requiredTransactionCount,
    ).toBe(150_000);

    const incompleteDrain = await runScenario({
      stage: { ...cleanStage, drain: { completed: false } },
      omitDb: true,
    });
    expect(incompleteDrain.result.summary.classification).toBe(
      "validation_bottleneck",
    );
    expect(
      hasConfirmedReconciliationFailure(
        incompleteDrain.result.summary.reconciliation,
      ),
    ).toBe(false);

    const mgNodeMissing = await runScenario({
      stage: cleanStage,
      mgNodeNotFound: 1,
    });
    expect(mgNodeMissing.checkedByMgNode).toEqual([rows[0]!.txHash]);
    expect(mgNodeMissing.result.summary.classification).toBe(
      "mg_node_reconciliation_failed",
    );
    expect(
      hasConfirmedReconciliationFailure(
        mgNodeMissing.result.summary.reconciliation,
      ),
    ).toBe(true);

    const shadowedFailure = await runScenario({
      stage: cleanStage,
      mgNodeNotFound: 1,
      observerOverloaded: true,
    });
    expect(shadowedFailure.result.summary.classification).toBe(
      "observer_overloaded",
    );
    expect(
      hasConfirmedReconciliationFailure(
        shadowedFailure.result.summary.reconciliation,
      ),
    ).toBe(true);

    const evalFailed = await runScenario({
      stage: {
        ...cleanStage,
        evaluation: { passed: false, reasons: ["accepted_rate 3200 < 4750"] },
      },
      dbCommitted: [rows[0]!.txHash, rows[1]!.txHash],
      dbRejected: [],
    });
    expect(evalFailed.result.summary.classification).toBe(
      "validation_bottleneck",
    );
  });
});
