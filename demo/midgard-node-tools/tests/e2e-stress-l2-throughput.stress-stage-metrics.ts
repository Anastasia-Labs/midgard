import "./e2e-stress-l2-throughput.e2e-stress-l2-throughput-runner.js";

import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { buildStressReconciliation } from "../src/commands/e2e-stress-l2-throughput/reconciliation.js";
import { summarizeOpenLoopSubmissions } from "../src/commands/stress-open-loop.js";
import {
  buildStressMetrics,
  collectStressStageMetricSourcesFromSql,
  SQL_IN_TX_HASH_CHUNK_SIZE,
} from "../src/commands/stress-stage-metrics.build-full-finality-metric.js";
import {
  computeMetricWindow,
  maxIso,
  minIso,
} from "../src/commands/stress-stage-metrics.compute-metric-window.js";
import { txHashForIndex } from "./e2e-stress-l2-throughput.e2e-stress-l2-throughput-config.js";

describe("stress stage metrics", () => {
  it("uses null rate instead of infinity for a zero-duration window", () => {
    const metric = computeMetricWindow({
      count: 1,
      expectedCount: 1,
      startedAt: "2026-01-01T00:00:00.000Z",
      finishedAt: "2026-01-01T00:00:00.000Z",
      source: "test",
      precision: "artifact_timestamp",
    });

    expect(metric).toMatchObject({
      status: "complete",
      durationMs: 0,
      perSecond: null,
      notes: ["zero_duration_window"],
    });
  });

  it("marks a missing DB accept row as partial", () => {
    const firstTxHash = txHashForIndex(91);
    const secondTxHash = txHashForIndex(92);
    const metrics = buildStressMetrics({
      requestedCount: 2,
      submittedCount: 2,
      acceptedCount: 2,
      observedCommittedCount: 0,
      startedAt: "2026-01-01T00:00:00.000Z",
      submissionFinishedAt: "2026-01-01T00:00:02.000Z",
      finishedAt: "2026-01-01T00:00:03.000Z",
      transactions: [
        {
          txHash: firstTxHash,
          submission: {
            status: "submitted",
            submittedAt: "2026-01-01T00:00:01.000Z",
          },
          acceptance: {
            status: "accepted",
            acceptedAt: "2026-01-01T00:00:02.000Z",
          },
          finality: { status: "not_observed" },
        },
        {
          txHash: secondTxHash,
          submission: {
            status: "submitted",
            submittedAt: "2026-01-01T00:00:01.500Z",
          },
          acceptance: {
            status: "accepted",
            acceptedAt: "2026-01-01T00:00:02.500Z",
          },
          finality: { status: "not_observed" },
        },
      ],
      dbSources: {
        l2Acceptances: [
          { txHash: firstTxHash, acceptedAt: "2026-01-01T00:00:02.000Z" },
        ],
        l2Rejections: [],
        l1Commits: [],
        immutableObservations: [],
        residue: [],
      },
    });

    expect(metrics.l2Admission).toMatchObject({
      status: "partial",
      count: 1,
      missingCount: 1,
      precision: "db_timestamp",
      startedAt: "2026-01-01T00:00:01.000Z",
      finishedAt: "2026-01-01T00:00:02.000Z",
    });
  });

  it("handles 150,000 txs (5,000 TPS x 30s) in O(N) without call-stack overflow and chunks SQL IN queries", async () => {
    const count = 150_000;
    const baseMs = Date.UTC(2026, 0, 1, 0, 0, 0);
    const isoTimestamps = Array.from({ length: count }, (_, i) =>
      new Date(baseMs + i).toISOString(),
    );
    expect(minIso(isoTimestamps)).toBe(isoTimestamps[0]);
    expect(maxIso(isoTimestamps)).toBe(isoTimestamps[count - 1]);

    const records = Array.from({ length: count }, (_, i) => ({
      txHash: i.toString(16).padStart(64, "0"),
      scheduledAtMs: baseMs + i,
      submittedAtMs: baseMs + i,
      scheduleSlipMs: i % 10,
      latencyMs: 3,
      statusCode: 202,
      responseTxId: i.toString(16).padStart(64, "0"),
      error: null,
    }));
    const openLoopSummary = summarizeOpenLoopSubmissions({
      records,
      offeredCount: count,
      targetRateTps: 5000,
      maxInFlight: 512,
      maxObservedInFlight: 250,
      startedAtMs: baseMs,
      finishedAtMs: baseMs + 30_000,
      startedAtIso: new Date(baseMs).toISOString(),
      finishedAtIso: new Date(baseMs + 30_000).toISOString(),
    });
    expect(openLoopSummary.submittedCount).toBe(count);
    expect(openLoopSummary.scheduleSlipMs.max).toBe(9);

    const txHashes = records.map((r) => r.txHash);
    const dbSources = {
      l2Acceptances: txHashes.map((txHash, i) => ({
        txHash,
        acceptedAt: isoTimestamps[i]!,
      })),
      l2Rejections: [],
      l1Commits: txHashes.map((txHash, i) => ({
        txHash,
        headerHash: Math.floor(i / 10_000)
          .toString(16)
          .padStart(56, "0"),
        status: "applied",
        createdAt: isoTimestamps[i]!,
        observedConfirmedAt: isoTimestamps[i]!,
      })),
      immutableObservations: [],
      residue: [],
    };
    const rec = buildStressReconciliation({
      submittedTxHashes: txHashes,
      dbSources,
    });
    expect(rec.submitted2xxCount).toBe(count);
    expect(rec.journalMemberCount).toBe(count);
    expect(rec.landedCommitCount).toBe(count);
    expect(rec.silentlyDroppedCount).toBe(0);

    const metrics = buildStressMetrics({
      requestedCount: count,
      submittedCount: count,
      acceptedCount: count,
      observedCommittedCount: 0,
      startedAt: isoTimestamps[0]!,
      submissionFinishedAt: isoTimestamps[count - 1]!,
      finishedAt: isoTimestamps[count - 1]!,
      transactions: txHashes.map((txHash, i) => ({
        txHash,
        submission: { status: "submitted", submittedAt: isoTimestamps[i]! },
        acceptance: { status: "accepted", acceptedAt: isoTimestamps[i]! },
        finality: { status: "not_observed" },
      })),
      dbSources,
    });
    expect(metrics.l2Admission.count).toBe(count);
    expect(metrics.l1Commit.l2Transactions.count).toBe(count);

    const seenChunkLengths: number[] = [];
    let sawRepeatableRead = false;
    const mockSql = Object.assign(
      (strings: TemplateStringsArray | string) => {
        if (
          Array.isArray(strings) &&
          strings.join("").includes("REPEATABLE READ READ ONLY")
        ) {
          sawRepeatableRead = true;
        }
        return Effect.succeed([]);
      },
      {
        in: (_column: string, values: readonly unknown[]) => {
          seenChunkLengths.push(values.length);
          return "";
        },
        withTransaction: <A, E, R>(effect: Effect.Effect<A, E, R>) => effect,
      },
    ) as unknown as SqlClient.SqlClient;
    const chunkedHashes = txHashes.slice(0, SQL_IN_TX_HASH_CHUNK_SIZE * 2 + 7);
    await Effect.runPromise(
      collectStressStageMetricSourcesFromSql(chunkedHashes).pipe(
        Effect.provideService(SqlClient.SqlClient, mockSql),
      ),
    );
    expect(sawRepeatableRead).toBe(true);
    expect(seenChunkLengths).toHaveLength(12);
    expect(Math.max(...seenChunkLengths)).toBe(SQL_IN_TX_HASH_CHUNK_SIZE);
    expect(seenChunkLengths.slice(-4)).toEqual([7, 7, 7, 7]);
  });
});
