import { readFile, writeFile } from "node:fs/promises";
import { createServer, type Server } from "node:http";
import { type AddressInfo } from "node:net";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";

import { createTrackedTempDirFactory } from "@al-ft/midgard-test-support/temp-files";
import { afterEach, describe, expect, it } from "vitest";

import { parseE2EL2StressConfig } from "../src/commands/e2e-stress-l2-throughput/config.parse-e2-el2-stress-config.js";
import {
  collectMgNodeReconciliationFromHttp,
  collectMgNodeReconciliationFromSqlite,
  probeChallengerHealth,
} from "../src/commands/e2e-stress-l2-throughput/reconciliation.js";
import { runE2EL2StressThroughput } from "../src/commands/e2e-stress-l2-throughput/run.js";
import { parseE2EL2StressSummary } from "../src/commands/e2e-stress-l2-throughput/summary-artifact.parse-e2-el2-stress-summary.js";
import {
  makeOpenLoopCorpusRow as corpusRow,
  makeTestClock as makeClock,
  writeOpenLoopCorpus as writeCorpus,
} from "./support/open-loop-test-fixtures.js";

const makeTempDir = createTrackedTempDirFactory("midgard-stress-reconcile-");

const txHashForIndex = (index: number): string =>
  index.toString(16).padStart(64, "0");

const servers: Server[] = [];

const listenLocal = async (server: Server): Promise<string> => {
  await new Promise<void>((resolve) => server.listen(0, "127.0.0.1", resolve));
  servers.push(server);
  const { port } = server.address() as AddressInfo;
  return `http://127.0.0.1:${port.toString()}`;
};

afterEach(async () => {
  await Promise.all(
    servers
      .splice(0)
      .map(
        (server) => new Promise((resolve) => server.close(() => resolve(0))),
      ),
  );
});

const writeOpenLoopFixtures = async (
  paths: {
    readonly submitRecordsNdjson: string;
    readonly engineEventsNdjson: string;
    readonly engineReportJson: string;
    readonly noopCalibrationJson: string;
  },
  rows: readonly { readonly txHash: string }[],
  submittedAtValues: readonly number[],
  inFlightHighWater = 4,
) => {
  await writeFile(
    paths.submitRecordsNdjson,
    rows
      .map((row, index) =>
        JSON.stringify({
          txHash: row.txHash,
          scheduledAtMs: submittedAtValues[index],
          submittedAtMs: submittedAtValues[index],
          scheduleSlipMs: 0,
          latencyMs: 2,
          statusCode: 202,
          responseTxId: row.txHash,
          error: null,
        }),
      )
      .join("\n") + "\n",
    "utf8",
  );
  await writeFile(
    paths.engineEventsNdjson,
    `${JSON.stringify({ event: "stage_finished", at: "2026-01-01T00:00:01.000Z", name: "measured-open", submitted: rows.length, submitErrors: 0 })}\n`,
    "utf8",
  );
  await writeFile(
    paths.engineReportJson,
    JSON.stringify({
      calibration: { noOp: null },
      stages: [{ inFlightHighWater }],
    }),
    "utf8",
  );
  await writeFile(paths.noopCalibrationJson, "{}\n", "utf8");
};

describe("stress reconciliation, mg-node/challenger probes, and 5k TPS scale", () => {
  it("reconciles every 202 tx across all four sequencer tables and classifies silent drops", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock(1);
    const row1 = corpusRow(1);
    const row2 = corpusRow(2);
    const row3 = corpusRow(3);
    const rows = [
      { ...row1, planShape: "chain" as const, parentTxHash: null },
      { ...row2, planShape: "chain" as const, parentTxHash: row1.txHash },
      { ...row3, planShape: "chain" as const, parentTxHash: row2.txHash },
    ];
    const corpusPath = await writeCorpus(outDir, rows);
    const config = parseE2EL2StressConfig({
      route: "mg-node",
      endpoint: "http://127.0.0.1:4000",
      loadModel: "open-loop-upper-bound",
      corpusPath,
      corpusShape: "chain",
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
        await writeOpenLoopFixtures(paths, rows, submittedAtValues, 3);
        return { exitCode: 0, signal: null };
      },
      collectStageMetricSources: async () => ({
        l2Acceptances: [
          {
            txHash: rows[0]!.txHash,
            acceptedAt: new Date(submittedAtValues[0]! + 2).toISOString(),
          },
        ],
        l2Rejections: [
          {
            txHash: rows[1]!.txHash,
            rejectedAt: new Date(submittedAtValues[1]! + 2).toISOString(),
          },
        ],
        l1Commits: [
          {
            txHash: rows[0]!.txHash,
            headerHash: "aa".repeat(28),
            status: "applied",
            createdAt: new Date(submittedAtValues[0]! + 3).toISOString(),
            observedConfirmedAt: new Date(
              submittedAtValues[0]! + 4,
            ).toISOString(),
          },
        ],
        immutableObservations: [],
        residue: [],
      }),
      now: clock.now,
      sleep: async () => undefined,
    });

    expect(result.summary.classification).toBe("silent_drop_detected");
    expect(result.summary.openLoop?.submission.maxObservedInFlight).toBe(3);
    expect(result.summary.reconciliation).toEqual({
      submitted2xxCount: 3,
      mempoolCount: 0,
      processedMempoolCount: 0,
      journalMemberCount: 1,
      landedCommitCount: 1,
      rejectedCount: 1,
      accountedCount: 2,
      silentlyDroppedCount: 1,
      silentlyDroppedSample: [rows[2]!.txHash],
    });
    const persisted = JSON.parse(
      await readFile(result.summaryJsonPath, "utf8"),
    ) as unknown;
    expect(parseE2EL2StressSummary(persisted)).toEqual(result.summary);
    const markdown = await readFile(result.summaryMarkdownPath, "utf8");
    expect(markdown).toContain("## Reconciliation");
    expect(markdown).toContain("- silentlyDroppedCount: 1");
  });

  it("collects mg-node inclusions from projection.sqlite and batched POST /tx-status", async () => {
    const dir = await makeTempDir();
    const dbPath = join(dir, "projection.sqlite");
    const db = new DatabaseSync(dbPath);
    db.exec(`
      CREATE TABLE tx_inclusions (
        tx_id BLOB PRIMARY KEY,
        header_hash BLOB NOT NULL,
        tx_cbor BLOB NOT NULL,
        seq INTEGER NOT NULL
      );
    `);
    const insert = db.prepare(
      "INSERT INTO tx_inclusions (tx_id, header_hash, tx_cbor, seq) VALUES (?, ?, ?, ?)",
    );
    const hashes = Array.from({ length: 125 }, (_, i) => txHashForIndex(i + 1));
    const headerHash = Buffer.alloc(28, 0xbb);
    for (let i = 0; i < 120; i += 1) {
      insert.run(
        Buffer.from(hashes[i]!, "hex"),
        headerHash,
        Buffer.from([1]),
        i,
      );
    }
    db.close();

    const sqliteRec = collectMgNodeReconciliationFromSqlite({
      dbPath,
      txHashes: hashes,
    });
    expect(sqliteRec).toEqual({
      source: "projection_sqlite",
      checkedCount: 125,
      committedCount: 120,
      acceptedSoftCount: 0,
      notFoundCount: 5,
    });

    let batchCalls = 0;
    const server = createServer((req, res) => {
      const chunks: Buffer[] = [];
      req.on("data", (chunk: Buffer) => chunks.push(chunk));
      req.on("end", () => {
        batchCalls += 1;
        const body = JSON.parse(Buffer.concat(chunks).toString("utf8")) as {
          readonly txHashes: readonly string[];
        };
        res.writeHead(200, { "content-type": "application/json" });
        res.end(
          JSON.stringify({
            results: body.txHashes.map((hash) => {
              const idx = hashes.indexOf(hash);
              return {
                txId: hash,
                status:
                  idx < 100
                    ? "committed"
                    : idx < 120
                      ? "accepted"
                      : "not_found",
              };
            }),
          }),
        );
      });
    });
    const readEndpoint = await listenLocal(server);
    const httpRec = await collectMgNodeReconciliationFromHttp({
      readEndpoint,
      txHashes: hashes,
    });
    expect(batchCalls).toBe(2);
    expect(httpRec).toEqual({
      source: "http_tx_status",
      checkedCount: 125,
      committedCount: 100,
      acceptedSoftCount: 20,
      notFoundCount: 5,
    });
  });

  it("probes mg-challenger /readyz and /v1/status and flags unhealthy or faulted challengers", async () => {
    let mode: "healthy" | "refusal" = "healthy";
    const server = createServer((req, res) => {
      res.writeHead(200, { "content-type": "application/json" });
      if (req.url === "/readyz") {
        res.end(JSON.stringify({ ready: true, reasons: [], l1: [] }));
        return;
      }
      res.end(
        JSON.stringify({
          liveness: "live",
          readiness: "ready",
          readinessReasons: [],
          activeAlerts: [],
          replayRefusals: {
            rootMismatch: null,
            totals: {
              confirmed: {
                "replay-refused": "0",
                "root-mismatch": mode === "refusal" ? "1" : "0",
                "parent-mismatch": "0",
              },
              classification: {
                "replay-refused": "0",
                "root-mismatch": "0",
                "parent-mismatch": "0",
              },
            },
            recent: [],
          },
        }),
      );
    });
    const endpoint = await listenLocal(server);

    const healthy = await probeChallengerHealth({ endpoint });
    expect(healthy).toMatchObject({
      endpoint,
      readyzStatus: 200,
      ready: true,
      liveness: "live",
      readiness: "ready",
      replayRefusalCount: 0,
      healthy: true,
    });

    mode = "refusal";
    const faulted = await probeChallengerHealth({ endpoint });
    expect(faulted).toMatchObject({
      replayRefusalCount: 1,
      deltaReplayRefusalCount: 1,
      healthy: false,
    });

    const attributedClean = await probeChallengerHealth({
      endpoint,
      baseline: faulted,
    });
    expect(attributedClean).toMatchObject({
      replayRefusalCount: 1,
      baselineReplayRefusalCount: 1,
      deltaReplayRefusalCount: 0,
      healthy: true,
    });

    const unreachable = await probeChallengerHealth({
      endpoint: "http://127.0.0.1:1",
      timeoutMs: 250,
    });
    expect(unreachable.healthy).toBe(false);
    expect(unreachable.liveness).toBe("unreachable");
  });

  it("classifies challenger_unhealthy when sequencer reconciliation passes but challenger fails", async () => {
    const outDir = await makeTempDir();
    const clock = makeClock(1);
    const rows = [corpusRow(1), corpusRow(2)];
    const corpusPath = await writeCorpus(outDir, rows);
    const config = parseE2EL2StressConfig({
      route: "mg-node",
      endpoint: "http://127.0.0.1:4000",
      challengerEndpoint: "http://127.0.0.1:8372",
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
        await writeOpenLoopFixtures(paths, rows, submittedAtValues, 2);
        return { exitCode: 0, signal: null };
      },
      collectStageMetricSources: async ({ txHashes }) => ({
        l2Acceptances: txHashes.map((txHash, index) => ({
          txHash,
          acceptedAt: new Date(submittedAtValues[index]! + 2).toISOString(),
        })),
        l2Rejections: [],
        l1Commits: [],
        immutableObservations: [],
        residue: [],
      }),
      collectChallengerReconciliation: async () => ({
        endpoint: "http://127.0.0.1:8372",
        probeLatencyMs: 5000,
        readyzStatus: 503,
        ready: false,
        liveness: "live",
        readiness: "not_ready",
        readinessReasons: ["l1_follower_catching_up"],
        activeAlertCodes: [],
        replayRefusalCount: 0,
        deltaReplayRefusalCount: 0,
        healthy: false,
      }),
      now: clock.now,
      sleep: async () => undefined,
    });

    expect(result.summary.classification).toBe("challenger_unhealthy");
    expect(result.summary.reconciliation?.silentlyDroppedCount).toBe(0);
    expect(result.summary.reconciliation?.challenger?.healthy).toBe(false);
  });
});
