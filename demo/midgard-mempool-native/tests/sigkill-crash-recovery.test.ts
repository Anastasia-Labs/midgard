import { spawn } from "node:child_process";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";

import { afterEach, describe, expect, it } from "vitest";

import { CausalMempool, decodeWalFrames } from "../src/index.js";

interface AckRecord {
  readonly acceptSeq: bigint;
  readonly txIdHex: string;
  readonly parentSeq: bigint;
  readonly laneId: number;
  readonly depth: number;
}

const tempDirs: string[] = [];

afterEach(() => {
  while (tempDirs.length > 0) {
    rmSync(tempDirs.pop()!, { recursive: true, force: true });
  }
});

const runKillRound = async (
  walDir: string,
  laneCount: number,
  roundIndex: number,
  targetAckCount: number,
): Promise<{
  readonly acks: readonly AckRecord[];
  readonly signal: NodeJS.Signals | null;
}> => {
  const workerPath = resolve(
    dirname(fileURLToPath(import.meta.url)),
    "./sigkill-child-worker.mjs",
  );
  const child = spawn(
    process.execPath,
    [workerPath, walDir, String(laneCount), String(roundIndex)],
    { stdio: ["ignore", "pipe", "pipe"] },
  );

  const acks: AckRecord[] = [];
  let stderrBuf = "";
  let stdoutRemainder = "";
  let killed = false;

  child.stderr.on("data", (chunk: Buffer) => {
    stderrBuf += chunk.toString("utf8");
  });

  child.stdout.on("data", (chunk: Buffer) => {
    stdoutRemainder += chunk.toString("utf8");
    const lines = stdoutRemainder.split("\n");
    stdoutRemainder = lines.pop() ?? "";
    for (const line of lines) {
      if (!line.startsWith("ACK ") || !line.endsWith(";")) continue;
      const parts = line.slice(4, -1).split(" ");
      if (parts.length !== 5) continue;
      acks.push({
        acceptSeq: BigInt(parts[0]!),
        txIdHex: parts[1]!,
        parentSeq: BigInt(parts[2]!),
        laneId: Number(parts[3]!),
        depth: Number(parts[4]!),
      });
    }
    if (!killed && acks.length >= targetAckCount) {
      killed = true;
      child.kill("SIGKILL");
    }
  });

  const { code, signal } = await new Promise<{
    readonly code: number | null;
    readonly signal: NodeJS.Signals | null;
  }>((resolveExit, rejectExit) => {
    child.on("error", rejectExit);
    child.on("exit", (exitCode, exitSignal) => {
      resolveExit({ code: exitCode, signal: exitSignal });
    });
  });

  if (!killed) {
    throw new Error(
      `Child exited early before SIGKILL (code=${String(code)}, signal=${String(signal)}): ${stderrBuf}`,
    );
  }
  return { acks, signal };
};

describe("Real subprocess SIGKILL crash-recovery durability", () => {
  it("recovers 100.00% of acknowledged depth-15+ chained transactions across two live SIGKILL crashes", async () => {
    const walDir = mkdtempSync(join(tmpdir(), "mg-mempool-sigkill-"));
    tempDirs.push(walDir);

    const allAcks = new Map<bigint, AckRecord>();

    // Two consecutive SIGKILL mid-burst crashes against the SAME WAL directory.
    for (let round = 1; round <= 2; round += 1) {
      const { acks, signal } = await runKillRound(walDir, 16, round, 1_600);
      expect(signal).toBe("SIGKILL");
      expect(acks.length).toBeGreaterThanOrEqual(1_600);

      let maxDepth = 0;
      for (const ack of acks) {
        allAcks.set(ack.acceptSeq, ack);
        if (ack.depth > maxDepth) maxDepth = ack.depth;
      }
      expect(maxDepth).toBeGreaterThanOrEqual(15);

      // Reopen in a clean handle after SIGKILL and assert 100.00% recovery & intact DAG!
      const recovered = CausalMempool.open({
        walDir,
        segmentMaxBytes: 256n * 1024n,
        groupCommitWindowUs: 2_500,
        syncMode: "fdatasync",
      });
      try {
        const diag = recovered.diagnostics();
        expect(diag.segmentCount).toBeGreaterThanOrEqual(2);

        const ordered = recovered.peekCausalBatch({
          order: "accept_seq",
          maxTxs: 100_000,
          includeCbor: false,
        });
        expect(BigInt(ordered.length)).toBe(diag.pendingTxCount);
        expect(ordered.length).toBeGreaterThanOrEqual(allAcks.size);

        const bySeq = new Map<
          bigint,
          { readonly txIdHex: string; readonly parentSeqs: readonly bigint[] }
        >();
        const seen = new Set<bigint>();
        for (const tx of ordered) {
          for (const p of tx.parentSeqs) {
            expect(seen.has(p)).toBe(true);
          }
          seen.add(tx.acceptSeq);
          bySeq.set(tx.acceptSeq, {
            txIdHex: Buffer.from(tx.txId).toString("hex"),
            parentSeqs: tx.parentSeqs,
          });
        }

        // Assert EVERY SINGLE acknowledged tx survived with exact txId & parent edge!
        for (const [seq, ack] of allAcks) {
          const rec = bySeq.get(seq);
          expect(rec).toBeDefined();
          expect(rec!.txIdHex).toBe(ack.txIdHex);
          if (ack.parentSeq === 0n) {
            expect(rec!.parentSeqs).toEqual([]);
          } else {
            expect(rec!.parentSeqs).toEqual([ack.parentSeq]);
          }
        }

        // Verify every WAL frame decodes cleanly with valid CRC32C and zero corruption.
        let cursor = 0n;
        let walRecords = 0;
        for (;;) {
          const range = recovered.readWalRange(cursor, {
            maxBytes: 512 * 1024,
            maxRecords: 2048,
          });
          const decoded = decodeWalFrames(range.frames);
          expect(decoded).toHaveLength(range.recordCount);
          walRecords += decoded.length;
          cursor = range.nextAfterSeq;
          if (!range.hasMore) break;
        }
        expect(walRecords).toBe(ordered.length);
        console.log(
          `[SIGKILL round ${round}] ackedTotal=${allAcks.size} recovered=${ordered.length} ` +
            `maxChainDepth=${maxDepth} segments=${diag.segmentCount} ` +
            `truncatedTailBytes=${recovered.openSummary.truncatedTailBytes.toString()}`,
        );
      } finally {
        recovered.close();
      }
    }
  });
});
