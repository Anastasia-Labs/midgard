import { setImmediate, setTimeout as delay } from "node:timers/promises";
import { MessageChannel } from "node:worker_threads";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import { DA_SEQUENCER_BACKPRESSURE_BLOBS } from "@al-ft/midgard-core/da-blob";
import type {
  DaBlobClient,
  DaBlobClientBlock,
  DaBlobClientProof as Proof,
} from "@al-ft/midgard-da/blob-client";
import type { DaSealRequest } from "mg-sequencer/da/da-thread.messages";
import { daSealClient } from "mg-sequencer/da/da-thread.seal-client";
import { serveDaThread } from "mg-sequencer/da/da-thread.serve";
import { COMMIT_STREAM_BATCH } from "mg-sequencer/mpf/process-config";
import { expect } from "vitest";

export const SIZE = 7;
export const THRESHOLD = 5;
export const TX_PER_BLOCK = 10_000;

export const loadCount = (key: string, fallback: number) => {
  const value = Number(process.env[key] ?? fallback);
  if (!Number.isSafeInteger(value) || value <= 0)
    throw new Error(`${key} must be a positive integer`);
  return value;
};

/** Exercise the sequencer's real message encoding and ordered offer queue. Both
 * ends share this event loop. Serial runs release the whole selected prefix,
 * then the paired trace (native applyEvents returns all roots together).
 * Paced runs interleave ready batches and pipeline independent seals. */
export const runLoad = async ({
  client,
  read,
  count,
  redeemerBytes,
  unavailable,
  restart,
  readBack,
}: {
  client: DaBlobClient;
  read: (index: number) => Promise<DaBlobClientBlock>;
  count: number;
  redeemerBytes: number;
  unavailable: number;
  restart: () => Promise<
    readonly ((blocks: readonly Proof[]) => Promise<number>)[]
  >;
  readBack: (proof: Proof) => Promise<void>;
}) => {
  const serial = process.env.MIDGARD_DA_LOAD_SERIAL === "1";
  const rate = loadCount("MIDGARD_DA_LOAD_TPS", 10_000);
  const restartAt = loadCount("MIDGARD_DA_LOAD_RECOVER_AT", count + 1);
  if (
    process.env.MIDGARD_DA_LOAD_RECOVER_AT &&
    (restartAt >= count || !unavailable)
  )
    throw new Error(
      "recovery requires two unavailable members and subsequent live blocks",
    );
  const readEvery = loadCount("MIDGARD_DA_LOAD_READ_EVERY", count + 1);
  const control = new MessageChannel();
  const { port1, port2 } = new MessageChannel();
  await serveDaThread(control.port1, client, async () => {});
  control.port2.postMessage({ type: "seal-port", port: port2 }, [port2]);
  const seal = daSealClient(port1);
  const post = (message: DaSealRequest) => port1.postMessage(message);
  const baseline = client.health();
  const proofs: Promise<Proof>[] = [];
  const timings: number[] = [];
  const reads: Promise<void>[] = [];
  const backlog = [];
  let peakSeals = 0;
  let peakBlobs = 0;
  // Serial mode posts a full block in one turn. The receiving port
  // cannot advance until we yield, so also sample while awaiting quorum.
  const sample = setInterval(() => {
    peakBlobs = Math.max(peakBlobs, client.health().outstandingBlobs);
  }, 50);
  let last = 0;
  let inputMs = 0;
  let failure: unknown;
  const observe = <T>(work: Promise<T>) => {
    void work.catch((err: unknown) => {
      failure = err;
    });
    return work;
  };
  let recovery:
    | Promise<{
        blocks: number;
        downloaded: readonly number[];
        elapsedMs: number;
        finishedAtMs: number;
      }>
    | undefined;
  const start = performance.now();
  const elapsedMs = () => Math.round(performance.now() - start);
  const recover = async () => {
    const began = elapsedMs();
    const members = await restart();
    // Include blocks dispatched during the restart, even if some members
    // received them live. The existing hold determines which need backfill.
    const landed = await Promise.all(proofs);
    const downloaded = await Promise.all(members.map((fill) => fill(landed)));
    const finishedAtMs = elapsedMs();
    return {
      blocks: landed.length,
      downloaded,
      elapsedMs: finishedAtMs - began,
      finishedAtMs,
    };
  };
  try {
    for (let index = 0; index < count; index++) {
      if (failure) throw failure;
      // Fail on an overloaded sender before queued block copies exhaust
      // the test process. No waiting for catch-up to hide input pressure.
      if (proofs.length - timings.length >= 8)
        throw new Error("eight blocks queued without drain");
      const beforeRead = performance.now();
      const block = await read(index + 1);
      inputMs += performance.now() - beforeRead;
      const trace = (offset: number, end: number) =>
        post({
          type: "trace",
          entries: block.entries.slice(2 * offset, 2 * end),
          final: end === TX_PER_BLOCK,
        });
      let lateMs = 0;
      for (
        let offset = 0;
        offset < TX_PER_BLOCK;
        offset += COMMIT_STREAM_BATCH
      ) {
        const end = Math.min(TX_PER_BLOCK, offset + COMMIT_STREAM_BATCH);
        if (!serial) {
          const due = start + ((index * TX_PER_BLOCK + offset) * 1000) / rate;
          const wait = due - performance.now();
          if (wait > 0) await delay(wait);
          else await setImmediate();
          lateMs = Math.max(lateMs, Math.round(performance.now() - due));
        }
        post({
          type: "selected",
          transactions: block.transactions.slice(offset, end),
          final: end === TX_PER_BLOCK,
        });
        if (!serial) trace(offset, end);
      }
      if (serial) {
        for (
          let offset = 0;
          offset < TX_PER_BLOCK;
          offset += COMMIT_STREAM_BATCH
        )
          trace(offset, Math.min(TX_PER_BLOCK, offset + COMMIT_STREAM_BATCH));
      }
      const sealed = performance.now();
      const hash = computeHash28(block.header).toString("hex");
      const proof = observe(
        seal(block).then((result) => {
          last = performance.now();
          timings.push(last - sealed);
          expect(result.headerHash).toBe(hash);
          expect(result.packedWitnesses.byteLength).toBe(THRESHOLD * 65);
          if ((index + 1) % readEvery === 0 && index + 1 < count)
            reads.push(observe(readBack(result)));
          return result;
        }),
      );
      proofs.push(proof);
      const seals = proofs.length - timings.length;
      peakSeals = Math.max(seals, peakSeals);
      backlog.push({
        atMs: elapsedMs(),
        atQuorum: timings.length * TX_PER_BLOCK,
        lateMs,
        seals,
        blobs: client.health().outstandingBlobs,
      });
      if (proofs.length === restartAt) recovery = observe(recover());
      if (serial) await proof;
    }
    const done = await Promise.all(proofs);
    const elapsed = last - start;
    const health = client.health();
    await Promise.all(reads);
    const caughtUp = await recovery;
    timings.sort((a, b) => a - b);
    const percentile = (p: number) =>
      Math.round(timings[Math.ceil(timings.length * p) - 1]!);
    const totalBytes = done.reduce(
      (sum, proof) => sum + Number(proof.commitment.payload_byte_length),
      0,
    );
    const uploadBytes = health.uploadedBlobBytes - baseline.uploadedBlobBytes;
    const transactions = done.length * TX_PER_BLOCK;
    const tps = (transactions * 1000) / elapsed;
    console.info(
      JSON.stringify({
        redeemerBytes,
        members: SIZE,
        unavailable,
        threshold: THRESHOLD,
        serial,
        offeredRate: serial ? undefined : rate,
        offered: count * TX_PER_BLOCK,
        blocks: done.length,
        transactions,
        elapsedMs: Math.round(elapsed),
        inputMs: Math.round(inputMs),
        tps,
        totalBytes,
        uploadBytes,
        uploadRatio: uploadBytes / totalBytes,
        sealMs: {
          p50: percentile(0.5),
          p95: percentile(0.95),
          max: percentile(1),
        },
        backlog,
        peakSeals,
        peakBlobs,
        drained: health.outstandingBlobs,
        recoveryRounds: health.recoveryRounds - baseline.recoveryRounds,
        caughtUp,
        concurrentReads: reads.length,
      }),
    );
    await readBack(done[done.length - 1]!);
    expect(uploadBytes).toBeGreaterThanOrEqual(totalBytes);
    expect(health.outstandingBlobs).toBe(0);
    if (caughtUp) {
      expect(caughtUp.downloaded).toHaveLength(unavailable);
      for (const n of caughtUp.downloaded) expect(n).toBeGreaterThan(0);
      expect(caughtUp.finishedAtMs).toBeLessThan(elapsed);
    }
    if (process.env.MIDGARD_DA_LOAD_BLOCKS !== undefined) {
      expect(peakBlobs).toBeLessThan(DA_SEQUENCER_BACKPRESSURE_BLOBS);
      expect(tps).toBeGreaterThan(5000);
    }
  } finally {
    clearInterval(sample);
    port1.close();
    control.port1.close();
    control.port2.close();
  }
};
