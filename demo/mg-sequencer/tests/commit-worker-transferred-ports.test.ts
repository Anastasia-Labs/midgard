/**
 * The warm commit worker (`serveWarmCommitWorker`) closes the ports a job's
 * input carried, the native MPF owner's and the DA thread's seal port, so
 * neither side of either channel waits on a round that is over.
 */
import { once } from "node:events";
import { MessageChannel, type MessagePort } from "node:worker_threads";

import { afterEach, describe, expect, it } from "vitest";

import { serveWarmCommitWorker } from "../src/workers/commit-block-header.warm-worker.js";
import type {
  CommitWorkerEnvelope,
  WorkerOutput,
} from "../src/workers/utils/commit-block-header.js";
import { type Deferred, deferred } from "./da-thread.test-support.js";

const held: MessagePort[] = [];
afterEach(() => {
  for (const port of held.splice(0)) port.close();
});

/** A job's two ports, transferred with it; `closed` resolves once the end
 * the test holds of each has seen the worker close its own. */
const jobPorts = () => {
  const nativeMpf = new MessageChannel();
  const daSeal = new MessageChannel();
  held.push(nativeMpf.port2, daSeal.port2);
  return {
    input: {
      nativeMpf: { port: nativeMpf.port1 },
      daSealPort: daSeal.port1,
    },
    transferList: [nativeMpf.port1, daSeal.port1],
    closed: Promise.all([
      once(nativeMpf.port2, "close"),
      once(daSeal.port2, "close"),
    ]),
  };
};

const NOTHING: WorkerOutput = { type: "NothingToCommitOutput" };

const serve = (runJob: () => Promise<WorkerOutput>) => {
  const { port1: worker, port2: host } = new MessageChannel();
  held.push(worker, host);
  const results = new Map<number, Deferred<unknown>>();
  const result = (jobId: number) => {
    const waiter = results.get(jobId) ?? deferred<unknown>();
    results.set(jobId, waiter);
    return waiter;
  };
  host.on("message", (envelope: CommitWorkerEnvelope) => {
    if (envelope.type === "result") result(envelope.jobId).resolve(envelope);
  });
  serveWarmCommitWorker(worker, runJob);
  return {
    run: (jobId: number, job: ReturnType<typeof jobPorts>) =>
      host.postMessage(
        { type: "run", jobId, input: job.input },
        job.transferList,
      ),
    result: (jobId: number) => result(jobId).promise,
  };
};

describe("the warm commit worker's transferred ports", () => {
  it("closes the DA seal port with the native MPF port when a job ends", async () => {
    const worker = serve(() => Promise.resolve(NOTHING));
    const job = jobPorts();
    worker.run(1, job);

    expect(await worker.result(1)).toStrictEqual({
      type: "result",
      jobId: 1,
      output: NOTHING,
    });
    await job.closed;
  });

  it("closes the ports of a job it refuses because another is running", async () => {
    const running = deferred<WorkerOutput>();
    const worker = serve(() => running.promise);
    const first = jobPorts();
    const overlapping = jobPorts();
    worker.run(1, first);
    worker.run(2, overlapping);

    expect(await worker.result(2)).toStrictEqual({
      type: "result",
      jobId: 2,
      output: {
        type: "FailureOutput",
        error: "Commit worker received overlapping job",
      },
    });
    await overlapping.closed;
    running.resolve(NOTHING);
    await first.closed;
  });
});
