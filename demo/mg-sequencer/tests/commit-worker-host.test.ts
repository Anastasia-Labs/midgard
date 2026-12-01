import { EventEmitter } from "node:events";

import { Effect, Exit, Fiber } from "effect";
import { describe, expect, it } from "vitest";

import { makeCommitWorkerHost } from "../src/fibers/block-commitment.run-commit-worker-in-thread.js";
import type { SpawnWorker } from "../src/fibers/worker-lifecycle.js";

const stubWarmWorker = (options: { readonly terminateResolves: boolean }) => {
  const instances: Array<{
    readonly emitter: EventEmitter;
    readonly posted: unknown[];
    readonly finishTermination: () => void;
  }> = [];
  const allPosted: unknown[] = [];
  const waiters: Array<(message: unknown) => void> = [];
  const calls = { spawn: 0, terminate: 0 };
  const spawnWorker: SpawnWorker = () => {
    calls.spawn += 1;
    const emitter = new EventEmitter();
    const posted: unknown[] = [];
    let finish: (code: number) => void = () => undefined;
    const terminated = new Promise<number>((resolve) => {
      finish = resolve;
    });
    const worker = {
      on: emitter.on.bind(emitter),
      once: emitter.once.bind(emitter),
      off: emitter.off.bind(emitter),
      ref: () => undefined,
      unref: () => undefined,
      postMessage: (message: unknown) => {
        posted.push(message);
        allPosted.push(message);
        const waiter = waiters.shift();
        if (waiter) waiter(message);
        if (
          typeof message === "object" &&
          message !== null &&
          (message as { readonly type?: unknown }).type === "shutdown" &&
          options.terminateResolves
        ) {
          queueMicrotask(() => emitter.emit("exit", 0));
        }
      },
      terminate: () => {
        calls.terminate += 1;
        if (options.terminateResolves) finish(1);
        return terminated;
      },
    };
    instances.push({
      emitter,
      posted,
      finishTermination: () => finish(1),
    });
    return worker as unknown as ReturnType<SpawnWorker>;
  };
  return {
    calls,
    instances,
    allPosted,
    get emitter() {
      return instances[instances.length - 1]!.emitter;
    },
    spawnWorker,
    waitForNextPost: (previousTotal: number) =>
      Effect.async<{ readonly type: string; readonly jobId: number }>(
        (resume) => {
          if (allPosted.length > previousTotal) {
            resume(
              Effect.succeed(
                allPosted[previousTotal] as {
                  readonly type: string;
                  readonly jobId: number;
                },
              ),
            );
            return;
          }
          const listener = (message: unknown) => {
            resume(
              Effect.succeed(
                message as { readonly type: string; readonly jobId: number },
              ),
            );
          };
          waiters.push(listener);
          return Effect.sync(() => {
            const index = waiters.indexOf(listener);
            if (index >= 0) waiters.splice(index, 1);
          });
        },
      ),
    finishTermination: () =>
      instances[instances.length - 1]!.finishTermination(),
  };
};

describe("warm commit worker host lifecycle", () => {
  it("reuses one warm worker across consecutive jobs, rejects mismatched/malformed replies, and respawns after failure", async () => {
    const stub = stubWarmWorker({ terminateResolves: true });
    const host = makeCommitWorkerHost({
      workerEntry: "unused",
      workerOptions: {},
      spawnWorker: stub.spawnWorker,
    });
    const releases = { count: 0 };
    const notices: string[] = [];

    const runOne = (payload: string) =>
      Effect.gen(function* () {
        const countBefore = stub.allPosted.length;
        const job = yield* Effect.fork(
          host.run<{ readonly done?: true; readonly notice?: string }, string>({
            input: { payload },
            takeOutput: (msg) => {
              if (msg.notice !== undefined) notices.push(msg.notice);
              return msg.done ? `ok:${payload}` : undefined;
            },
            releaseLedgerLease: async () => {
              releases.count += 1;
            },
            terminationWaitMs: 100,
          }),
        );
        const sent = yield* stub.waitForNextPost(countBefore);
        stub.emitter.emit("message", {
          type: "notice",
          jobId: sent.jobId,
          message: { notice: `n:${payload}` },
        });
        stub.emitter.emit("message", {
          type: "result",
          jobId: sent.jobId,
          output: { done: true },
        });
        return yield* Fiber.join(job);
      });

    expect([
      await Effect.runPromise(runOne("a")),
      await Effect.runPromise(runOne("b")),
    ]).toEqual(["ok:a", "ok:b"]);
    expect(notices).toEqual(["n:a", "n:b"]);
    expect(stub.calls.spawn).toBe(1);
    expect(stub.calls.terminate).toBe(0);
    expect(releases.count).toBe(0);

    // Mismatched jobId fails, recycles the worker, and releases its lease once.
    const mismatch = await Effect.runPromise(
      Effect.gen(function* () {
        const countBefore = stub.allPosted.length;
        const job = yield* Effect.fork(
          host.run<{ readonly done?: true }, string>({
            input: { payload: "mismatch" },
            takeOutput: (msg) => (msg.done ? "ok" : undefined),
            releaseLedgerLease: async () => {
              releases.count += 1;
            },
            terminationWaitMs: 100,
          }),
        );
        const sent = yield* stub.waitForNextPost(countBefore);
        stub.emitter.emit("message", {
          type: "result",
          jobId: sent.jobId + 99,
          output: { done: true },
        });
        return yield* Fiber.await(job);
      }),
    );
    expect(Exit.isFailure(mismatch)).toBe(true);
    expect(stub.calls.terminate).toBe(1);
    expect(releases.count).toBe(1);

    // Next job transparently respawns a fresh warm worker.
    expect(await Effect.runPromise(runOne("c"))).toBe("ok:c");
    expect(stub.calls.spawn).toBe(2);

    await host.close();
    const afterClose = await Effect.runPromiseExit(
      host.run<{ readonly done?: true }, string>({
        input: {},
        takeOutput: (msg) => (msg.done ? "ok" : undefined),
        releaseLedgerLease: async () => undefined,
      }),
    );
    expect(Exit.isFailure(afterClose)).toBe(true);
  });

  it("awaits in-flight crash termination if interrupted mid-teardown", async () => {
    const stub = stubWarmWorker({ terminateResolves: false });
    const host = makeCommitWorkerHost({
      workerEntry: "unused",
      workerOptions: {},
      spawnWorker: stub.spawnWorker,
    });
    const releases = { count: 0 };
    const result = await Effect.runPromise(
      Effect.gen(function* () {
        const job = yield* Effect.fork(
          host.run<{ readonly done?: true }, string>({
            input: {},
            takeOutput: (msg) => (msg.done ? "ok" : undefined),
            releaseLedgerLease: async () => {
              releases.count += 1;
            },
            terminationWaitMs: 100,
          }),
        );
        yield* stub.waitForNextPost(0);
        stub.emitter.emit("error", new Error("worker crash"));
        const startedAt = Date.now();
        yield* Fiber.interrupt(job);
        return Date.now() - startedAt;
      }),
    );
    expect(result).toBeGreaterThanOrEqual(80);
    expect(releases.count).toBe(0);
    stub.finishTermination();
    await new Promise((resolve) => setTimeout(resolve, 20));
    expect(releases.count).toBe(1);
  });
});
