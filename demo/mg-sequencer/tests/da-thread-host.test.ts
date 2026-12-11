/**
 * The main thread's host of the DA thread (`src/da/da-thread.host.ts`), with
 * the worker spawn stubbed as `commit-worker-host.test.ts` stubs it.
 */
import { EventEmitter, once } from "node:events";
import type { MessagePort, TransferListItem } from "node:worker_threads";

import { describe, expect, it } from "vitest";

import { makeDaThreadHost } from "../src/da/da-thread.host.js";
import type {
  DaThreadEnvelope,
  DaThreadRequest,
} from "../src/da/da-thread.messages.js";
import type { SpawnWorker } from "../src/fibers/worker-lifecycle.js";
import { transaction, turns } from "./da-thread.test-support.js";

type StubThread = {
  readonly posted: {
    readonly request: DaThreadRequest;
    readonly transferList?: readonly TransferListItem[];
  }[];
  readonly events: string[];
  readonly emit: (event: "error" | "exit" | "message", value: unknown) => void;
  readonly reply: (envelope: DaThreadEnvelope) => void;
};

const stubSpawn = () => {
  const threads: StubThread[] = [];
  const spawnWorker: SpawnWorker = () => {
    const emitter = new EventEmitter();
    const events: string[] = [];
    const thread: StubThread = {
      posted: [],
      events,
      emit: (event, value) => emitter.emit(event, value),
      reply: (envelope) => emitter.emit("message", envelope),
    };
    threads.push(thread);
    const worker = {
      on: emitter.on.bind(emitter),
      off: emitter.off.bind(emitter),
      unref: () => undefined,
      postMessage: (
        request: DaThreadRequest,
        transferList?: readonly TransferListItem[],
      ) => {
        thread.posted.push({ request, transferList });
        events.push(request.type);
      },
      terminate: () => {
        events.push("terminate");
        queueMicrotask(() => emitter.emit("exit", 1));
        return Promise.resolve(1);
      },
    };
    return worker as unknown as ReturnType<SpawnWorker>;
  };
  const host = makeDaThreadHost({
    workerEntry: "unused",
    workerOptions: {},
    spawnWorker,
  });
  return { threads, host };
};

describe("the DA thread host", () => {
  it("starts when the thread reports ready", async () => {
    const { threads, host } = stubSpawn();
    const started = host.start();
    expect(threads).toHaveLength(1);
    threads[0]!.reply({ type: "ready" });

    await expect(started).resolves.toBeUndefined();
  });

  it("fails to start with the thread's start failure and ends the thread", async () => {
    const { threads, host } = stubSpawn();
    const started = host.start();
    threads[0]!.reply({
      type: "start_failed",
      message: "DA_BLOB_STORE_PATH is required for a committee-v1 node",
    });

    await expect(started).rejects.toMatchObject({
      _tag: "WorkerError",
      worker: "da-thread",
      message: expect.stringContaining(
        "DA_BLOB_STORE_PATH is required for a committee-v1 node",
      ),
    });
    expect(threads[0]!.events).toEqual(["terminate"]);
  });

  it("spawns a new thread on the call after the thread died, replays nothing to it, and keeps it when the dead one's exit comes late", async () => {
    const { threads, host } = stubSpawn();
    const [a, b] = [transaction(1), transaction(2)];
    host.accept([a]);
    const health = host.health();
    threads[0]!.emit("error", new Error("out of memory"));
    await expect(health).rejects.toMatchObject({ _tag: "WorkerError" });

    host.accept([b]);
    expect(threads).toHaveLength(2);
    threads[0]!.emit("exit", 1);
    host.mark();

    expect(threads).toHaveLength(2);
    expect(threads[1]!.posted.map(({ request }) => request)).toStrictEqual([
      { type: "accept", transactions: [b] },
      { type: "mark" },
    ]);
  });

  it("answers each health request with the thread's reply to it", async () => {
    const { threads, host } = stubSpawn();
    const first = host.health();
    const second = host.health();
    const ids = threads[0]!.posted.map(({ request }) =>
      request.type === "health" ? request.requestId : undefined,
    );
    const health = (outstandingBlobs: number) => ({
      outstandingBlobs,
      cuttingStopped: false,
      recoveryRounds: 0,
      firstHopPeers: [],
    });
    threads[0]!.reply({
      type: "health",
      requestId: ids[1]!,
      health: health(2),
    });
    threads[0]!.reply({
      type: "health",
      requestId: ids[0]!,
      health: health(1),
    });

    expect(await first).toStrictEqual(health(1));
    expect(await second).toStrictEqual(health(2));
  });

  it("hands the thread one end of a seal channel and returns the other", async () => {
    const { threads, host } = stubSpawn();
    const returned = host.sealPort();
    const [{ request, transferList }] = threads[0]!.posted;
    expect(request.type).toBe("seal-port");
    const handed = (request as { readonly port: MessagePort }).port;
    expect(transferList).toStrictEqual([handed]);

    const delivered = once(handed, "message");
    returned.postMessage("seal");
    expect(await delivered).toStrictEqual(["seal"]);
    handed.close();
    returned.close();
  });

  it("stops by asking for shutdown, terminating only after the acknowledgement, and spawns nothing after", async () => {
    const { threads, host } = stubSpawn();
    host.mark();
    const stopped = host.stop();
    await turns(3);
    expect(threads[0]!.events).toEqual(["mark", "shutdown"]);

    threads[0]!.reply({ type: "shutdown_ack" });
    await stopped;
    expect(threads[0]!.events).toEqual(["mark", "shutdown", "terminate"]);
    expect(() => host.accept([transaction(3)])).toThrow(
      "The DA thread host is stopped.",
    );
    await expect(host.start()).rejects.toThrow(
      "The DA thread host is stopped.",
    );
    expect(threads).toHaveLength(1);
  });
});
