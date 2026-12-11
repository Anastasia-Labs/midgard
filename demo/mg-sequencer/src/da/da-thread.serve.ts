import { isDaError } from "@al-ft/midgard-da";
import type {
  DaBlobClient,
  DaBlobClientTransaction,
} from "@al-ft/midgard-da/blob-client";
import { Effect } from "effect";
import type { MessagePort } from "worker_threads";

import type {
  DaSealFailure,
  DaSealReply,
  DaSealRequest,
  DaThreadEnvelope,
  DaThreadRequest,
} from "./da-thread.messages.js";

/**
 * Gives `accept` every pending transaction in the order a commit round takes
 * them, a batch at a time, each accepted before the next is read; resolves
 * once the last was accepted. `accept` does not reject: a batch the client
 * refuses is logged.
 */
export type DaRestartFeed = (
  accept: (transactions: readonly DaBlobClientTransaction[]) => Promise<void>,
) => Promise<void>;

const logWarning = (message: string): void => {
  Effect.runSync(Effect.logWarning(message));
};

/**
 * What a failed seal tells its caller. A failure that is not a `DaError` is
 * the thread's own I/O failing (the block store, the blob files, the L1
 * read), which a later seal of the block can pass.
 */
const daSealFailure = (error: unknown): DaSealFailure =>
  isDaError(error)
    ? { code: error.code, message: error.message, retryable: error.retryable }
    : {
        code: "transport",
        message: error instanceof Error ? error.message : String(error),
        retryable: true,
      };

/**
 * Seals the blocks a commit worker posts on `port`. A port that closes (its
 * round is over, or its worker was killed) aborts the seals still in flight
 * on it; a later seal of the same block on another port takes the block's
 * stored manifest.
 */
const serveSealPort = (port: MessagePort, client: DaBlobClient): void => {
  const inFlight = new Map<number, AbortController>();
  const reply = (message: DaSealReply): void => {
    port.postMessage(message);
  };
  port.on("message", (request: DaSealRequest) => {
    if (request.type === "cancel") {
      inFlight.get(request.requestId)?.abort();
      return;
    }
    const { requestId } = request;
    const controller = new AbortController();
    inFlight.set(requestId, controller);
    void client
      .seal(request.block, controller.signal)
      .then(
        (proof) => reply({ type: "sealed", requestId, proof }),
        (error: unknown) =>
          reply({
            type: "seal_failed",
            requestId,
            failure: daSealFailure(error),
          }),
      )
      .finally(() => inFlight.delete(requestId));
  });
  port.once("close", () => {
    for (const controller of inFlight.values()) {
      controller.abort();
    }
  });
};

/**
 * Runs the restart feed, reports ready, then serves the main thread's
 * requests on `port` with `client`. Resolves once ready is posted; rejects
 * when the feed cannot read the pending transactions, and then serves
 * nothing.
 *
 * `accept` and `mark` reach the client in the order they arrive, each after
 * the one before has finished. A batch or mark the client refuses is logged
 * and the next goes on: the seal cuts every transaction of its block whether
 * or not the client saw it, so a lost batch costs an upload, never a block.
 * Requests posted while the feed runs wait in the port until it is done.
 *
 * A transaction the main thread accepted before a respawn may reach the
 * client twice, from the feed and from an `accept`. That needs no handling:
 * the client numbers a transaction given twice once, the seal drops a blob
 * that repeats a transaction another listed blob holds, and the seal cuts a
 * transaction the client never saw.
 */
export const serveDaThread = async (
  port: MessagePort,
  client: DaBlobClient,
  restartFeed: DaRestartFeed,
  onShutdown: () => Promise<void>,
): Promise<void> => {
  let applied: Promise<void> = Promise.resolve();
  let shuttingDown = false;
  const refused =
    (name: string) =>
    (error: unknown): void => {
      if (!shuttingDown) {
        logWarning(`DA thread: the client's ${name} failed: ${String(error)}`);
      }
    };
  await restartFeed((transactions) =>
    client.accept(transactions).catch(refused("accept")),
  );
  const post = (envelope: DaThreadEnvelope): void => {
    port.postMessage(envelope);
  };
  const apply = (name: string, work: () => Promise<void>): void => {
    applied = applied.then(work).catch(refused(name));
  };
  const shutdown = async (): Promise<void> => {
    shuttingDown = true;
    try {
      await client.stop();
      await applied;
    } catch (error) {
      logWarning(`DA thread: the client did not stop: ${String(error)}`);
    }
    try {
      await onShutdown();
    } finally {
      post({ type: "shutdown_ack" });
      port.close();
    }
  };
  port.on("message", (request: DaThreadRequest) => {
    if (shuttingDown) {
      return;
    }
    switch (request.type) {
      case "accept":
        apply("accept", () => client.accept(request.transactions));
        return;
      case "mark":
        apply("mark", () => client.mark());
        return;
      case "seal-port":
        serveSealPort(request.port, client);
        return;
      case "health":
        post({
          type: "health",
          requestId: request.requestId,
          health: client.health(),
        });
        return;
      case "shutdown":
        void shutdown();
        return;
    }
  });
  post({ type: "ready" });
};
