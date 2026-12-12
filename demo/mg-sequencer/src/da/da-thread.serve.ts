import { isDaError } from "@al-ft/midgard-da";
import type { DaBlobClient } from "@al-ft/midgard-da/blob-client";
import { Effect } from "effect";
import { isMarkedAsUntransferable, type MessagePort } from "worker_threads";

import { unpackSealBlock } from "./da-thread.block.js";
import type {
  DaFetchBlock,
  DaFetchReply,
  DaFetchRequest,
  DaSealFailure,
  DaSealReply,
  DaSealRequest,
  DaThreadEnvelope,
  DaThreadRequest,
} from "./da-thread.messages.js";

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
const serveSealPort = (
  port: MessagePort,
  client: DaBlobClient,
  selection: { owner?: MessagePort },
  fetchBlock?: DaFetchBlock,
): void => {
  // A seal always has the complete block. A missed early offer costs an
  // upload and must not fail the round or let later batches overtake it.
  let offered = Promise.resolve();
  let started = false;
  const discard = () => {
    delete selection.owner;
    void client
      .discardSelection()
      .catch((error: unknown) =>
        logWarning(`DA thread: discarding offers failed: ${String(error)}`),
      );
  };
  const inFlight = new Map<number, AbortController>();
  const reply = (message: DaSealReply): void => {
    port.postMessage(message);
  };
  port.on("message", (request: DaSealRequest | DaFetchRequest) => {
    if (
      request.type === "selected" ||
      request.type === "trace" ||
      request.type === "next_block"
    ) {
      if (!started) {
        // A replacement port can start before the old close event arrives.
        if (selection.owner !== undefined) discard();
        selection.owner = port;
        started = true;
      }
      offered = offered
        .then(async () => {
          if (selection.owner !== port) return;
          if (request.type === "next_block") return client.advanceSelection();
          if (request.type === "trace")
            return client.trace(request.entries, request.final);
          if (request.transactions.length > 0)
            await client.accept(request.transactions);
          if (selection.owner === port && request.final) await client.mark();
        })
        .catch((error: unknown) =>
          logWarning(
            `DA thread: ${request.type} offer failed: ${String(error)}`,
          ),
        );
      return;
    }
    if (request.type === "transaction_cuts") {
      void offered.then(() =>
        reply({ type: "transaction_cuts", cuts: client.transactionCuts() }),
      );
      return;
    }
    if (request.type === "fetch") {
      const send = (message: DaFetchReply) => port.postMessage(message);
      if (!fetchBlock)
        send({ type: "fetch_failed", message: "reader unavailable" });
      else
        void fetchBlock(request).then(
          (bytes) => {
            // The reader concatenates a fresh block. Hand it to the caller
            // without cloning a full block. Never detach a pooled slab.
            const buffer = bytes.buffer;
            const owned =
              buffer instanceof ArrayBuffer &&
              bytes.length === buffer.byteLength &&
              !isMarkedAsUntransferable(buffer)
                ? buffer
                : new Uint8Array(bytes).buffer;
            const fetched: DaFetchReply = {
              type: "fetched",
              bytes: new Uint8Array(owned),
            };
            port.postMessage(fetched, [owned]);
          },
          (error: unknown) =>
            send({ type: "fetch_failed", message: String(error) }),
        );
      return;
    }
    if (request.type === "cancel") {
      inFlight.get(request.requestId)?.abort();
      return;
    }
    const { requestId } = request;
    const controller = new AbortController();
    inFlight.set(requestId, controller);
    void offered
      .then(() =>
        client.seal(unpackSealBlock(request.block), controller.signal),
      )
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
    if (selection.owner === port) discard();
    for (const controller of inFlight.values()) {
      controller.abort();
    }
  });
};

export const serveDaThread = async (
  port: MessagePort,
  client: DaBlobClient,
  onShutdown: () => Promise<void>,
  fetchBlock?: DaFetchBlock,
): Promise<void> => {
  let shuttingDown = false;
  const selection: { owner?: MessagePort } = {};
  const post = (envelope: DaThreadEnvelope): void => {
    port.postMessage(envelope);
  };
  const shutdown = async (): Promise<void> => {
    shuttingDown = true;
    try {
      await client.stop();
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
      case "seal-port":
        serveSealPort(request.port, client, selection, fetchBlock);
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
