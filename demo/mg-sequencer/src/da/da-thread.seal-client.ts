import { DaError } from "@al-ft/midgard-da";
import type {
  DaBlobClient,
  DaBlobClientProof,
} from "@al-ft/midgard-da/blob-client";
import type { MessagePort } from "worker_threads";

import type { CommitStream } from "../mpf/process-config.js";
import {
  pairedTraceEntries,
  selectedDaTransactions,
} from "../workers/utils/commit-da-entries.js";
import { packSealBlock } from "./da-thread.block.js";
import type { DaSealReply, DaSealRequest } from "./da-thread.messages.js";

type PendingSeal = {
  readonly resolve: (proof: DaBlobClientProof) => void;
  readonly reject: (error: DaError) => void;
};

/**
 * Seals blocks through the DA thread over `port`, one end of a channel the
 * main thread made with the DA host's `sealPort()`. A seal settles when the
 * thread answers; it waits no longer than the DA client's own deadline.
 * The port closing (the DA thread stopped or died) fails every seal still
 * waiting as retryable; a caller's abort fails its own seal and tells the
 * thread to stop working on it.
 */
export const daSealClient = (port: MessagePort): DaBlobClient["seal"] => {
  const pending = new Map<number, PendingSeal>();
  let nextRequestId = 0;
  let closed = false;
  port.on("message", (reply: DaSealReply) => {
    if (reply.type === "transaction_cuts") return;
    const seal = pending.get(reply.requestId);
    // A seal its caller aborted is no longer waiting.
    if (seal === undefined) {
      return;
    }
    pending.delete(reply.requestId);
    if (reply.type === "sealed") {
      seal.resolve(reply.proof);
    } else {
      seal.reject(
        new DaError(reply.failure.code, reply.failure.message, {
          retryable: reply.failure.retryable,
        }),
      );
    }
  });
  port.once("close", () => {
    closed = true;
    for (const seal of pending.values()) {
      seal.reject(portClosed());
    }
    pending.clear();
  });
  return (block, signal) => {
    if (closed) {
      return Promise.reject(portClosed());
    }
    if (signal?.aborted === true) {
      return Promise.reject(sealAborted());
    }
    const requestId = nextRequestId;
    nextRequestId += 1;
    return new Promise<DaBlobClientProof>((resolve, reject) => {
      const onAbort = (): void => {
        if (pending.delete(requestId)) {
          port.postMessage({
            type: "cancel",
            requestId,
          } satisfies DaSealRequest);
          reject(sealAborted());
        }
      };
      const settle =
        <T>(finish: (value: T) => void) =>
        (value: T): void => {
          signal?.removeEventListener("abort", onAbort);
          finish(value);
        };
      pending.set(requestId, {
        resolve: settle(resolve),
        reject: settle(reject),
      });
      signal?.addEventListener("abort", onAbort, { once: true });
      const packed = packSealBlock(block);
      port.postMessage(
        { type: "seal", requestId, block: packed } satisfies DaSealRequest,
        [packed.bytes.buffer, packed.ends.buffer],
      );
    });
  };
};

const portClosed = (): DaError =>
  new DaError("transport", "the DA thread's seal port closed", {
    retryable: true,
  });

const sealAborted = (): DaError =>
  new DaError("aborted", "the seal's caller aborted it");

export type DaBlockStream = Required<CommitStream> & {
  readonly nextBlock: () => void;
};

/** One port orders all selections before the seals for this append. */
export const daBlockStream = (
  port: MessagePort | undefined,
): DaBlockStream | undefined => {
  if (port === undefined) return undefined;
  // One stream per commit round. A lost offer or port earns no compression
  // credit. The seal itself still reports a closed port as a transport error.
  let closed = false;
  let report:
    | ((cuts: ReturnType<DaBlobClient["transactionCuts"]>) => void)
    | undefined;
  port.once("close", () => {
    closed = true;
    report?.([]);
  });
  return {
    nextBlock: () =>
      port.postMessage({ type: "next_block" } satisfies DaSealRequest),
    transactionCuts: () =>
      closed
        ? Promise.resolve([])
        : new Promise((resolve) => {
            report = resolve;
            port.once("message", (reply: DaSealReply) => {
              resolve(reply.type === "transaction_cuts" ? reply.cuts : []);
              report = undefined;
            });
            port.postMessage({
              type: "transaction_cuts",
            } satisfies DaSealRequest);
          }),
    selected: (rows, final) =>
      port.postMessage({
        type: "selected",
        transactions: selectedDaTransactions(rows),
        final,
      } satisfies DaSealRequest),
    trace: (steps, events, final) =>
      port.postMessage({
        type: "trace",
        entries: pairedTraceEntries(steps, events),
        final,
      } satisfies DaSealRequest),
  };
};
