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
  const request = (message: DaSealRequest): void => {
    port.postMessage(message);
  };
  port.on("message", (reply: DaSealReply) => {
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
          request({ type: "cancel", requestId });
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
      request({ type: "seal", requestId, block });
    });
  };
};

const portClosed = (): DaError =>
  new DaError("transport", "the DA thread's seal port closed", {
    retryable: true,
  });

const sealAborted = (): DaError =>
  new DaError("aborted", "the seal's caller aborted it");

/** The same port orders both streams before the seal of this round. */
export const daBlockStream = (
  port: MessagePort | undefined,
): CommitStream | undefined =>
  port === undefined
    ? undefined
    : {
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
