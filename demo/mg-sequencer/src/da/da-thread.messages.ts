/**
 * The messages of the DA thread, which owns the sequencer's DA client for
 * the life of the node:
 *
 * - the main thread posts `DaThreadRequest` on the thread's port and hears
 *   `DaThreadEnvelope` back;
 * - a commit worker posts `DaSealRequest` on its round's seal port and hears
 *   `DaSealReply` back.
 *
 * Every field but the seal port (transferred) is plain data a structured
 * clone copies; transaction bytes are copied, so the sender keeps its own.
 */
import type { DaError } from "@al-ft/midgard-da";
import type {
  DaBlobClientBlock,
  DaBlobClientHealth,
  DaBlobClientProof,
  DaBlobClientTransaction,
} from "@al-ft/midgard-da/blob-client";
import type { MessagePort } from "worker_threads";

/** The main thread to the DA thread. `accept` and `mark` are applied in the
 * order they arrive; neither is answered. */
export type DaThreadRequest =
  | {
      readonly type: "accept";
      readonly transactions: readonly DaBlobClientTransaction[];
    }
  | { readonly type: "mark" }
  /** One end of a channel a commit worker seals a round's block over. */
  | { readonly type: "seal-port"; readonly port: MessagePort }
  | { readonly type: "health"; readonly requestId: number }
  | { readonly type: "shutdown" };

/** The DA thread to the main thread. */
export type DaThreadEnvelope =
  | { readonly type: "ready" }
  | {
      readonly type: "health";
      readonly requestId: number;
      readonly health: DaBlobClientHealth;
    }
  | { readonly type: "shutdown_ack" }
  /** The thread could not start; it serves nothing. */
  | { readonly type: "start_failed"; readonly message: string };

/** A commit worker to the DA thread, on a seal port. */
export type DaSealRequest =
  | {
      readonly type: "seal";
      readonly requestId: number;
      readonly block: DaBlobClientBlock;
    }
  /** The caller gave up on the seal `requestId`. */
  | { readonly type: "cancel"; readonly requestId: number };

/** The fields of a failed seal's `DaError` a caller decides on. */
export type DaSealFailure = Pick<DaError, "code" | "message" | "retryable">;

/** The DA thread to a commit worker, on a seal port. */
export type DaSealReply =
  | {
      readonly type: "sealed";
      readonly requestId: number;
      readonly proof: DaBlobClientProof;
    }
  | {
      readonly type: "seal_failed";
      readonly requestId: number;
      readonly failure: DaSealFailure;
    };
