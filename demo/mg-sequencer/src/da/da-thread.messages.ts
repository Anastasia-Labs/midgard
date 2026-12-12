/**
 * The messages of the DA thread, which owns the sequencer's DA client for
 * the life of the node:
 *
 * - the main thread posts `DaThreadRequest` on the thread's port and hears
 *   `DaThreadEnvelope` back;
 * - a commit worker posts `DaSealRequest` on its round's seal port and hears
 *   `DaSealReply` back.
 *
 * The seal port and fetched blocks transfer ownership. Streamed transactions
 * and traces are copied because the commit worker still needs its own bytes.
 */
import type { DaEntry } from "@al-ft/midgard-core/da-blob";
import type { DaError } from "@al-ft/midgard-da";
import type {
  DaBlobClientHealth,
  DaBlobClientProof,
  DaBlobClientTransaction,
  DaTransactionCut,
} from "@al-ft/midgard-da/blob-client";
import type { MessagePort } from "worker_threads";

import type { PackedSealBlock } from "./da-thread.block.js";

/** The main thread to the DA thread. */
export type DaThreadRequest =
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
  | { readonly type: "next_block" }
  | { readonly type: "transaction_cuts" }
  | {
      readonly type: "selected";
      readonly transactions: readonly DaBlobClientTransaction[];
      readonly final: boolean;
    }
  | {
      readonly type: "trace";
      readonly entries: readonly DaEntry[];
      readonly final: boolean;
    }
  | {
      readonly type: "seal";
      readonly requestId: number;
      readonly block: PackedSealBlock;
    }
  /** The caller gave up on the seal `requestId`. */
  | { readonly type: "cancel"; readonly requestId: number };

/** The fields of a failed seal's `DaError` a caller decides on. */
export type DaSealFailure = Pick<DaError, "code" | "message" | "retryable">;

/** The DA thread to a commit worker, on a seal port. */
export type DaSealReply =
  | {
      readonly type: "transaction_cuts";
      readonly cuts: readonly DaTransactionCut[];
    }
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

/** A foreign import shares the producer's authenticated committee connections. */
export type DaFetchRequest = Readonly<{
  type: "fetch";
  headerHash: string;
  daCommitment: string;
  availabilityChallenge:
    | import("@al-ft/midgard-sdk/core").DaAvailabilityChallengeStatus
    | null;
  authority: import("@al-ft/midgard-sdk/da").DaPayloadAvailabilityAuthority;
}>;
export type DaFetchReply =
  | { readonly type: "fetched"; readonly bytes: Uint8Array }
  | { readonly type: "fetch_failed"; readonly message: string };
/** The caller takes ownership of the returned block bytes. */
export type DaFetchBlock = (request: DaFetchRequest) => Promise<Buffer>;
