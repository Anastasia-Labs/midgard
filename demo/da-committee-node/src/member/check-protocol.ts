import type {
  DaCommitmentV1,
  DaCommitmentV1Geometry,
} from "@al-ft/midgard-core/da-commitment";

import type { BlobCheckResult } from "../da/blob-check.js";

/** What a check worker is asked for. Every byte array in a job is
 * transferred to the worker, so each owns its whole `ArrayBuffer`. */
export type CheckJob =
  | { readonly id: number; readonly kind: "blob"; readonly blob: Uint8Array }
  | {
      readonly id: number;
      readonly kind: "commitment";
      readonly deploymentIdentity: string;
      readonly headerHash: string;
      readonly blobs: readonly Uint8Array[];
      readonly geometry: DaCommitmentV1Geometry;
    };

/**
 * A check worker's answer to the job with the same id. A passed blob's six
 * requests are transferred back; the rest is copied. `refused` is a blob
 * that breaks a per-blob rule; `failed` is anything else the job threw.
 */
export type CheckReply =
  | {
      readonly id: number;
      readonly kind: "passed";
      readonly result: BlobCheckResult;
    }
  | { readonly id: number; readonly kind: "refused" }
  | {
      readonly id: number;
      readonly kind: "committed";
      readonly commitment: DaCommitmentV1;
      readonly cbor: Uint8Array;
    }
  | { readonly id: number; readonly kind: "failed"; readonly error: Error };
