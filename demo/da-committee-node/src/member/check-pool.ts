import { existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath, pathToFileURL } from "node:url";
import { Worker } from "node:worker_threads";

import type {
  DaCommitmentV1,
  DaCommitmentV1Geometry,
} from "@al-ft/midgard-core/da-commitment";

import type { BlobCheckResult } from "../da/blob-check.js";
import type { CheckJob, CheckReply } from "./check-protocol.js";

/** Worker threads a member runs its blob checks and commitments on. */
export const MEMBER_CHECK_WORKERS = 4;

const CHECK_WORKER_FILE = "check-worker.js";

/**
 * The built check worker: beside this module in `dist/member/`, under
 * `member/` from a chunk at the root of `dist/`, or, when this module runs
 * from source, the package's built one.
 */
export const builtCheckWorkerEntry = (): URL => {
  const here = dirname(fileURLToPath(import.meta.url));
  const candidates = [
    join(here, CHECK_WORKER_FILE),
    join(here, "member", CHECK_WORKER_FILE),
    join(here, "..", "..", "dist", "member", CHECK_WORKER_FILE),
  ];
  const found = candidates.find((candidate) => existsSync(candidate));
  if (found === undefined) {
    throw new Error(`no built ${CHECK_WORKER_FILE} from ${here}`);
  }
  return pathToFileURL(found);
};

/** `bytes` if it owns its whole buffer, which can then be transferred; a
 * copy that does otherwise. */
const owned = (bytes: Uint8Array): Uint8Array =>
  bytes.buffer instanceof ArrayBuffer &&
  bytes.byteOffset === 0 &&
  bytes.byteLength === bytes.buffer.byteLength
    ? bytes
    : new Uint8Array(bytes);

type Open = {
  readonly resolve: (reply: CheckReply) => void;
  readonly reject: (error: Error) => void;
};

type Queued = {
  readonly job: CheckJob;
  readonly transfer: ArrayBuffer[];
};

/**
 * The member's check workers. Jobs wait in one queue in the order they came
 * and go to the first idle worker. A worker that throws, exits or reports a
 * failed job is a fault of the member: every open job rejects and
 * `onFailure` is called once. Closing terminates the workers.
 */
export class CheckPool {
  readonly #onFailure: (error: Error) => void;
  readonly #workers: Worker[] = [];
  readonly #idle: Worker[] = [];
  readonly #queue: Queued[] = [];
  readonly #open = new Map<number, Open>();
  #nextId = 0;
  #closed = false;

  constructor(entry: URL, onFailure: (error: Error) => void) {
    this.#onFailure = onFailure;
    for (let index = 0; index < MEMBER_CHECK_WORKERS; index += 1) {
      // Workers load the built packages, whatever conditions this process
      // was started with.
      const worker = new Worker(entry, { execArgv: [] });
      worker.on("message", (reply: CheckReply) => {
        this.#answered(worker, reply);
      });
      worker.on("error", (error) => {
        this.#fail(error);
      });
      worker.on("exit", (code) => {
        this.#fail(new Error(`check worker exited with code ${String(code)}`));
      });
      this.#workers.push(worker);
      this.#idle.push(worker);
    }
  }

  /** The blob's leaves and sums, or `undefined` when it breaks a per-blob
   * rule. `blob` is transferred when it owns its whole buffer: it is
   * unusable after the call. */
  async checkBlob(blob: Uint8Array): Promise<BlobCheckResult | undefined> {
    const bytes = owned(blob);
    const reply = await this.#run(
      { id: this.#nextId++, kind: "blob", blob: bytes },
      [bytes.buffer as ArrayBuffer],
    );
    return reply.kind === "passed" ? reply.result : undefined;
  }

  /** `CommitmentV1` over `blobs` in order, and its CBOR. The blobs are
   * transferred as `checkBlob` transfers one. */
  async commitment(input: {
    readonly deploymentIdentity: string;
    readonly headerHash: string;
    readonly blobs: readonly Uint8Array[];
    readonly geometry: DaCommitmentV1Geometry;
  }): Promise<{ readonly commitment: DaCommitmentV1; readonly cbor: Buffer }> {
    const blobs = input.blobs.map(owned);
    const reply = await this.#run(
      { ...input, id: this.#nextId++, kind: "commitment", blobs },
      blobs.map((blob) => blob.buffer as ArrayBuffer),
    );
    if (reply.kind !== "committed") {
      throw new Error(`unexpected ${reply.kind} reply to a commitment`);
    }
    return { commitment: reply.commitment, cbor: Buffer.from(reply.cbor) };
  }

  /** Terminates the workers; open jobs reject. */
  async close(): Promise<void> {
    if (this.#closed) {
      return;
    }
    this.#closed = true;
    this.#rejectOpen(new Error("the check pool is closed"));
    await Promise.all(this.#workers.map((worker) => worker.terminate()));
  }

  #run(job: CheckJob, transfer: ArrayBuffer[]): Promise<CheckReply> {
    if (this.#closed) {
      return Promise.reject(new Error("the check pool is closed"));
    }
    const reply = new Promise<CheckReply>((resolve, reject) => {
      this.#open.set(job.id, { resolve, reject });
    });
    this.#queue.push({ job, transfer });
    this.#dispatch();
    return reply;
  }

  #dispatch(): void {
    for (;;) {
      const worker = this.#idle.at(-1);
      const next = this.#queue[0];
      if (worker === undefined || next === undefined) {
        return;
      }
      this.#idle.pop();
      this.#queue.shift();
      worker.postMessage(next.job, next.transfer);
    }
  }

  #answered(worker: Worker, reply: CheckReply): void {
    if (this.#closed) {
      return;
    }
    if (reply.kind === "failed") {
      this.#fail(reply.error);
      return;
    }
    const open = this.#open.get(reply.id);
    this.#open.delete(reply.id);
    this.#idle.push(worker);
    this.#dispatch();
    open?.resolve(reply);
  }

  #fail(error: Error): void {
    if (this.#closed) {
      return;
    }
    this.#closed = true;
    this.#rejectOpen(error);
    for (const worker of this.#workers) {
      void worker.terminate();
    }
    this.#onFailure(error);
  }

  #rejectOpen(error: Error): void {
    const open = [...this.#open.values()];
    this.#open.clear();
    this.#queue.length = 0;
    for (const job of open) {
      job.reject(error);
    }
  }
}
