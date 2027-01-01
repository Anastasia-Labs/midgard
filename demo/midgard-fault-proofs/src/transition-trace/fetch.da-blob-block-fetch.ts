import {
  concatDaBlobs,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_READER_REQUEST_LIMIT_MS,
  DA_SUSPECT_AFTER_MS,
  DaBlobProtocol,
  DaWireError,
} from "@al-ft/midgard-core/da-blob";
import type { DaBlockManifest } from "@al-ft/midgard-core/da-messages";
import type {
  DaBlobResponse,
  DaManifestResponse,
  DaTimer,
} from "@al-ft/midgard-da/blob-net";

import {
  admitRetainedDaProvenance,
  type RetainedDaFetchAttempt,
  type RetainedDaFetchAttemptStatus,
  type RetainedDaLibp2pPeer,
  type RetainedDaPayloadSourceResult,
  type RetainedDaPayloadVerifier,
} from "./fetch.admit-retained-da-provenance.js";

/** One block fetch, with the two requests it makes passed in. */
export type DaBlobBlockFetch = {
  readonly sourceId: string;
  readonly peers: readonly RetainedDaLibp2pPeer[];
  readonly requestManifest: (
    peer: RetainedDaLibp2pPeer,
    signal: AbortSignal,
  ) => Promise<DaManifestResponse>;
  readonly requestBlob: (
    peer: RetainedDaLibp2pPeer,
    blobId: Uint8Array,
    signal: AbortSignal,
  ) => Promise<DaBlobResponse>;
  readonly timer: DaTimer;
  readonly verifyPayload?: RetainedDaPayloadVerifier;
};

type Protocol =
  | typeof DaBlobProtocol.manifestByHeader
  | typeof DaBlobProtocol.blobById;

type Peer = {
  readonly peer: RetainedDaLibp2pPeer;
  /** Requests open at the peer, both protocols together. */
  open: number;
  suspect: boolean;
};

/** Everything asked for one thing: the block's manifest, or one blob. */
type Job = {
  readonly protocol: Protocol;
  readonly subject: string;
  readonly tried: Set<Peer>;
  readonly open: Set<Request>;
};

/** Live until it ends, slow once it has been open for the suspect limit.
 * Its controller aborts it alone. */
type Request = {
  readonly peer: Peer;
  readonly job: Job;
  readonly controller: AbortController;
  state: "live" | "slow";
  cancelTimers: readonly (() => void)[];
};

type Missing =
  | { readonly status: "not_found" }
  | { readonly status: "wrong_bytes" };
type Failed = { readonly status: "failed"; readonly error: unknown };

type FoundManifest = {
  readonly peer: Peer;
  readonly manifest: DaBlockManifest;
  readonly bytes: Buffer;
};

const failure = (
  subject: string,
  outcome: Missing | Failed,
): [RetainedDaFetchAttemptStatus, string] => {
  switch (outcome.status) {
    case "not_found":
      return ["not_found", `${subject}: not found`];
    case "wrong_bytes":
      return ["invalid_content", `${subject}: wrong bytes`];
    case "failed":
      return [
        outcome.error instanceof Error && outcome.error.name === "TimeoutError"
          ? "timeout"
          : "transport_error",
        `${subject}: ${
          outcome.error instanceof Error
            ? outcome.error.message
            : String(outcome.error)
        }`,
      ];
  }
};

/**
 * Fetches a block's bytes: the manifest from every peer at once, then the
 * blobs of one manifest at a time, spread over the peers, until the bytes
 * built from a manifest pass `verifyPayload`. A manifest whose blobs cannot
 * all be had, or whose bytes are refused, gives way to the next peer's,
 * unless its bytes are the same as one already tried. A request is waited
 * for until it has been open for the reader's request limit. Every request
 * still open when it returns is aborted, and no timer is left set.
 */
export const fetchDaBlobBlock = async (
  args: DaBlobBlockFetch,
): Promise<RetainedDaPayloadSourceResult> => {
  const { sourceId, timer } = args;
  const peers: Peer[] = args.peers.map((peer) => ({
    peer,
    open: 0,
    suspect: false,
  }));
  const attempts: RetainedDaFetchAttempt[] = [];
  let wakeLoop: (() => void) | undefined;
  const wake = () => {
    wakeLoop?.();
    wakeLoop = undefined;
  };
  const changed = () =>
    new Promise<void>((resolve) => {
      wakeLoop = resolve;
    });

  const report = (
    peer: Peer,
    protocol: Protocol,
    status: RetainedDaFetchAttemptStatus,
    detail: string,
  ) => {
    attempts.push({
      sourceId,
      sourcePeerId: peer.peer.peerId,
      protocol,
      status,
      detail,
    });
  };
  const newJob = (protocol: Protocol, subject: string): Job => ({
    protocol,
    subject,
    tried: new Set(),
    open: new Set(),
  });
  const end = (request: Request) => {
    request.job.open.delete(request);
    request.peer.open -= 1;
    for (const cancel of request.cancelTimers) {
      cancel();
    }
  };
  const abort = (request: Request) => {
    end(request);
    request.controller.abort();
  };
  const endJob = (job: Job) => {
    for (const request of job.open) abort(request);
  };
  const isLive = (job: Job): boolean => {
    for (const request of job.open) {
      if (request.state === "live") return true;
    }
    return false;
  };

  /** Asks `peer`. A request that fails, or is still open after the suspect
   * limit, makes the peer suspect and reports one attempt; one that finds
   * within the limit clears the mark. One still open at the reader's
   * request limit is aborted, with no second attempt. */
  const ask = <Found extends { readonly status: "found" }>(
    job: Job,
    peer: Peer,
    send: (signal: AbortSignal) => Promise<Found | Missing>,
    onFound: (found: Found) => void,
  ) => {
    const request: Request = {
      peer,
      job,
      controller: new AbortController(),
      state: "live",
      cancelTimers: [],
    };
    job.tried.add(peer);
    job.open.add(request);
    peer.open += 1;
    request.cancelTimers = [
      timer(() => {
        request.state = "slow";
        peer.suspect = true;
        report(
          peer,
          job.protocol,
          "timeout",
          `${job.subject}: open for ${DA_SUSPECT_AFTER_MS.toString()} ms`,
        );
        wake();
      }, DA_SUSPECT_AFTER_MS),
      timer(() => {
        abort(request);
        wake();
      }, DA_READER_REQUEST_LIMIT_MS),
    ];
    const settle = (outcome: Found | Missing | Failed) => {
      // Aborted by the fetch, its job over or its limit passed: nothing to
      // report.
      if (!job.open.has(request)) {
        return;
      }
      end(request);
      const live = request.state === "live";
      if (outcome.status === "found") {
        if (live) {
          peer.suspect = false;
        }
        onFound(outcome);
      } else {
        peer.suspect = true;
        if (live) {
          report(peer, job.protocol, ...failure(job.subject, outcome));
        }
      }
      wake();
    };
    send(request.controller.signal).then(settle, (error: unknown) => {
      settle({ status: "failed", error });
    });
  };

  /** The untried peer to ask next for a job: not suspect if any such is
   * left, then the fewest open requests, then the earliest listed. A job
   * tried everywhere waits while a request for it is open. */
  const pick = (job: Job): Peer | "wait" | "exhausted" => {
    let best: Peer | undefined;
    for (const peer of peers) {
      if (job.tried.has(peer)) continue;
      if (
        best === undefined ||
        (best.suspect && !peer.suspect) ||
        (best.suspect === peer.suspect && peer.open < best.open)
      ) {
        best = peer;
      }
    }
    if (best === undefined) return job.open.size > 0 ? "wait" : "exhausted";
    // Wait for a free slot before falling back to a suspect peer.
    return best.open < DA_PEER_MAX_REQUESTS_IN_FLIGHT ? best : "wait";
  };

  const manifests: FoundManifest[] = [];
  const manifestJob = newJob(DaBlobProtocol.manifestByHeader, "manifest");
  const tried: Buffer[] = [];

  const nextManifest = async (): Promise<FoundManifest | undefined> => {
    for (;;) {
      const found = manifests.shift();
      if (found !== undefined) {
        if (!tried.some((bytes) => bytes.equals(found.bytes))) {
          return found;
        }
        continue;
      }
      if (manifestJob.open.size === 0) {
        return undefined;
      }
      await changed();
    }
  };

  /** The block's bytes built from one manifest, or `undefined` when a blob
   * it lists cannot be had or the blobs do not make block bytes. */
  const fetchBlobs = async (
    from: FoundManifest,
  ): Promise<Buffer | undefined> => {
    const blobs = new Array<Buffer>(from.manifest.blobs.length);
    const pending = new Set(
      from.manifest.blobs.map(({ blobId, byteLength }, index) => ({
        index,
        blobId,
        byteLength,
        job: newJob(
          DaBlobProtocol.blobById,
          `blob ${Buffer.from(blobId).toString("hex")}`,
        ),
      })),
    );
    let refused: string | undefined;
    const refuse = (detail: string) => {
      report(
        from.peer,
        DaBlobProtocol.manifestByHeader,
        "invalid_content",
        detail,
      );
      return undefined;
    };
    try {
      for (;;) {
        if (refused !== undefined) {
          return refuse(refused);
        }
        if (pending.size === 0) {
          try {
            return concatDaBlobs(blobs);
          } catch (error) {
            if (!(error instanceof DaWireError)) {
              throw error;
            }
            return refuse(`blobs do not make block bytes: ${error.message}`);
          }
        }
        for (const item of pending) {
          if (isLive(item.job)) continue;
          const peer = pick(item.job);
          if (peer === "exhausted") {
            return undefined;
          }
          if (peer === "wait") {
            continue;
          }
          ask(
            item.job,
            peer,
            (signal) => args.requestBlob(peer.peer, item.blobId, signal),
            ({ blob }) => {
              endJob(item.job);
              // The manifest bounds the block's bytes only if each blob is
              // the length it declares.
              if (blob.length !== item.byteLength) {
                refused ??= `${item.job.subject} is ${blob.length.toString()} bytes, the manifest says ${item.byteLength.toString()}`;
                return;
              }
              blobs[item.index] = blob;
              pending.delete(item);
            },
          );
        }
        // An item still without its blob has a request open, or waits for a
        // peer whose slots are held by open requests; each of those ends by
        // its answer or its limit, and wakes this loop.
        await changed();
      }
    } finally {
      for (const item of pending) {
        endJob(item.job);
      }
    }
  };

  try {
    for (const peer of peers) {
      ask(
        manifestJob,
        peer,
        (signal) => args.requestManifest(peer.peer, signal),
        ({ manifest, bytes }) => {
          manifests.push({ peer, manifest, bytes });
        },
      );
    }
    for (;;) {
      const from = await nextManifest();
      if (from === undefined) {
        return { ok: false, sourceId, attempts };
      }
      tried.push(from.bytes);
      const block = await fetchBlobs(from);
      if (block === undefined) {
        continue;
      }
      // Outside any catch that classifies peer failures: a verifier fault is
      // not a peer failure.
      const verdict = await args.verifyPayload?.(block);
      if (verdict?.ok === false) {
        report(
          from.peer,
          DaBlobProtocol.manifestByHeader,
          "failed_verification",
          verdict.reason,
        );
        continue;
      }
      return {
        ok: true,
        provenance: admitRetainedDaProvenance(sourceId, from.peer.peer.peerId),
        sourceId,
        sourcePeerId: from.peer.peer.peerId,
        payloadEnvelopeCbor: block,
        attempts,
      };
    }
  } finally {
    endJob(manifestJob);
  }
};
