import { randomBytes } from "node:crypto";

import {
  concatDaBlobs,
  DA_READER_REQUEST_LIMIT_MS,
  DA_SUSPECT_AFTER_MS,
  daBlobId,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { encodeDaManifestByHeaderResponse } from "@al-ft/midgard-core/da-messages";
import type {
  DaBlobResponse,
  DaManifestResponse,
  DaTimer,
} from "@al-ft/midgard-da/blob-net";
import { expect } from "vitest";

import type { RetainedDaPayloadVerifier } from "../../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { fetchDaBlobBlock } from "../../src/transition-trace/fetch.da-blob-block-fetch.js";

const FINGERPRINT = Buffer.alloc(28, 0xab);
export const NOT_FOUND = { status: "not_found" } as const;

/** The largest test logs 41 requests. A fetch that asks again forever, each
 * answer already settled, never yields to the event loop, so no test timeout
 * could fire; past this the harness throws into the fetch instead. */
const MAX_REQUESTS = 100;

export type Block = {
  readonly blobs: readonly Buffer[];
  readonly bytes: Buffer;
};

export const block = async (count: number): Promise<Block> => {
  const blobs = await Promise.all(
    Array.from({ length: count }, (_, index) =>
      encodeDaBlob(
        encodeDaEntryList([
          { kind: "transaction", tx: randomBytes(40 + index) },
        ]),
      ),
    ),
  );
  return { blobs, bytes: concatDaBlobs(blobs) };
};

/** A found manifest listing `blobs`, with each length as given. */
export const manifestOf = (
  blobs: readonly Buffer[],
  byteLength = (blob: Buffer) => blob.length,
): DaManifestResponse => {
  const manifest = {
    deploymentFingerprint: FINGERPRINT,
    header: Buffer.from("a block header"),
    blobs: blobs.map((blob) => ({
      blobId: daBlobId(blob),
      byteLength: byteLength(blob),
    })),
  };
  return {
    status: "found",
    manifest,
    bytes: encodeDaManifestByHeaderResponse({
      status: "found",
      value: manifest,
    }),
  };
};

const exactly =
  (bytes: Buffer): RetainedDaPayloadVerifier =>
  (payload) =>
    Promise.resolve(
      payload.equals(bytes)
        ? { ok: true }
        : { ok: false, reason: "not the requested block" },
    );

/** A clock the test moves. Only the fetch's two delays are expected. */
export const handClock = () => {
  let now = 0;
  const timers: { due: number; fire: () => void; done: boolean }[] = [];
  const waiters = new Set<() => void>();
  const changed = () => {
    for (const waiter of waiters) waiter();
  };
  const pending = () => timers.filter((entry) => !entry.done).length;
  const timer: DaTimer = (callback, delayMs) => {
    expect([DA_SUSPECT_AFTER_MS, DA_READER_REQUEST_LIMIT_MS]).toContain(
      delayMs,
    );
    const entry = { due: now + delayMs, fire: callback, done: false };
    timers.push(entry);
    changed();
    return () => {
      entry.done = true;
      changed();
    };
  };
  return {
    timer,
    pending,
    /** Moves the clock on, firing each timer that falls due, earliest
     * first. */
    advance: (ms: number) => {
      const until = now + ms;
      for (;;) {
        const due = timers.filter((entry) => !entry.done && entry.due <= until);
        if (due.length === 0) {
          break;
        }
        const next = due.reduce((first, entry) =>
          entry.due < first.due ? entry : first,
        );
        now = next.due;
        next.done = true;
        next.fire();
      }
      now = until;
    },
    /** Resolves once exactly `count` timers are set. */
    until: (count: number) =>
      new Promise<void>((resolve) => {
        const check = () => {
          if (pending() === count) {
            waiters.delete(check);
            resolve();
          }
        };
        waiters.add(check);
        check();
      }),
  };
};

/** Lets the fetch react to what the test did: the harness answers through
 * promises alone, so one turn of the event loop runs every reaction. */
export const turn = () =>
  new Promise<void>((resolve) => {
    setImmediate(resolve);
  });

/** "hold" leaves the request open until the test releases it; "deaf" does
 * too, and never answers once the request is aborted. */
type Reply<T> = T | "hold" | "deaf" | Error;
type Script = {
  readonly manifest?: Reply<DaManifestResponse>;
  readonly blob?: (index: number) => Reply<DaBlobResponse> | undefined;
};
type Sent = {
  readonly peerId: string;
  /** The blob's index in the block, -1 for one it does not hold;
   * `undefined` for the manifest. */
  readonly index: number | undefined;
  readonly signal: AbortSignal;
  settled: boolean;
  release?: (found: boolean) => void;
};

/** Peers that answer as scripted, a clock the test moves, and a log of every
 * request the fetch made. */
export const network = (target: Block, scripts: Record<string, Script>) => {
  const sent: Sent[] = [];
  const waiters = new Set<() => void>();
  const changed = () => {
    for (const waiter of waiters) waiter();
  };
  const clock = handClock();
  const isOpen = (entry: Sent) => !entry.settled && !entry.signal.aborted;
  // Thrown before any promise exists, so it escapes the fetch rather than
  // reading as a failed request.
  const guard = () => {
    if (sent.length >= MAX_REQUESTS) {
      throw new Error(`the fetch made ${MAX_REQUESTS.toString()} requests`);
    }
  };
  const send = async <T>(
    entry: Sent,
    reply: Reply<T>,
    found: T,
  ): Promise<T> => {
    const answer = new Promise<T>((resolve, reject) => {
      entry.signal.addEventListener(
        "abort",
        () => {
          if (reply !== "deaf") {
            reject(entry.signal.reason);
          }
          changed();
        },
        { once: true },
      );
      if (reply === "hold" || reply === "deaf") {
        entry.release = (ok) => {
          entry.release = undefined;
          resolve(ok ? found : (NOT_FOUND as T));
        };
      } else if (reply instanceof Error) {
        reject(reply);
      } else {
        resolve(reply);
      }
    });
    sent.push(entry);
    changed();
    try {
      return await answer;
    } finally {
      entry.settled = true;
      changed();
    }
  };
  const honest = manifestOf(target.blobs);
  return {
    sent,
    /** Requests open at a peer: sent, neither answered nor aborted. */
    open: (peerId: string, kind: "blob" | "any" = "any") =>
      sent.filter(
        (entry) =>
          entry.peerId === peerId &&
          isOpen(entry) &&
          (kind === "any" || entry.index !== undefined),
      ).length,
    held: () =>
      sent.filter((entry) => entry.release !== undefined && isOpen(entry)),
    until: (condition: () => boolean) =>
      new Promise<void>((resolve) => {
        const check = () => {
          if (condition()) {
            waiters.delete(check);
            resolve();
          }
        };
        waiters.add(check);
        check();
      }),
    advance: clock.advance,
    pendingTimers: clock.pending,
    fetch: (verifyPayload = exactly(target.bytes)) =>
      fetchDaBlobBlock({
        sourceId: "test",
        peers: Object.keys(scripts).map((peerId) => ({ peerId })),
        timer: clock.timer,
        verifyPayload,
        requestManifest: (peer, signal) => {
          guard();
          return send(
            { peerId: peer.peerId, index: undefined, signal, settled: false },
            scripts[peer.peerId].manifest ?? honest,
            honest,
          );
        },
        requestBlob: (peer, blobId, signal) => {
          guard();
          const index = target.blobs.findIndex((blob) =>
            daBlobId(blob).equals(blobId),
          );
          const blob = target.blobs[index] as Buffer | undefined;
          const found: DaBlobResponse =
            blob === undefined ? NOT_FOUND : { status: "found", blob };
          return send(
            { peerId: peer.peerId, index, signal, settled: false },
            scripts[peer.peerId].blob?.(index) ?? found,
            found,
          );
        },
      }),
  };
};

export type Network = ReturnType<typeof network>;

export const asked = (net: Network, peerId: string) =>
  net.sent
    .filter((entry) => entry.peerId === peerId && entry.index !== undefined)
    .map((entry) => entry.index);

/** Nothing the fetch started is still open, and no timer is set. */
export const expectEnded = (net: Network) => {
  expect(
    net.sent.filter((entry) => !entry.settled && !entry.signal.aborted),
  ).toEqual([]);
  expect(net.pendingTimers()).toBe(0);
};

export const releaseAll = (net: Network) => {
  for (const entry of net.held()) entry.release?.(true);
};

export const statuses = (
  result: Awaited<ReturnType<typeof fetchDaBlobBlock>>,
) =>
  result.attempts.map(
    (attempt) =>
      `${attempt.sourcePeerId} ${attempt.protocol} ${attempt.status}`,
  );
