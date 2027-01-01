import { setImmediate } from "node:timers/promises";

import {
  decodeSoftFeedBatchFromEnvelope,
  decodeSoftFeedEnvelope,
  dropSoftFeedPrefix,
  prepareSoftFeedTxsPayload,
  signSoftFeedHead,
  signSoftFeedRejections,
  signSoftFeedWire,
  SOFT_FEED_HEAD_INTERVAL_MS,
  SOFT_FEED_MAX_REJECTIONS_PER_NOTICE,
  SOFT_FEED_SEQUENCE_RANGE,
  softFeedGossipTopic,
  type SoftFeedHeadState,
  type SoftFeedRejection,
  type SoftFeedReplay,
  type SoftFeedTxDelta,
} from "@al-ft/midgard-core/soft-feed";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import type { DaLocalSigner } from "../da/local-signers.js";
import { type MempoolCursor, readPendingPage } from "../database/mempool.js";
import type { AcceptedTx } from "../database/mempool-accept.js";
import { admissionDelta } from "../services/working-ledger-recompute.pending-txs.js";
import { recordSoftFeedStreamRestart } from "./metrics.js";
import {
  createSoftFeedPublisher,
  DEFAULT_SOFT_FEED_MAX_BATCH_TXS,
  type SoftFeedPublisherOptions,
} from "./publisher.js";
import { startSoftFeedRelayPublisherTransport } from "./relay-transport.js";

const softDelta = (
  txId: Buffer,
  txCbor: Buffer,
  delta: {
    spent: readonly Buffer[];
    produced: readonly { outref: Buffer; output: Buffer }[];
  },
): SoftFeedTxDelta => ({
  txId,
  txCbor,
  spentOutRefs: delta.spent,
  producedOutputs: delta.produced.map(({ outref, output }) => ({
    outRef: outref,
    outputCbor: output,
  })),
});

const acceptedDelta = ({ tx }: AcceptedTx) => softDelta(tx.txId, tx.txCbor, tx);

// Half of what the publisher queues before it drops a batch.
const MAX_HELD_TXS = 16 * DEFAULT_SOFT_FEED_MAX_BATCH_TXS;

// Admission announces at most one notice per interval, so that a flood of
// refusals leaves the bandwidth to accepted transactions. Beyond it a refusal
// is not announced, and a node answers `not_found` for that transaction.
const ADMISSION_REJECTION_INTERVAL_MS = 1_000;

/** What a move to another parent, or a rebuild on the same one, comes with. */
export type SoftFeedRestart = {
  /** Transactions the landing takes from the front of the stream, when it
   * changes nothing else. */
  readonly ownPrefix?: number;
  /** Accepted transactions that are now refused. */
  readonly dropped?: readonly SoftFeedRejection[];
};

/** Rebuild the soft feed in the same pending order as the commit worker. */
export const pendingSoftPage = (after?: MempoolCursor) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const { rows, lastCursor } = yield* readPendingPage<
      Parameters<typeof admissionDelta>[0] & { tx: Buffer }
    >(
      sql,
      (
        page,
      ) => sql`SELECT p.*, p.time_stamp_tz::text AS stamp, d.spent_cbor, d.produced_cbor
        FROM ${page} p LEFT JOIN mempool_tx_deltas d USING (tx_id)`,
      DEFAULT_SOFT_FEED_MAX_BATCH_TXS,
      after,
    );
    const txs: SoftFeedTxDelta[] = [];
    for (const row of rows) {
      const delta = yield* admissionDelta(row);
      if (!delta)
        return yield* Effect.fail(
          new Error("Cannot recover pending soft transaction"),
        );
      txs.push(softDelta(row.tx_id, row.tx, delta));
    }
    return { txs, lastCursor };
  });

/**
 * Rebuild from the pool on startup, discontinuities and non-prefix landings. Admission
 * never waits on disk or the network here. While catching up it only signals
 * another page read, then switches back to pushing the accepted deltas directly.
 */
export const startPendingSoftFeed = async ({
  hubOraclePolicyId,
  signer,
  relayPeers,
  replay,
  publish,
  readPage,
  onError,
}: {
  hubOraclePolicyId: string;
  signer: DaLocalSigner;
  relayPeers: readonly string[];
  replay: SoftFeedReplay;
  publish: SoftFeedPublisherOptions["publish"];
  readPage: (
    after?: MempoolCursor,
  ) => Promise<Effect.Effect.Success<ReturnType<typeof pendingSoftPage>>>;
  onError: (context: string, error: unknown) => void;
}) => {
  const relay = relayPeers.length
    ? await startSoftFeedRelayPublisherTransport({
        hubOraclePolicyId,
        relayPeers,
        replay,
        onDialError: (peer, error) =>
          onError(`soft-feed relay dial error (${peer})`, error),
      })
    : undefined;
  let parent: string | undefined;
  let live: ReturnType<typeof createSoftFeedPublisher> | undefined;
  let lastReplayedId: Buffer | undefined;
  let generation = 0;
  let changed = false;
  // Admissions that arrive while a landing switches the parent. A clean
  // landing publishes them after the carried suffix. Any other restart
  // rereads the pool, which already holds them.
  let held: (readonly AcceptedTx[])[] | undefined;
  let heldTxs = 0;
  let closed = false;
  let base = 0n;
  const batchSizes: number[] = [];
  let interrupted = false;
  let preparing = Promise.resolve();
  let retry: NodeJS.Timeout | undefined;

  // The signed cursor is independent of the transaction rate. A quiet pool
  // can be current, and an empty replacement must supersede prior outputs.
  const topic = softFeedGossipTopic(hubOraclePolicyId);
  const policy = Buffer.from(hubOraclePolicyId, "hex");
  const send = relay ? relay.publish : publish;
  const announce = async (state: SoftFeedHeadState) => {
    if (!parent || closed) return;
    try {
      await send(
        topic,
        signSoftFeedHead(
          {
            hubOraclePolicyId: policy,
            parentHeaderHash: Buffer.from(parent, "hex"),
            seq: base + BigInt(batchSizes.length),
            publishedAtMs: BigInt(Date.now()),
          },
          state,
          signer,
        ),
      );
    } catch (error) {
      onError("soft-feed head announcement failed", error);
    }
  };
  const heartbeat = setInterval(() => {
    if (live && !retry) void announce("live");
  }, SOFT_FEED_HEAD_INTERVAL_MS);
  heartbeat.unref();

  const announceRejections = async (entries: readonly SoftFeedRejection[]) => {
    for (
      let i = 0;
      i < entries.length && parent && !closed;
      i += SOFT_FEED_MAX_REJECTIONS_PER_NOTICE
    ) {
      try {
        await send(
          topic,
          signSoftFeedRejections(
            {
              hubOraclePolicyId: policy,
              parentHeaderHash: Buffer.from(parent, "hex"),
              publishedAtMs: BigInt(Date.now()),
            },
            entries.slice(i, i + SOFT_FEED_MAX_REJECTIONS_PER_NOTICE),
            signer,
          ),
        );
      } catch (error) {
        onError("soft-feed rejection notice failed", error);
      }
      await setImmediate();
    }
  };

  // Admission only queues its refusals. The timer signs them.
  let refused: SoftFeedRejection[] = [];
  let refusalTimer: NodeJS.Timeout | undefined;
  const rejected = (entries: readonly SoftFeedRejection[]) => {
    if (closed || entries.length === 0) return;
    const room = SOFT_FEED_MAX_REJECTIONS_PER_NOTICE - refused.length;
    refused.push(...entries.slice(0, room));
    if (refusalTimer) return;
    refusalTimer = setTimeout(() => {
      refusalTimer = undefined;
      void announceRejections(refused);
      refused = [];
    }, ADMISSION_REJECTION_INTERVAL_MS);
    refusalTimer.unref();
  };

  const retryFromPool = (hash: string) => {
    if (retry) return;
    retry = setTimeout(() => start(hash), 1_000);
    retry.unref();
  };
  // Keep live traffic ahead of replay. Caught-up subscribers already hold
  // the suffix. Only the replay cache needs signatures under the new parent.
  const carryReplay = async (
    previous: ReturnType<SoftFeedReplay["rotate"]>,
    oldParent: string,
    hash: string,
    removed: number,
    split: number,
    retained: number,
    current: number,
  ) => {
    const parentHeaderHash = Buffer.from(hash, "hex");
    for (let i = 1; i <= retained && current === generation; i++) {
      const old = previous.read(
        signer.keyHashHex,
        oldParent,
        base + BigInt(removed + i),
      );
      if (!old) throw new Error("Previous soft feed no longer cached");
      const envelope = decodeSoftFeedEnvelope(old);
      // Only the batch straddling the landing needs decompression.
      const payload =
        i === 1 && split
          ? await prepareSoftFeedTxsPayload(
              (await decodeSoftFeedBatchFromEnvelope(envelope)).batch.txs.slice(
                split,
              ),
            )
          : envelope;
      const seq = base + BigInt(i);
      const wire = signSoftFeedWire(
        { ...envelope, parentHeaderHash, seq },
        payload,
        signer,
      );
      replay.remember(signer.keyHashHex, hash, seq, wire);
      await setImmediate();
    }
  };

  const start = (
    hash: string,
    { ownPrefix, dropped = [] }: SoftFeedRestart = {},
  ) => {
    if (closed) return;
    const oldParent = parent;
    changed = false;
    parent = hash;
    const current = ++generation;
    const previous = live;
    live = undefined;
    held = previous && oldParent && ownPrefix !== undefined ? [] : undefined;
    heldTxs = 0;
    clearTimeout(retry);
    retry = undefined;
    preparing = preparing
      .then(async () => {
        await previous?.close();
        // After the last batch that can hold them: a subscriber lets the
        // later of an acceptance and a refusal stand.
        void announceRejections(dropped);
        if (generation !== current || !hash) return;
        const carry =
          previous &&
          oldParent &&
          ownPrefix !== undefined &&
          !interrupted &&
          held
            ? dropSoftFeedPrefix(batchSizes, ownPrefix)
            : undefined;
        const continuing =
          carry && (batchSizes.length > 0 || carry.split === 0);
        const previousFrames = replay.rotate();
        const waiting = held ?? [];
        held = undefined;
        if (!continuing) {
          previousFrames.close();
          batchSizes.length = 0;
          const clock =
            BigInt(Math.floor(Date.now() / 10)) * SOFT_FEED_SEQUENCE_RANGE;
          base = clock > base ? clock : base + SOFT_FEED_SEQUENCE_RANGE;
          recordSoftFeedStreamRestart();
          void announce("rebuilding");
        }
        interrupted = false;
        const publisher = createSoftFeedPublisher({
          hubOraclePolicyId,
          signer,
          publish: send,
          onSigned: (parent, seq, wire, count) => {
            replay.remember(signer.keyHashHex, parent, seq, wire);
            batchSizes.push(count);
          },
          onPublishError: (error) => onError("soft-feed publish error", error),
          sequenceBase: base + BigInt(batchSizes.length),
          onDrop: (reason) => {
            if (reason === "publish_error") return;
            interrupted = true;
            if (current === generation) retryFromPool(hash);
          },
        });
        if (continuing && oldParent) {
          // Signing is asynchronous, so the count below is the carried suffix.
          const retained = batchSizes.length;
          for (const batch of waiting)
            publisher.enqueueBatch(hash, batch.map(acceptedDelta));
          live = publisher;
          void announce("live");
          return carryReplay(
            previousFrames,
            oldParent,
            hash,
            carry.removed,
            carry.split,
            retained,
            current,
          ).finally(() => previousFrames.close());
        }
        let after: MempoolCursor | undefined;
        try {
          while (generation === current && !retry) {
            changed = false;
            const page = await readPage(after);
            if (generation !== current) break;
            if (!page.txs.length) {
              if (changed) continue;
              lastReplayedId = after?.txId;
              live = publisher;
              void announce("live");
              return;
            }
            publisher.enqueueBatch(hash, page.txs);
            await publisher.flush();
            after = page.lastCursor;
          }
        } finally {
          if (live !== publisher) await publisher.close();
        }
      })
      .catch((error) => {
        onError("soft-feed recovery error", error);
        if (generation === current) retryFromPool(hash);
      });
  };
  return {
    // Full ledger recomputation can remove pending transactions even
    // without a change of landed parent.
    rebase: start,
    rebuild(dropped: readonly SoftFeedRejection[]) {
      if (parent) start(parent, { dropped });
    },
    /** Announces refusals admission recorded. Never waits. */
    rejected,
    accepted(batch: readonly AcceptedTx[]) {
      if (!live || !parent || retry) {
        changed = true;
        heldTxs += batch.length;
        if (held && heldTxs <= MAX_HELD_TXS) held.push(batch);
        else held = undefined;
        return;
      }
      // Phase B persists and notifies one whole batch at a time. The last
      // page can already see the just-committed batch before its notification.
      const previous = lastReplayedId;
      lastReplayedId = undefined;
      if (previous?.equals(batch.at(-1)!.tx.txId)) return;
      live.enqueueBatch(parent, batch.map(acceptedDelta));
    },
    async close() {
      closed = true;
      clearInterval(heartbeat);
      generation++;
      clearTimeout(retry);
      clearTimeout(refusalTimer);
      await preparing;
      try {
        await live?.close();
      } finally {
        await relay?.close();
      }
    },
  };
};

export type PendingSoftFeed = Awaited<ReturnType<typeof startPendingSoftFeed>>;
