/**
 * Shares this node's pending L2 transactions with the other operators named
 * by `L2_TX_PEERS` (libp2p multiaddrs) over encrypted `Noise` + `Yamux`
 * streams, so whichever operator holds the next turn can commit them.
 *
 * - Delta push: after the tx-queue processor accepts transactions, each peer
 *   gets the native ones it has not been sent yet, in admission order.
 * - Catch-up check: at start, after a failure and on each L1 advance, the
 *   node offers every pending id and sends only those the peer has never
 *   seen. Restarts, outages and partitions repair themselves this way, with
 *   no durable outbox.
 * - Each signed inventory answer names the operator that answered. After a
 *   catch-up the ids that operator showed it holds go to
 *   `Globals.L2_PEER_HELD_TXS`; a failed lane, or one with nothing pending,
 *   drops its entry. A node that is not the successor at a shift end reads
 *   it to let a successor that holds all its work act first.
 */
import { promisify } from "node:util";
import { zstdCompress } from "node:zlib";

import {
  Cause,
  Duration,
  Effect,
  Metric,
  Option,
  Ref,
  Stream,
  SubscriptionRef,
} from "effect";

import { daLocalSigners } from "../da/local-signers.js";
import { L2PeerShareDB, type MempoolDB } from "../database/index.js";
import {
  createL2PeerLibp2pClient,
  type L2PeerLibp2pClient,
  parseL2PeerMultiaddr,
} from "../l2-peer/libp2p-transport.js";
import {
  decodePeerList,
  decodePeerResponse,
  encodePeerList,
  encodeSignedPeerRequest,
  l2PeerInventoryProtocolId,
  l2PeerTxsProtocolId,
  PEER_CBOR_HEAD_BYTES,
  PEER_ENCODING_IDENTITY,
  PEER_ENCODING_ZSTD,
  PEER_INVENTORY_MAX_IDS,
  PEER_TXS_MAX_BODY_BYTES,
  verifyPeerAnswerEnvelope,
} from "../l2-peer/protocol.js";
import { recordPeerHeldTxs } from "../l2-peer/successor-holds-pending.js";
import { Globals } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";

const PEER_REQUEST_TIMEOUT_MS = 10_000;
const PEER_ZSTD_MIN_BYTES = 1_024;
const zstdCompressAsync = promisify(zstdCompress);

const forwardFailures = Metric.counter("l2_peer_forward_failures_total", {
  description: "Failed requests sharing pending L2 transactions with a peer",
  incremental: true,
});

type PeerLane = {
  readonly multiaddr: string;
  readonly peerId: string;
  /** The last native admission sequence this peer was sent. */
  afterSeq: bigint;
  needsCatchUp: boolean;
  failures: number;
  retryAt: number;
  /** Whether the peer's last answer refused this node's key (403). */
  refused: boolean;
  /** The operator key hash that signed the peer's last inventory answer. */
  operator: string | undefined;
};

class PeerRequestError extends Error {
  constructor(
    message: string,
    readonly status: number = 0,
    readonly retryAfterMs: number = 0,
  ) {
    super(message);
  }
}

// Share a concurrent SQL read and its lazily signed frames. Drop the
// reference as soon as the read ends, before waiting for any remote peer.
const sharePageRead = <Args extends unknown[], A, E, R>(
  load: (...args: Args) => Effect.Effect<A, E, R>,
) => {
  const reads = new Map<string, Effect.Effect<A, E, R>>();
  return (key: string, ...args: Args) =>
    Effect.gen(function* () {
      const existing = reads.get(key);
      if (existing !== undefined) return yield* existing;
      const read = yield* Effect.cached(load(...args));
      reads.set(key, read);
      return yield* read.pipe(
        Effect.ensuring(
          Effect.sync(() => {
            reads.delete(key);
          }),
        ),
      );
    });
};

/** Packs txs into bodies the receiver takes: at most its body size each. */
const packBodies = (txs: readonly Buffer[]): Buffer[][] => {
  const bodies: Buffer[][] = [];
  let current: Buffer[] = [];
  let bytes = PEER_CBOR_HEAD_BYTES;
  for (const tx of txs) {
    const size = tx.length + PEER_CBOR_HEAD_BYTES;
    if (
      current.length > 0 &&
      (bytes + size > PEER_TXS_MAX_BODY_BYTES ||
        current.length === PEER_INVENTORY_MAX_IDS)
    ) {
      bodies.push(current);
      current = [];
      bytes = PEER_CBOR_HEAD_BYTES;
    }
    current.push(tx);
    bytes += size;
  }
  if (current.length > 0) bodies.push(current);
  return bodies;
};

export const l2TxPeerForwarderFiber = Effect.gen(function* () {
  const nodeConfig = yield* NodeConfig;
  if (nodeConfig.L2_TX_PEERS.length === 0) return;
  const globals = yield* Globals;
  const deployment = (yield* MidgardContracts).hubOracle.policyId;
  const txsProtocolId = l2PeerTxsProtocolId(deployment);
  const inventoryProtocolId = l2PeerInventoryProtocolId(deployment);
  const signer = daLocalSigners(nodeConfig).find(
    (local) => local.role === "operator",
  )!;
  const pageSize = Math.min(
    nodeConfig.MEMPOOL_RETRIEVE_PAGE_SIZE,
    PEER_INVENTORY_MAX_IDS,
  );
  const lanes: PeerLane[] = nodeConfig.L2_TX_PEERS.map((rawAddr) => {
    const parsed = parseL2PeerMultiaddr(rawAddr);
    return {
      multiaddr: parsed?.multiaddr ?? rawAddr,
      peerId: parsed?.peerId ?? rawAddr,
      afterSeq: 0n,
      needsCatchUp: true,
      failures: 0,
      retryAt: 0,
      refused: false,
      operator: undefined,
    };
  });

  // Lazily created dial-only fallback client if no shared DA libp2p host is up.
  let fallbackClient: L2PeerLibp2pClient | undefined;
  let fallbackClientPromise: Promise<L2PeerLibp2pClient> | undefined;
  const closeFallbackClient = async (): Promise<void> => {
    const client = fallbackClient;
    const pending = fallbackClientPromise;
    fallbackClient = undefined;
    fallbackClientPromise = undefined;
    const resolved =
      client ??
      (pending !== undefined
        ? await pending.catch(() => undefined)
        : undefined);
    await resolved?.close();
  };
  const getFallbackClient = (): Promise<L2PeerLibp2pClient> => {
    if (fallbackClient !== undefined) return Promise.resolve(fallbackClient);
    fallbackClientPromise ??= createL2PeerLibp2pClient().then((client) => {
      fallbackClient = client;
      return client;
    });
    return fallbackClientPromise;
  };

  // A signed frame names this deployment and protocol, not a destination.
  // Lanes reading the same delta can share the encoding, compression and signature.
  const prepareRequest = (protocolId: string, items: readonly Buffer[]) =>
    Effect.tryPromise({
      try: async () => {
        const rawBody = encodePeerList(items);
        let body: Buffer = rawBody;
        let encoding:
          | typeof PEER_ENCODING_IDENTITY
          | typeof PEER_ENCODING_ZSTD = PEER_ENCODING_IDENTITY;
        if (rawBody.length >= PEER_ZSTD_MIN_BYTES) {
          const compressed = await zstdCompressAsync(rawBody);
          if (compressed.length < rawBody.length) {
            body = compressed;
            encoding = PEER_ENCODING_ZSTD;
          }
        }
        const requestFrame = encodeSignedPeerRequest(
          signer,
          protocolId,
          deployment,
          body,
          encoding,
        );
        return { body, requestFrame };
      },
      catch: (cause) =>
        new PeerRequestError(`${protocolId} encoding failed: ${String(cause)}`),
    });

  const sendRequest = (
    lane: PeerLane,
    protocolId: string,
    request: ReturnType<typeof prepareRequest>,
  ) =>
    Effect.gen(function* () {
      const { body, requestFrame } = yield* request;
      const sharedTransport = yield* Ref.get(globals.LIBP2P_NODE_TRANSPORT);
      if (
        sharedTransport !== undefined &&
        (fallbackClient !== undefined || fallbackClientPromise !== undefined)
      ) {
        void closeFallbackClient().catch(() => undefined);
      }
      return yield* Effect.tryPromise({
        try: async () => {
          const rawResponse =
            sharedTransport !== undefined
              ? await sharedTransport.request(
                  { peerId: lane.peerId, multiaddrs: [lane.multiaddr] },
                  protocolId,
                  requestFrame,
                  PEER_REQUEST_TIMEOUT_MS,
                )
              : await (
                  await getFallbackClient()
                ).request(
                  lane.multiaddr,
                  protocolId,
                  requestFrame,
                  PEER_REQUEST_TIMEOUT_MS,
                );
          const response = decodePeerResponse(rawResponse);
          if (response.status !== 200) {
            throw new PeerRequestError(
              `${protocolId} answered ${response.status.toString()}`,
              response.status,
              response.retryAfterSec * 1_000,
            );
          }
          return {
            answer: response.body,
            answeredBy:
              protocolId === inventoryProtocolId
                ? verifyPeerAnswerEnvelope(
                    response,
                    protocolId,
                    deployment,
                    body,
                  )
                : null,
          };
        },
        catch: (cause) =>
          cause instanceof PeerRequestError
            ? cause
            : new PeerRequestError(`${protocolId} failed: ${String(cause)}`),
      });
    });

  const pageAfter = sharePageRead((afterSeq: bigint) =>
    Effect.gen(function* () {
      const { txs, through } = yield* L2PeerShareDB.nativePendingAfter(
        afterSeq,
        pageSize,
      );
      const frames = yield* Effect.forEach(packBodies(txs), (body) =>
        Effect.cached(prepareRequest(txsProtocolId, body)),
      );
      return { through, frames, full: txs.length === pageSize };
    }),
  );

  const inventoryAfter = sharePageRead(
    (mark: bigint, after?: MempoolDB.MempoolCursor) =>
      Effect.gen(function* () {
        const { ids, nextCursor } = yield* L2PeerShareDB.pendingIdPage(
          mark,
          pageSize,
          after,
        );
        const frame = yield* Effect.cached(
          prepareRequest(inventoryProtocolId, ids),
        );
        return { ids, nextCursor, frame };
      }),
  );

  /** Records which operator the lane reaches and what it holds, or nothing. */
  const recordHeld = (
    lane: PeerLane,
    operator: string | undefined,
    held: ReadonlySet<string> | undefined,
  ) =>
    Effect.gen(function* () {
      const previous = lane.operator;
      lane.operator = operator;
      if (previous !== operator)
        yield* recordPeerHeldTxs(globals, previous, undefined);
      yield* recordPeerHeldTxs(globals, operator, held);
    });

  const catchUp = (lane: PeerLane, wake: string, mark: bigint) =>
    Effect.gen(function* () {
      const held = new Set<string>();
      let operator: string | null | undefined;
      let after: MempoolDB.MempoolCursor | undefined;
      do {
        const {
          ids: page,
          nextCursor,
          frame,
        } = yield* inventoryAfter(
          `${wake}:${mark.toString()}:${after?.timeStampTz ?? ""}:${after?.acceptSeq ?? ""}:${after?.txId.toString("hex") ?? ""}`,
          mark,
          after,
        );
        if (page.length === 0) break;
        after = nextCursor ?? undefined;
        const { answer, answeredBy } = yield* sendRequest(
          lane,
          inventoryProtocolId,
          frame,
        );
        const missing = yield* Effect.try({
          try: () => decodePeerList(answer, PEER_INVENTORY_MAX_IDS),
          catch: () => new PeerRequestError("inventory answer is malformed"),
        });
        operator =
          operator === undefined || operator === answeredBy ? answeredBy : null;
        if (operator === null && missing.length === 0) continue;
        const missingHex =
          missing.length === 0
            ? undefined
            : new Set(missing.map((id) => id.toString("hex")));
        // The answer selects a subset. Local admission order determines
        // which bodies to send so a child never overtakes its parent.
        const requested: Buffer[] = [];
        for (const id of page) {
          const hex = id.toString("hex");
          if (missingHex?.has(hex)) requested.push(id);
          else if (operator !== null) held.add(hex);
        }
        if (requested.length === 0) continue;
        const bytes = yield* L2PeerShareDB.pendingBytes(requested);
        for (const body of packBodies(bytes)) {
          yield* sendRequest(
            lane,
            txsProtocolId,
            prepareRequest(txsProtocolId, body),
          );
        }
      } while (after !== undefined);
      if (mark > lane.afterSeq) lane.afterSeq = mark;
      yield* recordHeld(lane, operator ?? undefined, held);
    });

  const pushNative = (lane: PeerLane, wake: string) =>
    Effect.gen(function* () {
      for (;;) {
        const page = yield* pageAfter(
          `${wake}:${lane.afterSeq.toString()}`,
          lane.afterSeq,
        );
        for (const frame of page.frames)
          yield* sendRequest(lane, txsProtocolId, frame);
        lane.afterSeq = page.through;
        if (!page.full) break;
      }
    });

  const attempt = (lane: PeerLane, wake: string) =>
    Effect.gen(function* () {
      if (lane.needsCatchUp) {
        const mark = yield* L2PeerShareDB.catchUpMark;
        lane.needsCatchUp = false;
        if (mark === null) {
          lane.failures = 0;
          yield* recordHeld(lane, lane.operator, undefined);
          return;
        }
        // The inventory covers this wake. Admissions during repair change
        // the generation, which runLane observes even before it subscribes.
        yield* catchUp(lane, wake, mark);
      } else yield* pushNative(lane, wake);
      lane.failures = 0;
      if (lane.refused) {
        lane.refused = false;
        yield* Effect.logInfo(
          `${lane.multiaddr} accepts this node's key again`,
        );
      }
    }).pipe(
      Effect.catchAllCause((cause) =>
        Effect.gen(function* () {
          const failure = Option.getOrUndefined(Cause.failureOption(cause));
          const request =
            failure instanceof PeerRequestError ? failure : undefined;
          const refused = request?.status === 403;
          lane.failures++;
          lane.needsCatchUp = true;
          yield* recordHeld(lane, lane.operator, undefined);
          const backoff = refused
            ? nodeConfig.VALIDATION_RETRY_BACKOFF_MAX_MS
            : Math.min(
                nodeConfig.VALIDATION_RETRY_BACKOFF_MAX_MS,
                nodeConfig.VALIDATION_RETRY_BACKOFF_BASE_MS *
                  2 ** Math.min(lane.failures - 1, 30),
              );
          lane.retryAt =
            Date.now() + Math.max(backoff, request?.retryAfterMs ?? 0);
          yield* Metric.increment(forwardFailures);
          if (refused) {
            if (!lane.refused)
              yield* Effect.logWarning(
                `${lane.multiaddr} refuses this node's operator key (not in its active operator set); L2 tx sharing with it retries every ${nodeConfig.VALIDATION_RETRY_BACKOFF_MAX_MS.toString()} ms`,
              );
            lane.refused = true;
            return;
          }
          yield* Effect.logWarning(
            `L2 tx sharing with ${lane.multiaddr} failed (${lane.failures.toString()} in a row): ${
              request?.message ?? String(cause)
            }`,
          );
        }),
      ),
    );

  const runLane = (lane: PeerLane) =>
    Effect.gen(function* () {
      let seenHead = yield* SubscriptionRef.get(globals.L1_HEAD_SEQUENCE);
      for (;;) {
        const seenGeneration = yield* SubscriptionRef.get(
          globals.L2_PEER_FORWARD_GENERATION,
        );
        if (lane.retryAt <= Date.now())
          yield* attempt(
            lane,
            `${seenHead.toString()}:${seenGeneration.toString()}`,
          );
        const wake = Stream.merge(
          globals.L1_HEAD_SEQUENCE.changes.pipe(
            Stream.filter((head) => head !== seenHead),
          ),
          globals.L2_PEER_FORWARD_GENERATION.changes.pipe(
            Stream.filter((generation) => generation !== seenGeneration),
          ),
        ).pipe(Stream.runHead);
        yield* lane.failures > 0
          ? Effect.timeout(
              wake,
              Duration.millis(Math.max(0, lane.retryAt - Date.now())),
            ).pipe(Effect.ignore)
          : wake;
        const head = yield* SubscriptionRef.get(globals.L1_HEAD_SEQUENCE);
        if (head !== seenHead) {
          seenHead = head;
          lane.needsCatchUp = true;
        }
      }
    });

  yield* Effect.forEach(lanes, runLane, {
    concurrency: "unbounded",
    discard: true,
  }).pipe(
    Effect.ensuring(
      Effect.promise(closeFallbackClient).pipe(
        Effect.catchAll(() => Effect.void),
      ),
    ),
  );
});
