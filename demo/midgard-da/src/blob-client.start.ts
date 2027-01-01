import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_RECOVERY_REPUBLISH_MS,
  DA_SEAL_ATTEMPT_DEADLINE_MS,
  DaBlobGossipTopic,
  daBlobGossipTopicId,
  daBlobId,
  daFirstHopPeerCount,
  DaWireError,
  encodeDaBlob,
} from "@al-ft/midgard-core/da-blob";
import {
  type DaBlobRef,
  decodeDaBlockAttestation,
  decodeDaBlockManifest,
  encodeDaBlockManifest,
  encodeDaBlockProposal,
} from "@al-ft/midgard-core/da-messages";
import type { Message } from "@libp2p/gossipsub";

import {
  type DaBookBlob,
  type DaBookList,
  DaCutQueue,
} from "./blob-client.book.js";
import {
  checkPool,
  collectDaAttestations,
  type DaAttestationCollector,
  daBlockCommitment,
} from "./blob-client.collect.js";
import { keepDaFirstHopConnections } from "./blob-client.connections.js";
import { daFirstHopNet } from "./blob-client.first-hop-net.js";
import type { DaBlobClientProof } from "./blob-client.proof.js";
import type {
  DaBlobClient,
  DaBlobClientBlock,
  DaBlobClientInit,
} from "./blob-client.types.js";
import { hangUpOnLostGossipStream } from "./blob-net.gossip.js";
import { systemTimer } from "./blob-net.kept-connection.js";
import {
  serveDaBlobById,
  serveDaManifestByHeader,
} from "./blob-net.requests.js";
import { asAbortError, DaError } from "./errors.js";
import type { CommitteeCommitL1Context } from "./ports.js";

/** A block waiting for its threshold. */
type Collecting = {
  readonly proposal: Buffer;
  readonly blobIds: readonly Buffer[];
  readonly collector: DaAttestationCollector;
};

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

type Ref = DaBlobRef & { readonly blobId: Buffer };

const refOf = (blob: Buffer): Ref => ({
  blobId: daBlobId(blob),
  byteLength: blob.length,
});

const bookRef = (blob: DaBookBlob): Ref => ({
  blobId: blob.id,
  byteLength: blob.byteLength,
});

const manifestBlobIds = (manifest: Uint8Array): Buffer[] =>
  decodeDaBlockManifest(manifest).blobs.map((ref) => Buffer.from(ref.blobId));

const stoppedError = () => new DaError("aborted", "the DA client stopped");

const untilAborted = (signal: AbortSignal): Promise<never> =>
  new Promise((_, reject) => {
    const fail = () => {
      reject(signal.reason as Error);
    };
    signal.addEventListener("abort", fail, { once: true });
  });

/**
 * Starts the sequencer's DA client: it cuts accepted transactions into
 * blobs, seals blocks, and keeps its first-hop connections. Resolves once
 * the blob files are put in order and the first dials have begun.
 */
export const startDaBlobClient = async (
  init: DaBlobClientInit,
): Promise<DaBlobClient> => {
  const { node, blobStore, sealedBlocks } = init;
  const pubsub = node.services.pubsub;
  const timer = init.timer ?? systemTimer;
  const fingerprint = Buffer.from(init.deploymentFingerprint);
  const attestationsTopic = daBlobGossipTopicId(
    fingerprint,
    DaBlobGossipTopic.attestations,
  );

  const books = new DaCutQueue();
  const collecting = new Map<string, Collecting>();
  const knownBlockTimes = new Map<string, number>();
  const attempts = new Map<string, AbortController>();
  let restored: { proposal: Buffer; blobIds: Buffer[] }[] = [];
  let recoveryRounds = 0;
  let uploadedBlobBytes = 0;
  let stopped = false;

  let queue: Promise<unknown> = Promise.resolve();
  /** Runs `work` after every earlier one: the book and the files change
   * in one order. */
  const exclusive = <T>(work: () => Promise<T>): Promise<T> => {
    if (stopped) return Promise.reject(stoppedError());
    const run = queue.then(() => {
      if (stopped) throw stoppedError();
      return work();
    });
    queue = run.catch(() => undefined);
    return run;
  };

  const outstanding = () => {
    let count = books.closedCount;
    for (const block of collecting.values()) count += block.blobIds.length;
    return count;
  };
  const atLimit = () => books.atLimit(outstanding());

  const offerWaiting = async () => {
    if (stopped || net.peers.length === 0) return;
    const waiting = books.takeWaiting(outstanding());
    if (waiting.length > 0) await net.offerAndAnnounce(waiting.map(bookRef));
  };

  /** A first-hop peer has become ready: publish to it what a recovery
   * round would. Restored manifests go out once, at the first. */
  const onReady = (peer: string) => {
    for (const block of [...restored, ...collecting.values()]) {
      void net.publishManifest(block.proposal);
      net.announceTo([peer], block.blobIds);
    }
    restored = [];
    // A cut in progress has retired one book but has yet to register its
    // collecting block. Wait for the handoff before counting free slots.
    void queue.then(offerWaiting);
  };
  const net = daFirstHopNet({
    pubsub,
    deploymentFingerprint: fingerprint,
    timer,
    onReady,
  });

  const onMessage = (event: CustomEvent<Message>) => {
    if (event.detail.topic !== attestationsTopic) return;
    let attestation;
    try {
      attestation = decodeDaBlockAttestation(event.detail.data);
    } catch (error) {
      if (error instanceof DaWireError) return;
      throw error;
    }
    collecting
      .get(hex(attestation.headerHash))
      ?.collector.offer(attestation.signerIndex, attestation.signature);
  };

  // Backfills share pending/. A stopped round owns only its own writes,
  // including any fresh files left by an interrupted manifest commit.
  const staged = new Map<string, Buffer>();
  const stage = async (id: Buffer, bytes: Buffer) => {
    if (staged.has(hex(id))) return;
    await blobStore.writePending(id, bytes);
    staged.set(hex(id), id);
  };
  const drop = (blob: DaBookBlob) => {
    if (!books.drop(blob)) return;
    blobStore.removePendingSync(blob.id);
    staged.delete(hex(blob.id));
  };

  const closeBlob = async (list: DaBookList) => {
    const blob = await encodeDaBlob(list.inner);
    const ref = refOf(blob);
    if (books.current.holds(ref.blobId)) return;
    await stage(ref.blobId, blob);
    books.add(list, ref.blobId, ref.byteLength);
    await offerWaiting();
  };

  const readBlobs = (blobIds: readonly Uint8Array[]) =>
    Promise.all(
      blobIds.map(async (blobId) => {
        const blob = await blobStore.read(blobId);
        if (blob === undefined) {
          throw new DaError(
            "not_found",
            `blob ${hex(blobId)} of a sealed block is not held`,
          );
        }
        return blob;
      }),
    );

  /**
   * The block's blobs, from its sealed row or cut by the seal rule. A new
   * block's files are synced, its commitment computed, its row written and
   * then its files moved, before anything about it is published.
   */
  const cut = async (
    block: DaBlobClientBlock,
    headerHash: Buffer,
    context: CommitteeCommitL1Context,
  ) => {
    const key = hex(headerHash);
    const stored = await sealedBlocks.get(headerHash);
    const book = books.take(key);
    let manifest: Buffer;
    let blobs: Buffer[];
    let blobIds: Buffer[];
    let fresh: Ref[] = [];
    if (stored === undefined) {
      const plan = book.cutForSeal(block.transactions, block.entries);
      for (const blob of plan.dropped) drop(blob);
      const deferred = plan.listed.filter((blob) => books.takeDeferred(blob));
      const made = await Promise.all(plan.lists.map(encodeDaBlob));
      fresh = made.map(refOf);
      for (const [index, blob] of made.entries()) {
        await stage(fresh[index]!.blobId, blob);
      }
      await blobStore.syncPending();
      const refs = [...plan.listed.map(bookRef), ...fresh];
      if (net.peers.length > 0) fresh.unshift(...deferred.map(bookRef));
      blobIds = refs.map((ref) => ref.blobId);
      blobs = await readBlobs(blobIds.slice(0, plan.listed.length));
      blobs.push(...made);
      manifest = encodeDaBlockManifest({
        deploymentFingerprint: fingerprint,
        header: block.header,
        blobs: refs,
      });
    } else {
      manifest = Buffer.from(stored);
      blobIds = manifestBlobIds(manifest);
      blobs = await readBlobs(blobIds);
      // Retrying a round can re-offer its selection with different cuts.
      // Reuse the stored bytes and retire pending offers for this block.
      const storedIds = new Set(blobIds.map(hex));
      for (const blob of book.retire()) {
        if (storedIds.has(hex(blob.id))) books.takeDeferred(blob);
        else drop(blob);
      }
    }
    const commitment = daBlockCommitment({
      deploymentIdentity: init.deploymentIdentity,
      headerHash: hex(headerHash),
      blobs,
      geometry: init.responseGeometry,
    });
    if (
      stored === undefined ||
      knownBlockTimes.get(key) !== block.blockTimeMs
    ) {
      await sealedBlocks.put(headerHash, manifest, block.blockTimeMs);
      knownBlockTimes.set(key, block.blockTimeMs);
    }
    for (const id of blobIds) {
      if (!staged.has(hex(id))) continue;
      await blobStore.move(id);
      staged.delete(hex(id));
    }
    const proposal = encodeDaBlockProposal(manifest, BigInt(block.blockTimeMs));
    const collector = collectDaAttestations({
      blockTimeMs: BigInt(block.blockTimeMs),
      commitment,
      committeeVkeysHex: context.committeeVkeysHex,
      threshold: context.daThreshold,
    });
    collecting.set(key, { proposal, blobIds, collector });
    return { proposal, blobIds, fresh, commitment, collector };
  };

  const seal = async (
    block: DaBlobClientBlock,
    signal?: AbortSignal,
  ): Promise<DaBlobClientProof> => {
    const callerAbort = asAbortError(signal);
    if (callerAbort !== null) {
      throw callerAbort;
    }
    if (stopped) {
      throw stoppedError();
    }
    const headerHash = computeHash28(block.header);
    const key = hex(headerHash);
    if (attempts.has(key)) {
      throw new DaError(
        "invalid_input",
        `a seal of header ${key} is already in flight`,
      );
    }
    const attempt = new AbortController();
    attempts.set(key, attempt);
    const onCallerAbort = () => {
      attempt.abort(asAbortError(signal));
    };
    signal?.addEventListener("abort", onCallerAbort, { once: true });
    const cancelDeadline = timer(() => {
      attempt.abort(
        new DaError(
          "quorum_not_reached",
          `header ${key} had no threshold within ${DA_SEAL_ATTEMPT_DEADLINE_MS.toString()} ms`,
          { retryable: true },
        ),
      );
    }, DA_SEAL_ATTEMPT_DEADLINE_MS);
    let cancelRecovery: (() => void) | undefined;
    try {
      // Reserve the selection before a later block can start offering.
      // Only cutting is ordered here. Collection runs independently.
      const { context, sealed } = await exclusive(async () => {
        attempt.signal.throwIfAborted();
        const context = await init.readCommitContext(attempt.signal);
        attempt.signal.throwIfAborted();
        checkPool(context);
        return { context, sealed: await cut(block, headerHash, context) };
      });
      attempt.signal.throwIfAborted();
      if (sealed.fresh.length > 0) {
        await net.offerAndAnnounce(sealed.fresh);
      }
      await net.publishManifest(sealed.proposal);
      const recover = () => {
        cancelRecovery = timer(() => {
          recoveryRounds += 1;
          void net.publishManifest(sealed.proposal);
          net.announceTo(net.peers, sealed.blobIds);
          recover();
        }, DA_RECOVERY_REPUBLISH_MS);
      };
      recover();
      attempt.signal.throwIfAborted();
      const packed = await Promise.race([
        sealed.collector.packed,
        untilAborted(attempt.signal),
      ]);
      // Release these slots in finally before counting room on the queue.
      // A missed offer is covered by the next manifest.
      if (!attempt.signal.aborted && books.closedCount > 0)
        void exclusive(async () => {
          if (!signal?.aborted) await offerWaiting();
        });
      return {
        headerHash: key,
        daCommitment: sealed.commitment.hash,
        commitment: sealed.commitment.commitment,
        packedWitnesses: packed,
        daParamsOutRef: context.daParamsOutRef,
        poolOutRef: context.poolOutRef,
      };
    } catch (error) {
      throw attempt.signal.aborted ? attempt.signal.reason : error;
    } finally {
      cancelDeadline();
      cancelRecovery?.();
      signal?.removeEventListener("abort", onCallerAbort);
      attempts.delete(key);
      collecting.delete(key);
    }
  };

  const listening = new AbortController();
  pubsub.subscribe(attestationsTopic);
  pubsub.addEventListener("message", onMessage, { signal: listening.signal });
  pubsub.addEventListener(
    "subscription-change",
    (event) => {
      net.onSubscriptionChange(event.detail.peerId.toString());
    },
    { signal: listening.signal },
  );
  hangUpOnLostGossipStream(node, net.onGossipOpen);

  // Files a stored manifest names belong to a sealed block; any other is a
  // blob of transactions that are still pending, and they are cut again.
  const reconcilePending = async (pending: readonly Buffer[]) => {
    if (pending.length === 0) return;
    const named = new Set((await sealedBlocks.named(pending)).map(hex));
    for (const blobId of pending) {
      if (named.has(hex(blobId))) {
        await blobStore.move(blobId);
      } else {
        blobStore.removePendingSync(blobId);
      }
    }
  };
  await reconcilePending(await blobStore.listPending());
  await blobStore.removePendingStrays();
  restored = (await sealedBlocks.unlanded()).map(
    ({ manifest, blockTimeMs }) => {
      const decoded = decodeDaBlockManifest(manifest);
      knownBlockTimes.set(hex(computeHash28(decoded.header)), blockTimeMs);
      return {
        proposal: encodeDaBlockProposal(manifest, BigInt(blockTimeMs)),
        blobIds: decoded.blobs.map((ref) => Buffer.from(ref.blobId)),
      };
    },
  );

  const stopServing = await Promise.all([
    serveDaBlobById(
      node,
      fingerprint,
      (blobId, peer) => {
        net.requested(peer.toString());
        return blobStore.read(blobId);
      },
      (bytes) => {
        uploadedBlobBytes += bytes;
      },
    ),
    serveDaManifestByHeader(node, fingerprint, (headerHash, peer) => {
      net.requested(peer.toString());
      return sealedBlocks.get(headerHash);
    }),
  ]);
  const context = await init.readCommitContext();
  const connections = keepDaFirstHopConnections(
    node,
    init.members,
    daFirstHopPeerCount(
      context.committeeVkeysHex.length / 64,
      context.daThreshold,
    ),
    net.onConnectionChange,
    timer,
  );

  return {
    advanceSelection: () => exclusive(async () => books.advance()),
    discardSelection: () =>
      exclusive(async () => {
        books.discard();
        // A failed seal may have synced only part of a cut, or persisted
        // its manifest before moving the files. Recover as on restart.
        await reconcilePending([...staged.values()]);
        staged.clear();
      }),
    accept: (transactions) =>
      exclusive(async () => {
        if (atLimit()) return;
        for (const tx of transactions) {
          const closed = books.current.append(tx);
          if (closed === undefined) continue;
          await closeBlob(closed);
          if (atLimit()) return;
        }
      }),
    trace: (entries, final) =>
      exclusive(async () => {
        if (atLimit()) return;
        for (const closed of books.current.trace(entries, final)) {
          await closeBlob(closed);
          if (atLimit()) break;
        }
      }),
    mark: () =>
      exclusive(async () => {
        if (atLimit()) return;
        const closed = books.current.close();
        if (closed !== undefined) await closeBlob(closed);
      }),
    transactionCuts: () => books.current.transactionCuts(),
    seal,
    health: () => {
      const outstandingBlobs = outstanding();
      return {
        outstandingBlobs,
        cuttingStopped: books.atLimit(outstandingBlobs),
        recoveryRounds,
        uploadedBlobBytes,
        firstHopPeers: net.health(),
      };
    },
    stop: async () => {
      if (stopped) return;
      stopped = true;
      listening.abort();
      for (const attempt of attempts.values()) attempt.abort(stoppedError());
      net.stop();
      await connections.stop();
      await Promise.all(stopServing.map((stopOne) => stopOne()));
      pubsub.unsubscribe(attestationsTopic);
      await queue;
    },
  };
};
