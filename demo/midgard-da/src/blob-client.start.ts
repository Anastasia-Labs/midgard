import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_RECOVERY_REPUBLISH_MS,
  DA_SEAL_ATTEMPT_DEADLINE_MS,
  DA_SEQUENCER_BACKPRESSURE_BLOBS,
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
} from "@al-ft/midgard-core/da-messages";
import type { Message } from "@libp2p/gossipsub";

import {
  type DaBookBlob,
  type DaBookList,
  DaCutBook,
} from "./blob-client.book.js";
import {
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
  readonly manifest: Buffer;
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

/** Require the current bond before sealing a block. */
const checkPool = (context: CommitteeCommitL1Context): void => {
  if (context.poolStatus !== "Bonded") {
    throw new DaError(
      "pool_under_backed",
      `DA bond pool is not Bonded (status=${context.poolStatus})`,
    );
  }
  const backing = context.poolLovelace - context.poolFloorLovelace;
  if (backing < context.daBondLovelace) {
    throw new DaError(
      "pool_under_backed",
      `DA bond pool backing ${backing.toString()} lovelace is below da_bond_lovelace ${context.daBondLovelace.toString()}`,
    );
  }
};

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

  const book = new DaCutBook();
  const collecting = new Map<string, Collecting>();
  const attempts = new Map<string, AbortController>();
  let restored: { manifest: Buffer; blobIds: Buffer[] }[] = [];
  let recoveryRounds = 0;
  let uploadedBlobBytes = 0;
  let stopped = false;

  let queue: Promise<unknown> = Promise.resolve();
  /** Runs `work` after every earlier one: the book and the files change
   * in one order. */
  const exclusive = <T>(work: () => Promise<T>): Promise<T> => {
    if (stopped) {
      return Promise.reject(stoppedError());
    }
    const run = queue.then(() => {
      if (stopped) {
        throw stoppedError();
      }
      return work();
    });
    queue = run.catch(() => undefined);
    return run;
  };

  const outstanding = () => {
    let count = book.closedCount;
    for (const block of collecting.values()) count += block.blobIds.length;
    return count;
  };
  const atLimit = () => outstanding() >= DA_SEQUENCER_BACKPRESSURE_BLOBS;

  /** A first-hop peer has become ready: publish to it what a recovery
   * round would. Restored manifests go out once, at the first. */
  const onReady = (peer: string) => {
    for (const block of restored) {
      void net.publishManifest(block.manifest);
      net.announceTo([peer], block.blobIds);
    }
    restored = [];
    for (const block of collecting.values()) {
      void net.publishManifest(block.manifest);
      net.announceTo([peer], block.blobIds);
    }
    const waiting = book.takeWaiting();
    if (waiting.length > 0) {
      void net.offerAndAnnounce(waiting.map(bookRef));
    }
  };
  const net = daFirstHopNet({
    pubsub,
    deploymentFingerprint: fingerprint,
    timer,
    onReady,
  });

  const onMessage = (event: CustomEvent<Message>) => {
    if (event.detail.topic !== attestationsTopic) {
      return;
    }
    let attestation;
    try {
      attestation = decodeDaBlockAttestation(event.detail.data);
    } catch (error) {
      if (error instanceof DaWireError) {
        return;
      }
      throw error;
    }
    collecting
      .get(hex(attestation.headerHash))
      ?.collector.offer(attestation.signerIndex, attestation.signature);
  };

  /** Writes a blob closed from accepted transactions, then offers and
   * announces it; with no peer ready, both wait for the first. */
  const closeBlob = async (list: DaBookList) => {
    const blob = await encodeDaBlob(list.inner);
    const ref = refOf(blob);
    if (book.holds(ref.blobId)) return;
    // writePending syncs the file. The seal syncs the directory once for
    // all of its files, before committing the first durable reference.
    await blobStore.writePending(ref.blobId, blob);
    const offline = net.peers.length === 0;
    book.add(list, ref.blobId, ref.byteLength, offline);
    if (offline) return;
    await net.offerAndAnnounce([ref]);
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
    const stored = await sealedBlocks.get(headerHash);
    let manifest: Buffer;
    let blobs: Buffer[];
    let blobIds: Buffer[];
    let fresh: Ref[] = [];
    if (stored === undefined) {
      const plan = book.cutForSeal(block.transactions, block.entries);
      for (const blob of plan.dropped) {
        blobStore.removePendingSync(blob.id);
      }
      const made = await Promise.all(plan.lists.map(encodeDaBlob));
      fresh = made.map(refOf);
      for (const [index, blob] of made.entries()) {
        await blobStore.writePending(fresh[index]!.blobId, blob);
      }
      await blobStore.syncPending();
      const refs = [...plan.listed.map(bookRef), ...fresh];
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
        if (storedIds.has(hex(blob.id))) await blobStore.move(blob.id);
        else blobStore.removePendingSync(blob.id);
      }
    }
    const commitment = daBlockCommitment({
      deploymentIdentity: init.deploymentIdentity,
      headerHash: hex(headerHash),
      blobs,
      geometry: init.responseGeometry,
    });
    if (stored === undefined) {
      await sealedBlocks.put(headerHash, manifest);
      for (const blobId of blobIds) {
        await blobStore.move(blobId);
      }
    }
    const collector = collectDaAttestations({
      commitment,
      committeeVkeysHex: context.committeeVkeysHex,
      threshold: context.daThreshold,
    });
    collecting.set(hex(headerHash), { manifest, blobIds, collector });
    return { manifest, blobIds, fresh, commitment, collector };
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
      await net.publishManifest(sealed.manifest);
      const recover = () => {
        cancelRecovery = timer(() => {
          recoveryRounds += 1;
          void net.publishManifest(sealed.manifest);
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

  // Gossipsub's event target registers a wrapper of each listener, which
  // `removeEventListener` leaves in place; aborting the signal takes it off.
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
  const pending = await blobStore.listPending();
  const named = new Set((await sealedBlocks.named(pending)).map(hex));
  for (const blobId of pending) {
    if (named.has(hex(blobId))) {
      await blobStore.move(blobId);
    } else {
      blobStore.removePendingSync(blobId);
    }
  }
  await blobStore.removePendingStrays();
  restored = (await sealedBlocks.unlanded()).map((manifest) => ({
    manifest: Buffer.from(manifest),
    blobIds: manifestBlobIds(manifest),
  }));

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
    discardSelection: () =>
      exclusive(async () => {
        for (const blob of book.retire()) blobStore.removePendingSync(blob.id);
      }),
    accept: (transactions) =>
      exclusive(async () => {
        if (atLimit()) return;
        for (const tx of transactions) {
          const closed = book.append(tx);
          if (closed === undefined) continue;
          await closeBlob(closed);
          if (atLimit()) return;
        }
      }),
    trace: (entries, final) =>
      exclusive(async () => {
        if (atLimit()) return;
        for (const closed of book.trace(entries, final)) {
          await closeBlob(closed);
          if (atLimit()) break;
        }
      }),
    mark: () =>
      exclusive(async () => {
        if (atLimit()) return;
        const closed = book.close();
        if (closed !== undefined) await closeBlob(closed);
      }),
    transactionCuts: () => book.transactionCuts(),
    seal,
    health: () => {
      const outstandingBlobs = outstanding();
      return {
        outstandingBlobs,
        cuttingStopped: outstandingBlobs >= DA_SEQUENCER_BACKPRESSURE_BLOBS,
        recoveryRounds,
        uploadedBlobBytes,
        firstHopPeers: net.health(),
      };
    },
    stop: async () => {
      if (stopped) {
        return;
      }
      stopped = true;
      listening.abort();
      for (const attempt of attempts.values()) {
        attempt.abort(stoppedError());
      }
      net.stop();
      await connections.stop();
      await Promise.all(stopServing.map((stopOne) => stopOne()));
      pubsub.unsubscribe(attestationsTopic);
      await queue;
    },
  };
};
