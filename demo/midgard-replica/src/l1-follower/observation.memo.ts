import { computeFraudProofRawL1PointId } from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import type { FactStore, SqlTx } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import {
  admittedHeaders,
  type QueueNode,
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherCorrectionLockObservation,
  type WatcherStateQueueHeaderObservation,
} from "../state-queue/authenticated-state-queue-observation.parse-persisted-header.js";
import {
  WATCHER_PROTOCOL_INIT_FAULTS_TABLE,
  WATCHER_QUEUE_OUTPUTS_TABLE,
} from "./tables.js";
import type { WatcherCorrectionLock, WatcherQueueHeader } from "./view.js";

export type ObservationMemo = Readonly<{
  blockSlot: number;
  blockHash: Buffer;
  tipHeight: number;
  prunedThroughSlot: number;
  releaseDepth: number;
  authorityDigest: string;
  sourceId: string;
  /** Lowest anchor height whose finalityDepth is still 1 (null if all reached releaseDepth). */
  minUnfinalizedAnchorHeight: number | null;
  finalizedQueue: readonly QueueNode[];
  finalizedHeaders: readonly WatcherStateQueueHeaderObservation[];
  finalizedCorrectionLock: WatcherCorrectionLockObservation | null;
  observation: WatcherAuthenticatedStateQueueObservation;
}>;

export type StoreObservationCache = Readonly<{
  byDepth: Map<number, ObservationMemo>;
  headers: Map<string, WatcherStateQueueHeaderObservation>;
  queueNodes: Map<string, QueueNode>;
}>;

export const pointId = (
  blockHash: string,
  blockNo: string,
  slot: string,
): string => computeFraudProofRawL1PointId({ blockHash, blockNo, slot });

/** 1 until the block is release-final, then releaseDepth. */
export const anchoredDepth = (
  tipHeight: number,
  anchorHeight: number,
  releaseDepth: number,
): string =>
  (tipHeight - anchorHeight + 1 >= releaseDepth ? releaseDepth : 1).toString();

export const deepFreeze = <T>(value: T): T => {
  if (value === null || typeof value !== "object") return value;
  if (!Object.isFrozen(value)) {
    if (Array.isArray(value)) {
      for (const item of value) deepFreeze(item);
    } else {
      for (const child of Object.values(value as Record<string, unknown>)) {
        deepFreeze(child);
      }
    }
    Object.freeze(value);
  }
  return value;
};

const HEADER_CACHE_LIMIT = 100_000;
const QUEUE_NODE_CACHE_LIMIT = 100_000;

const cachePut = <V>(
  map: Map<string, V>,
  limit: number,
  key: string,
  value: V,
): V => {
  if (map.size >= limit) {
    let drop = Math.max(1, Math.floor(limit / 4));
    for (const oldKey of map.keys()) {
      map.delete(oldKey);
      drop -= 1;
      if (drop === 0) break;
    }
  }
  map.set(key, value);
  return value;
};

export const memoizedQueueNode = (
  cache: StoreObservationCache,
  node: QueueNode,
): QueueNode => {
  const key = `${node.outRef}:${node.headerHash ?? ""}`;
  const cached = cache.queueNodes.get(key);
  if (cached !== undefined) return cached;
  return cachePut(
    cache.queueNodes,
    QUEUE_NODE_CACHE_LIMIT,
    key,
    Object.freeze({ headerHash: node.headerHash, outRef: node.outRef }),
  );
};

export const headerObservation = (
  cache: StoreObservationCache,
  header: WatcherQueueHeader,
  finalityDepth: string,
): WatcherStateQueueHeaderObservation => {
  const key = `${header.queueOutRef}:${header.observedBlockHash}:${header.observedSlot}:${header.observedBlockNo}:${finalityDepth}`;
  const cached = cache.headers.get(key);
  if (cached !== undefined) return cached;
  const node = Data.from(header.stateQueueNodeCborHex, SDK.StateQueueNode);
  const observed = Object.freeze({
    headerHash: header.headerHash,
    headerCborHex: header.headerCborHex,
    stateQueueNodeCborHex: header.stateQueueNodeCborHex,
    linkedListDatumCborHex: header.linkedListDatumCborHex,
    daCommitment: node.da_commitment,
    availabilityChallenge: deepFreeze(node.availability_challenge),
    queueOutRef: header.queueOutRef,
    nextHeaderHash: header.nextHeaderHash,
    observedTransactionHash: header.observedTransactionHash,
    observedBlockHash: header.observedBlockHash,
    observedSlot: header.observedSlot,
    observedBlockNo: header.observedBlockNo,
    observedChainPointId: pointId(
      header.observedBlockHash,
      header.observedBlockNo,
      header.observedSlot,
    ),
    finalityDepth,
  });
  admittedHeaders.add(observed);
  return cachePut(cache.headers, HEADER_CACHE_LIMIT, key, observed);
};

export const correctionLockObservation = (
  lock: WatcherCorrectionLock | null,
  tipHeight: number,
  releaseDepth: number,
): WatcherCorrectionLockObservation | null =>
  lock === null
    ? null
    : Object.freeze({
        outRef: lock.outRef,
        datum: deepFreeze(
          Data.from(lock.datumCborHex, SDK.CorrectionLockDatum),
        ),
        observedTransactionHash: lock.observedTransactionHash,
        observedBlockHash: lock.observedBlockHash,
        observedSlot: lock.observedSlot,
        observedBlockNo: lock.observedBlockNo,
        observedChainPointId: pointId(
          lock.observedBlockHash,
          lock.observedBlockNo,
          lock.observedSlot,
        ),
        finalityDepth: anchoredDepth(
          tipHeight,
          Number(lock.observedBlockNo),
          releaseDepth,
        ),
      });

const storeObservationCaches = new WeakMap<FactStore, StoreObservationCache>();

export const observationCacheOf = (store: FactStore): StoreObservationCache => {
  let cache = storeObservationCaches.get(store);
  if (cache === undefined) {
    cache = {
      byDepth: new Map(),
      headers: new Map(),
      queueNodes: new Map(),
    };
    storeObservationCaches.set(store, cache);
  }
  return cache;
};

export const queueUnchangedBetween = async (
  tx: SqlTx,
  fromExclusiveSlot: number,
  toInclusiveSlot: number,
): Promise<boolean> => {
  const outputsChanged = await tx.query(
    `SELECT 1 AS one FROM ${WATCHER_QUEUE_OUTPUTS_TABLE}
     WHERE (from_slot > ? AND from_slot <= ?) OR (to_slot > ? AND to_slot <= ?)
     LIMIT 1`,
    [fromExclusiveSlot, toInclusiveSlot, fromExclusiveSlot, toInclusiveSlot],
  );
  if (outputsChanged.length > 0) return false;
  const faultsChanged = await tx.query(
    `SELECT 1 AS one FROM ${WATCHER_PROTOCOL_INIT_FAULTS_TABLE}
     WHERE (from_slot > ? AND from_slot <= ?) OR (to_slot > ? AND to_slot <= ?)
     LIMIT 1`,
    [fromExclusiveSlot, toInclusiveSlot, fromExclusiveSlot, toInclusiveSlot],
  );
  return faultsChanged.length === 0;
};

export const minUnfinalizedAnchorOf = (
  headers: readonly WatcherStateQueueHeaderObservation[],
  lock: WatcherCorrectionLockObservation | null,
  tipHeight: number,
  releaseDepth: number,
): number | null => {
  let minHeight: number | null = null;
  const consider = (blockNo: string) => {
    const height = Number(blockNo);
    if (tipHeight - height + 1 < releaseDepth) {
      if (minHeight === null || height < minHeight) minHeight = height;
    }
  };
  for (const header of headers) consider(header.observedBlockNo);
  if (lock !== null) consider(lock.observedBlockNo);
  return minHeight;
};
