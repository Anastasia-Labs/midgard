import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import type { WatcherStateQueueHeaderObservation } from "@al-ft/midgard-replica/state-queue";
import { DA_AVAILABILITY_VALIDITY_LOOKAHEAD_MS } from "@al-ft/midgard-sdk/da";

import { watcherAvailabilityAuthenticatedOpenDeadline } from "./runtime.read-attempt.js";
import type { WatcherPendingAvailability } from "./runtime.release-watcher-availability-workflows.js";

type Probe = { readonly commitment: string; served: boolean };

/**
 * Keep one turn per live attestation, never its bytes or a challenge verdict.
 * A served copy lets classification try its own verified fetch between turns.
 * Only a fresh request can put a header into this pass's Open selection.
 */
export const publicDaProbes = () => {
  const turns = new Map<string, Probe>();
  return {
    clear: () => turns.clear(),
    select: (
      headers: readonly WatcherStateQueueHeaderObservation[],
      pending: Map<string, WatcherPendingAvailability>,
      urgent: readonly string[] = [],
    ) => {
      const live = new Map(headers.map((h) => [h.headerHash, h.daCommitment]));
      const served: string[] = [];
      const retry: string[] = [];
      for (const [hash, probe] of turns) {
        if (live.get(hash) !== probe.commitment) turns.delete(hash);
        else (probe.served ? served : retry).push(hash);
      }
      // The oldest unseen append drains cold history. The newest keeps
      // arriving headers independent of it. Rotate misses and successes
      // separately so a persistent refusal cannot pin either queue.
      const unseen = [...live.keys()].filter((hash) => !turns.has(hash));
      const n = MAX_COMMIT_BLOCKS;
      // Interleave turns so slow old peers do not occupy every slot
      // before any arriving or time-critical request can start.
      const due = new Set<string>();
      const lanes = [
        urgent.slice(0, 2 * n),
        unseen.slice(-n),
        unseen.slice(0, n),
        retry.slice(0, n),
        served.slice(0, n),
      ];
      for (let i = 0; i < 2 * n; i++) {
        for (const lane of lanes) if (i < lane.length) due.add(lane[i]!);
      }
      for (const hash of served) if (!due.has(hash)) pending.delete(hash);
      const selected = new Map<string, Probe>();
      for (const hash of due) {
        const commitment = live.get(hash)!;
        // A failed, cancelled or timed-out refresh must leave this header
        // pending. Reinsert at the end even on failure.
        const probe = { commitment, served: false };
        turns.delete(hash);
        turns.set(hash, probe);
        selected.set(hash, probe);
      }
      return selected;
    },
  };
};

/** A slow probe occupies one envelope slot while the others keep
 * reading. Return outcomes in canonical order for action selection. */
export const readProbes = async <T>(
  hashes: readonly string[],
  selected: ReadonlyMap<string, Probe>,
  read: (hash: string) => Promise<T>,
) => {
  const positions = new Map(hashes.map((hash, index) => [hash, index]));
  const order = [
    ...[...selected.keys()].filter((hash) => positions.has(hash)),
    ...hashes.filter((hash) => !selected.has(hash)),
  ];
  const results = new Array<PromiseSettledResult<T>>(hashes.length);
  let next = 0;
  const worker = async () => {
    while (next < order.length) {
      const hash = order[next++]!;
      const position = positions.get(hash)!;
      try {
        results[position] = { status: "fulfilled", value: await read(hash) };
      } catch (reason) {
        results[position] = { status: "rejected", reason };
      }
    }
  };
  await Promise.all(
    Array.from({ length: Math.min(MAX_COMMIT_BLOCKS, order.length) }, worker),
  );
  return results;
};

export const openProbePlan = (
  atRelease: ReturnType<typeof publicDaProbes>,
  headers: readonly WatcherStateQueueHeaderObservation[],
  pending: Map<string, WatcherPendingAvailability>,
  requestTimeoutMs: number,
) => {
  const attested = [];
  const deadlines = new Map<string, number>();
  const urgent = [];
  // Allow a follower wake, a read attempt and the validity windows of
  // preparation and Open even after an earlier success.
  const urgentBefore =
    Date.now() + requestTimeoutMs + 3 * DA_AVAILABILITY_VALIDITY_LOOKAHEAD_MS;
  for (const header of headers) {
    const { headerHash } = header;
    if (!pending.has(headerHash) || header.availabilityChallenge !== null)
      continue;
    const deadline = watcherAvailabilityAuthenticatedOpenDeadline(header);
    // After Open the classifier may still fetch its own copy.
    if (deadline <= Date.now()) pending.set(headerHash, "open_expired");
    else {
      attested.push(header);
      deadlines.set(headerHash, deadline);
      if (deadline <= urgentBefore) urgent.push(headerHash);
    }
  }
  const selectedProbes = atRelease.select(attested, pending, urgent);

  return { deadlines, selectedProbes };
};
