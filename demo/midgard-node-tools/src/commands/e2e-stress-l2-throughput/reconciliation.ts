import { DatabaseSync } from "node:sqlite";

import {
  normalizeHash,
  type StressStageMetricDbSources,
} from "../stress-stage-metrics.compute-metric-window.js";
import {
  type E2EL2StressChallengerReconciliation,
  probeChallengerHealth,
} from "./reconciliation-challenger.js";

export { type E2EL2StressChallengerReconciliation, probeChallengerHealth };

const SQLITE_TX_ID_CHUNK_SIZE = 900;
const HTTP_TX_STATUS_BATCH_SIZE = 100;
const HTTP_TX_STATUS_CONCURRENCY = 16;
const HTTP_TX_STATUS_TIMEOUT_MS = 30_000;
const SILENT_DROP_SAMPLE_LIMIT = 20;

export type E2EL2StressMgNodeReconciliation = {
  readonly source: "projection_sqlite" | "http_tx_status";
  readonly checkedCount: number;
  readonly committedCount: number;
  readonly acceptedSoftCount: number;
  readonly notFoundCount: number;
};

export type E2EL2StressReconciliation = {
  readonly submitted2xxCount: number;
  readonly mempoolCount: number;
  readonly processedMempoolCount: number;
  readonly journalMemberCount: number;
  readonly landedCommitCount: number;
  readonly rejectedCount: number;
  readonly accountedCount: number;
  readonly silentlyDroppedCount: number;
  readonly silentlyDroppedSample: readonly string[];
  readonly drainCompleted?: boolean;
  readonly mgNode?: E2EL2StressMgNodeReconciliation;
  readonly challenger?: E2EL2StressChallengerReconciliation;
};

const uniqueNormalizedHashes = (
  txHashes: readonly string[],
): readonly string[] => {
  const seen = new Set<string>();
  const out: string[] = [];
  for (const raw of txHashes) {
    const hash = normalizeHash(raw);
    if (!seen.has(hash)) {
      seen.add(hash);
      out.push(hash);
    }
  }
  return out;
};

/**
 * Unique submitted 2xx tx hashes whose block journal has an observed L1
 * landing confirmation (`observedConfirmedAt !== null`). This is the exact
 * population expected to be queryable on `mg-node`.
 */
export const landedCommitTxHashes = (
  submittedTxHashes: readonly string[],
  dbSources: StressStageMetricDbSources,
): readonly string[] => {
  const submittedSet = new Set(uniqueNormalizedHashes(submittedTxHashes));
  const landed = new Set<string>();
  for (const row of dbSources.l1Commits) {
    if (row.observedConfirmedAt === null) continue;
    const hash = normalizeHash(row.txHash);
    if (submittedSet.has(hash)) landed.add(hash);
  }
  return [...landed];
};

/**
 * Restricts a SQL metric snapshot to a subset of normalized tx hashes (used so
 * stage metrics stay bounded by `submittedCount` while reconciliation still
 * accounts for every HTTP 2xx acknowledgement including mismatched responses).
 */
export const filterDbSourcesByTxHashes = (
  dbSources: StressStageMetricDbSources,
  txHashes: readonly string[],
): StressStageMetricDbSources => {
  const allowed = new Set(uniqueNormalizedHashes(txHashes));
  return {
    l2Acceptances: dbSources.l2Acceptances.filter((row) =>
      allowed.has(normalizeHash(row.txHash)),
    ),
    l2Rejections: dbSources.l2Rejections.filter((row) =>
      allowed.has(normalizeHash(row.txHash)),
    ),
    l1Commits: dbSources.l1Commits.filter((row) =>
      allowed.has(normalizeHash(row.txHash)),
    ),
    immutableObservations: dbSources.immutableObservations.filter((row) =>
      allowed.has(normalizeHash(row.txHash)),
    ),
    residue: dbSources.residue.filter((row) =>
      allowed.has(normalizeHash(row.txHash)),
    ),
  };
};

/**
 * True when post-run reconciliation found a confirmed reliability failure
 * (silent drop after completed drain, unhealthy challenger, or landed txs
 * missing from `mg-node`), independent of whichever headline classification won.
 */
export const hasConfirmedReconciliationFailure = (
  reconciliation: E2EL2StressReconciliation | undefined,
): boolean => {
  if (reconciliation === undefined) return false;
  if (
    reconciliation.drainCompleted !== false &&
    reconciliation.silentlyDroppedCount > 0
  ) {
    return true;
  }
  if (reconciliation.challenger?.healthy === false) {
    return true;
  }
  if (
    reconciliation.mgNode !== undefined &&
    reconciliation.mgNode.notFoundCount > 0
  ) {
    return true;
  }
  return false;
};

/**
 * Exact 100% post-run reconciliation of every HTTP 2xx submitted transaction
 * across the sequencer's four durable tables (`mempool`, `processed_mempool`,
 * `pending_block_finalization_txs`, `tx_rejections`), plus optional `mg-node`
 * landed-inclusion and `mg-challenger` health evidence.
 */
export const buildStressReconciliation = ({
  submittedTxHashes,
  dbSources,
  drainCompleted,
  mgNode,
  challenger,
}: {
  readonly submittedTxHashes: readonly string[];
  readonly dbSources: StressStageMetricDbSources;
  readonly drainCompleted?: boolean;
  readonly mgNode?: E2EL2StressMgNodeReconciliation;
  readonly challenger?: E2EL2StressChallengerReconciliation;
}): E2EL2StressReconciliation => {
  const submitted = uniqueNormalizedHashes(submittedTxHashes);
  const submittedSet = new Set(submitted);
  const mempool = new Set<string>();
  const processedMempool = new Set<string>();
  for (const row of dbSources.residue) {
    const hash = normalizeHash(row.txHash);
    if (!submittedSet.has(hash)) continue;
    if (row.source === "mempool") mempool.add(hash);
    else processedMempool.add(hash);
  }
  const journalMembers = new Set<string>();
  const landedCommits = new Set<string>();
  for (const row of dbSources.l1Commits) {
    const hash = normalizeHash(row.txHash);
    if (!submittedSet.has(hash)) continue;
    journalMembers.add(hash);
    if (row.observedConfirmedAt !== null) landedCommits.add(hash);
  }
  const rejected = new Set<string>();
  for (const row of dbSources.l2Rejections) {
    const hash = normalizeHash(row.txHash);
    if (submittedSet.has(hash)) rejected.add(hash);
  }
  const accepted = new Set<string>();
  for (const row of dbSources.l2Acceptances) {
    const hash = normalizeHash(row.txHash);
    if (submittedSet.has(hash)) accepted.add(hash);
  }

  let accountedCount = 0;
  let silentlyDroppedCount = 0;
  const silentlyDroppedSample: string[] = [];
  for (const hash of submitted) {
    if (
      accepted.has(hash) ||
      rejected.has(hash) ||
      journalMembers.has(hash) ||
      mempool.has(hash) ||
      processedMempool.has(hash)
    ) {
      accountedCount += 1;
    } else {
      silentlyDroppedCount += 1;
      if (silentlyDroppedSample.length < SILENT_DROP_SAMPLE_LIMIT) {
        silentlyDroppedSample.push(hash);
      }
    }
  }

  return {
    submitted2xxCount: submitted.length,
    mempoolCount: mempool.size,
    processedMempoolCount: processedMempool.size,
    journalMemberCount: journalMembers.size,
    landedCommitCount: landedCommits.size,
    rejectedCount: rejected.size,
    accountedCount,
    silentlyDroppedCount,
    silentlyDroppedSample,
    ...(drainCompleted === undefined ? {} : { drainCompleted }),
    ...(mgNode === undefined ? {} : { mgNode }),
    ...(challenger === undefined ? {} : { challenger }),
  };
};

/**
 * Reads `mg-node`'s `projection.sqlite` directly in read-only mode to count
 * exact `tx_inclusions` coverage across 100% of `txHashes` in O(N) time.
 */
export const collectMgNodeReconciliationFromSqlite = ({
  dbPath,
  txHashes,
}: {
  readonly dbPath: string;
  readonly txHashes: readonly string[];
}): E2EL2StressMgNodeReconciliation => {
  const unique = uniqueNormalizedHashes(txHashes);
  if (unique.length === 0) {
    return {
      source: "projection_sqlite",
      checkedCount: 0,
      committedCount: 0,
      acceptedSoftCount: 0,
      notFoundCount: 0,
    };
  }
  const db = new DatabaseSync(dbPath, { readOnly: true });
  try {
    db.exec("PRAGMA busy_timeout = 5000;");
    const fullChunkStmt =
      unique.length >= SQLITE_TX_ID_CHUNK_SIZE
        ? db.prepare(
            `SELECT COUNT(*) AS count FROM tx_inclusions WHERE tx_id IN (${Array.from({ length: SQLITE_TX_ID_CHUNK_SIZE }, () => "?").join(",")})`,
          )
        : undefined;
    let committedCount = 0;
    for (
      let offset = 0;
      offset < unique.length;
      offset += SQLITE_TX_ID_CHUNK_SIZE
    ) {
      const slice = unique.slice(offset, offset + SQLITE_TX_ID_CHUNK_SIZE);
      const stmt =
        slice.length === SQLITE_TX_ID_CHUNK_SIZE && fullChunkStmt !== undefined
          ? fullChunkStmt
          : db.prepare(
              `SELECT COUNT(*) AS count FROM tx_inclusions WHERE tx_id IN (${slice.map(() => "?").join(",")})`,
            );
      const row = stmt.get(...slice.map((hash) => Buffer.from(hash, "hex"))) as
        | { readonly count?: number | bigint }
        | undefined;
      committedCount += Number(row?.count ?? 0);
    }
    return {
      source: "projection_sqlite",
      checkedCount: unique.length,
      committedCount,
      acceptedSoftCount: 0,
      notFoundCount: Math.max(0, unique.length - committedCount),
    };
  } finally {
    db.close();
  }
};

/**
 * Queries `mg-node`'s batched `POST /tx-status` endpoint (up to 100 hashes per
 * request) across 100% of `txHashes` with bounded concurrency.
 */
export const collectMgNodeReconciliationFromHttp = async ({
  readEndpoint,
  txHashes,
  fetchImpl = fetch,
}: {
  readonly readEndpoint: string;
  readonly txHashes: readonly string[];
  readonly fetchImpl?: typeof fetch;
}): Promise<E2EL2StressMgNodeReconciliation> => {
  const unique = uniqueNormalizedHashes(txHashes);
  if (unique.length === 0) {
    return {
      source: "http_tx_status",
      checkedCount: 0,
      committedCount: 0,
      acceptedSoftCount: 0,
      notFoundCount: 0,
    };
  }
  const batches: (readonly string[])[] = [];
  for (
    let offset = 0;
    offset < unique.length;
    offset += HTTP_TX_STATUS_BATCH_SIZE
  ) {
    batches.push(unique.slice(offset, offset + HTTP_TX_STATUS_BATCH_SIZE));
  }
  const baseUrl = readEndpoint.replace(/\/+$/u, "");
  let nextBatch = 0;
  let committedCount = 0;
  let acceptedSoftCount = 0;
  let notFoundCount = 0;

  const workerCount = Math.min(HTTP_TX_STATUS_CONCURRENCY, batches.length);
  await Promise.all(
    Array.from({ length: workerCount }, async () => {
      while (nextBatch < batches.length) {
        const batch = batches[nextBatch]!;
        nextBatch += 1;
        const controller = new AbortController();
        const timer = setTimeout(
          () => controller.abort(),
          HTTP_TX_STATUS_TIMEOUT_MS,
        );
        timer.unref?.();
        let response: Response;
        let payload: {
          readonly results?: readonly { readonly status?: string }[];
        };
        try {
          response = await fetchImpl(`${baseUrl}/tx-status`, {
            method: "POST",
            headers: { "content-type": "application/json" },
            body: JSON.stringify({ txHashes: batch }),
            signal: controller.signal,
          });
          if (!response.ok) {
            throw new Error(
              `mg-node POST /tx-status returned ${response.status.toString()}`,
            );
          }
          payload = (await response.json()) as {
            readonly results?: readonly { readonly status?: string }[];
          };
        } finally {
          clearTimeout(timer);
        }
        const results = Array.isArray(payload.results) ? payload.results : [];
        if (results.length !== batch.length) {
          throw new Error(
            `mg-node POST /tx-status returned ${results.length.toString()} results for ${batch.length.toString()} hashes`,
          );
        }
        for (const entry of results) {
          if (entry.status === "committed") committedCount += 1;
          else if (entry.status === "accepted") acceptedSoftCount += 1;
          else notFoundCount += 1;
        }
      }
    }),
  );

  return {
    source: "http_tx_status",
    checkedCount: unique.length,
    committedCount,
    acceptedSoftCount,
    notFoundCount,
  };
};
