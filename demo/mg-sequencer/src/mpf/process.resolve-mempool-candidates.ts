import { Effect, Metric } from "effect";

import * as TxRejectionsDB from "../database/txRejections.js";
import * as Tx from "../database/utils/tx.js";
import {
  commitTxDeltaCacheHitCounter,
  commitTxDeltaFallbackDecodedCounter,
  resolveTxDeltaForCommit,
} from "./commit-rejection.js";
import { type DecodedMempoolTxForCommit } from "./mempool-order.js";
import { logCommitMpfPhaseTiming } from "./process.log-commit-mpf-phase-timing.js";
import { type ProcessMpfsConfig } from "./process-config.js";

/**
 * The UTxO delta of every mempool candidate, from the mempool's stored deltas
 * where it kept one. A transaction that does not decode is rejected instead.
 */
export const resolveMempoolCandidates = (
  mempoolTxs: readonly Tx.EntryWithTimeStamp[],
  config: Pick<ProcessMpfsConfig, "txDeltas">,
) =>
  Effect.gen(function* () {
    const rejectedTxHashes: Buffer[] = [];
    const rejectionEntries: TxRejectionsDB.EntryNoTimestamp[] = [];
    const decodedMempoolTxs: DecodedMempoolTxForCommit[] = [];
    let txDeltaCacheHitCount = 0;
    let txDeltaFallbackDecodedCount = 0;
    const { deltas: txDeltasByTxHash, material: materialByTxHash } =
      config.txDeltas;
    let materialHitCount = 0;
    const txDeltaResolutionStartedAtMs = Date.now();
    yield* Effect.logInfo("🔹 Going through mempool txs and finding roots...");
    for (const entry of mempoolTxs) {
      const txHash = entry[Tx.Columns.TX_ID];
      const txCbor = entry[Tx.Columns.TX];
      const txHashHex = txHash.toString("hex");
      const cached = txDeltasByTxHash.get(txHashHex);
      let delta;
      if (cached !== undefined) {
        txDeltaCacheHitCount += 1;
        delta = cached;
      } else {
        const resolved = yield* resolveTxDeltaForCommit(entry, undefined).pipe(
          Effect.withSpan("resolveTxDeltaForCommit"),
        );
        if (resolved._tag === "Rejected") {
          rejectedTxHashes.push(Buffer.from(txHash));
          rejectionEntries.push(resolved.rejection);
          yield* Effect.logWarning(
            `Skipping malformed mempool tx ${txHashHex}: ${resolved.rejection[TxRejectionsDB.Columns.REJECT_DETAIL]}`,
          );
          continue;
        }
        txDeltaFallbackDecodedCount += 1;
        delta = resolved;
      }
      if (materialByTxHash.has(txHashHex)) materialHitCount += 1;
      decodedMempoolTxs.push({
        entry,
        txHash,
        txCbor,
        spent: delta.spent,
        produced: delta.produced,
      });
    }
    yield* Metric.incrementBy(
      commitTxDeltaCacheHitCounter,
      BigInt(txDeltaCacheHitCount),
    );
    yield* Metric.incrementBy(
      commitTxDeltaFallbackDecodedCounter,
      BigInt(txDeltaFallbackDecodedCount),
    );
    yield* logCommitMpfPhaseTiming(
      "tx_delta_resolution",
      txDeltaResolutionStartedAtMs,
      {
        candidate_tx_count: mempoolTxs.length,
        decoded_tx_count: decodedMempoolTxs.length,
        cache_hit_tx_count: txDeltaCacheHitCount,
        fallback_decoded_tx_count: txDeltaFallbackDecodedCount,
        rejected_tx_count: rejectedTxHashes.length,
        material_hit_count: materialHitCount,
        material_miss_count: decodedMempoolTxs.length - materialHitCount,
      },
    );
    return { decodedMempoolTxs, rejectedTxHashes, rejectionEntries };
  });
