import { type Cause, Effect } from "effect";

import * as TxRejectionsDB from "../database/txRejections.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Tx from "../database/utils/tx.js";
import { attempt } from "./commit-rejection.evict-uncommittable-normal-txs.js";
import {
  COMMIT_REJECT_CODE_FORCED_TRANSACTION_INPUT,
  COMMIT_REJECT_CODE_SAME_BLOCK_DEPOSIT_INPUT,
  COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
} from "./commit-rejection.js";
import { encodeTransactionRootValue } from "./ledger-hydration.js";
import { type DecodedMempoolTxForCommit } from "./mempool-order.js";
import { type ProcessMpfsConfig } from "./process-config.js";

/** A mempool transaction that may enter the block. */
export type NormalCandidate = DecodedMempoolTxForCommit & {
  readonly rootValue: Buffer;
};

/**
 * The normal transactions that may enter the block, in mempool order. One a
 * later commit stage evicted, or that spends an output this block's
 * withdrawals or forced transactions consume or its deposits only produce, is
 * rejected here.
 */
export const screenNormalCandidates = ({
  decodedMempoolTxs,
  config,
  withdrawnOutRefHexes,
  forcedSpentOutRefHexes,
  sameBlockDepositOutputsByOutRef,
  rejectNormalTx,
  rejectOwnFailure,
}: {
  readonly decodedMempoolTxs: readonly DecodedMempoolTxForCommit[];
  readonly config: Pick<ProcessMpfsConfig, "commitEvictions" | "txDeltas">;
  readonly withdrawnOutRefHexes: ReadonlySet<string>;
  readonly forcedSpentOutRefHexes: ReadonlySet<string>;
  readonly sameBlockDepositOutputsByOutRef: ReadonlyMap<string, Buffer>;
  readonly rejectNormalTx: (
    rejection: TxRejectionsDB.EntryNoTimestamp,
  ) => Effect.Effect<void>;
  readonly rejectOwnFailure: <E, E2>(
    txId: Uint8Array,
    stage: string,
    cause: Cause.Cause<E>,
    rerun: Effect.Effect<unknown, E2>,
  ) => Effect.Effect<void, DatabaseError>;
}) =>
  Effect.gen(function* () {
    const processedMempoolTxs: Tx.EntryWithTimeStamp[] = [];
    const { material: materialByTxHash } = config.txDeltas;
    const decodedByTxHash = new Map<string, NormalCandidate>();

    for (const decoded of decodedMempoolTxs) {
      const txHashHex = decoded.txHash.toString("hex");
      const eviction = config.commitEvictions?.get(txHashHex);
      if (eviction !== undefined) {
        yield* rejectNormalTx({
          [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
          [TxRejectionsDB.Columns.REJECT_CODE]: eviction.code,
          [TxRejectionsDB.Columns.REJECT_DETAIL]: eviction.detail,
        });
        continue;
      }
      const withdrawnOutRef =
        withdrawnOutRefHexes.size === 0
          ? undefined
          : decoded.spent.find((outRef) =>
              withdrawnOutRefHexes.has(outRef.toString("hex")),
            );
      if (withdrawnOutRef !== undefined) {
        yield* rejectNormalTx({
          [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
          [TxRejectionsDB.Columns.REJECT_CODE]:
            COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
          [TxRejectionsDB.Columns.REJECT_DETAIL]:
            `Transaction spends L2 outref ${withdrawnOutRef.toString(
              "hex",
            )}, which is consumed by a valid withdrawal in the same block window`,
        });
        continue;
      }
      const forcedSpentOutRef =
        forcedSpentOutRefHexes.size === 0
          ? undefined
          : decoded.spent.find((outRef) =>
              forcedSpentOutRefHexes.has(outRef.toString("hex")),
            );
      if (forcedSpentOutRef !== undefined) {
        yield* rejectNormalTx({
          [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
          [TxRejectionsDB.Columns.REJECT_CODE]:
            COMMIT_REJECT_CODE_FORCED_TRANSACTION_INPUT,
          [TxRejectionsDB.Columns.REJECT_DETAIL]:
            `Transaction spends L2 outref ${forcedSpentOutRef.toString(
              "hex",
            )}, which is consumed by a valid forced transaction earlier in the same block`,
        });
        continue;
      }
      const sameBlockDepositInput =
        sameBlockDepositOutputsByOutRef.size === 0
          ? undefined
          : decoded.spent.find((outRef) =>
              sameBlockDepositOutputsByOutRef.has(outRef.toString("hex")),
            );
      if (sameBlockDepositInput !== undefined) {
        yield* rejectNormalTx({
          [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
          [TxRejectionsDB.Columns.REJECT_CODE]:
            COMMIT_REJECT_CODE_SAME_BLOCK_DEPOSIT_INPUT,
          [TxRejectionsDB.Columns.REJECT_DETAIL]:
            `Transaction spends L2 outref ${sameBlockDepositInput.toString(
              "hex",
            )}, which is produced by a deposit that executes later in the same block window`,
        });
        continue;
      }

      // The transaction root value depends only on the transaction's bytes.
      let rootValue = materialByTxHash.get(txHashHex)?.rootValue;
      if (rootValue === undefined) {
        const derive = () =>
          Effect.try(() => encodeTransactionRootValue(decoded.txCbor));
        const committable = yield* attempt(derive());
        if (!committable.ok) {
          yield* rejectOwnFailure(
            decoded.txHash,
            "Transaction root derivation",
            committable.cause,
            derive(),
          );
          continue;
        }
        rootValue = committable.value;
      }
      decodedByTxHash.set(txHashHex, { ...decoded, rootValue });
      processedMempoolTxs.push(decoded.entry);
    }
    return { decodedByTxHash, processedMempoolTxs };
  });
