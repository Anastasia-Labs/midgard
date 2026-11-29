/**
 * Commit material: what a block commit derives from one normal transaction's
 * own bytes, kept with the transaction's delta so the commit reads it instead
 * of deriving it again.
 *
 * Every input to it (the code, the consensus profile, the network id and the
 * fee parameters) is fixed for one node process, so material is valid only
 * for the process that wrote it: node start clears it
 * (`MempoolTxDeltasDB.clearMaterial`). A row holds material only once the
 * transaction passed Phase A, so the commit builds its Phase A candidate from
 * the decode alone.
 */
import type { MidgardConsensusProfile } from "@al-ft/midgard-core/consensus-profile";
import { encodeTransitionEventKeyCbor } from "@al-ft/midgard-fault-proofs/block-replay";
import { decodeMidgardSubmittedNativeTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { buildPhaseAValidatedTx } from "@al-ft/midgard-validation/validation-candidate";

import * as Ledger from "../database/utils/ledger.js";
import { ledgerOutputToInsertBatchOp } from "./ledger-delta.js";
import { l2TransactionTraceEventKey } from "./trace-events.js";
import { transactionRootValue } from "./transaction-root-value.js";
import { validationTraceValueCbor } from "./validation-trace.js";

export type CommitMaterial = {
  /** The transaction's value in the block's transaction root. */
  readonly rootValue: Buffer;
  /** Its validation-trace value as an accepted normal transaction. */
  readonly traceValue: Buffer;
  /** The UTxO-trie leaf value of each produced output, by output index. */
  readonly leaves: readonly Buffer[];
};

export const deriveCommitMaterial = (input: {
  readonly txId: Buffer;
  readonly txCbor: Buffer;
  readonly produced: readonly Ledger.MinimalEntry[];
  readonly consensusProfile: MidgardConsensusProfile;
}): CommitMaterial => ({
  rootValue: transactionRootValue(input.txCbor, input.consensusProfile),
  traceValue: validationTraceValueCbor({
    eventKeyCbor: encodeTransitionEventKeyCbor(
      l2TransactionTraceEventKey(input.txId),
    ),
    canonicalTransactionCbor: input.txCbor,
    sourceKind: "normal",
    verdict: "accepted",
    rejectionReason: null,
  }),
  leaves: input.produced.map(
    (row) =>
      ledgerOutputToInsertBatchOp({
        outRef: row[Ledger.Columns.OUTREF],
        outputCbor: row[Ledger.Columns.OUTPUT],
      }).value,
  ),
});

/**
 * `[u32 length][rootValue][u32 length][traceValue]`, then each leaf as
 * `[u32 length][bytes]` to the end. Lengths are little-endian.
 */
export const encodeCommitMaterial = (material: CommitMaterial): Buffer => {
  const parts = [material.rootValue, material.traceValue, ...material.leaves];
  const out = Buffer.allocUnsafe(
    parts.reduce((size, part) => size + 4 + part.length, 0),
  );
  let at = 0;
  for (const part of parts) {
    out.writeUInt32LE(part.length, at);
    part.copy(out, at + 4);
    at += 4 + part.length;
  }
  return out;
};

/** The material in `bytes`, or undefined when they do not frame as material. */
export const decodeCommitMaterial = (
  bytes: Buffer,
): CommitMaterial | undefined => {
  const parts: Buffer[] = [];
  let at = 0;
  while (at < bytes.length) {
    if (bytes.length - at < 4) return undefined;
    const end = at + 4 + bytes.readUInt32LE(at);
    if (end > bytes.length) return undefined;
    parts.push(bytes.subarray(at + 4, end));
    at = end;
  }
  if (parts.length < 2) return undefined;
  const [rootValue, traceValue, ...leaves] = parts;
  return { rootValue: rootValue!, traceValue: traceValue!, leaves };
};

/**
 * The Phase A candidate of a normal transaction that passed Phase A, as Phase A
 * builds it, or undefined when it cannot be built from the bytes alone.
 */
export const admittedPhaseACandidate = (input: {
  readonly txCbor: Buffer;
  readonly arrivalSeq: bigint;
  readonly createdAt: Date;
  readonly expectedNetworkId: bigint;
}): PhaseAValidatedTx | undefined => {
  try {
    const { submittedTx } = decodeMidgardSubmittedNativeTxFromCanonicalCbor(
      input.txCbor,
    );
    return buildPhaseAValidatedTx({
      sourceKind: "normal",
      ledgerTx: submittedTx.ledgerTx,
      expectedNetworkId: input.expectedNetworkId,
      txCbor: submittedTx.txCbor,
      arrivalSeq: input.arrivalSeq,
      createdAt: input.createdAt,
      redeemerWitnessHash: submittedTx.commitments.redeemerWitnessHash,
    });
  } catch {
    return undefined;
  }
};
