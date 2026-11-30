/**
 * Commit material: a checked normal transaction's Phase A candidate and what
 * a block commit derives from the transaction's own bytes. The submit check
 * makes it once (`deriveCommitMaterial`); the pending pool carries it to
 * Phase B, which reads the candidate, and an accepted transaction's delta
 * keeps it so the commit reads it instead of validating and deriving again.
 *
 * Every input to it (the code, the consensus profile, the network id and the
 * fee parameters) is fixed for one node process, so material is valid only
 * for the process that wrote it: node start clears it
 * (`MempoolTxDeltasDB.clearMaterial`).
 */
import type { MidgardNativeTxFull } from "@al-ft/midgard-core/codec";
import {
  encodeTransitionEventKeyCbor,
  encodeValidatedTransactionRootValue,
} from "@al-ft/midgard-fault-proofs/block-replay";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";

import * as Ledger from "../database/utils/ledger.js";
import {
  decodeCheckedCandidate,
  encodeCheckedCandidate,
} from "./checked-candidate.js";
import { ledgerOutputToInsertBatchOp } from "./ledger-delta.js";
import { l2TransactionTraceEventKey } from "./trace-events.js";
import { validationTraceValueCbor } from "./validation-trace.js";

export type CommitMaterial = {
  /** The transaction's value in the block's transaction root. */
  readonly rootValue: Buffer;
  /** Its validation-trace value as an accepted normal transaction. */
  readonly traceValue: Buffer;
  /** Its Phase A candidate, encoded by `encodeCheckedCandidate`. */
  readonly candidate: Buffer;
  /** The UTxO-trie leaf value of each produced output, by output index. */
  readonly leaves: readonly Buffer[];
};

/**
 * The material of a transaction that passed Phase A as `candidate`; `nativeTx`
 * is the canonical decode of its bytes that passed the consensus check.
 */
export const deriveCommitMaterial = (
  candidate: PhaseAValidatedTx,
  nativeTx: MidgardNativeTxFull,
): CommitMaterial => {
  const txCbor = candidate.submission.txCbor;
  return {
    rootValue: encodeValidatedTransactionRootValue(nativeTx),
    traceValue: validationTraceValueCbor({
      eventKeyCbor: encodeTransitionEventKeyCbor(
        l2TransactionTraceEventKey(candidate.ledgerTx.txId),
      ),
      canonicalTransactionCbor: txCbor,
      sourceKind: "normal",
      verdict: "accepted",
      rejectionReason: null,
    }),
    candidate: encodeCheckedCandidate(candidate),
    leaves: candidate.graph.produced.map(
      (row) =>
        ledgerOutputToInsertBatchOp({
          outRef: row[Ledger.Columns.OUTREF],
          outputCbor: row[Ledger.Columns.OUTPUT],
        }).value,
    ),
  };
};

/**
 * `[u32 length][rootValue][u32 length][traceValue][u32 length][candidate]`,
 * then each leaf as `[u32 length][bytes]` to the end. Lengths are
 * little-endian.
 */
export const encodeCommitMaterial = (material: CommitMaterial): Buffer => {
  const parts = [
    material.rootValue,
    material.traceValue,
    material.candidate,
    ...material.leaves,
  ];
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
  if (parts.length < 3) return undefined;
  const [rootValue, traceValue, candidate, ...leaves] = parts;
  return {
    rootValue: rootValue!,
    traceValue: traceValue!,
    candidate: candidate!,
    leaves,
  };
};

/** The Phase A candidate encoded material holds, of the transaction `tx`
 * (`decodeCheckedCandidate`); it reads no other part of the material. */
export const candidateOfEncodedMaterial = (
  bytes: Uint8Array,
  tx: Parameters<typeof decodeCheckedCandidate>[1],
): PhaseAValidatedTx => {
  const buffer = Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);
  let at = 0;
  for (let skipped = 0; skipped < 2; skipped += 1)
    at += 4 + buffer.readUInt32LE(at);
  return decodeCheckedCandidate(
    buffer.subarray(at + 4, at + 4 + buffer.readUInt32LE(at)),
    tx,
  );
};
