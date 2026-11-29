/**
 * The encoding of a checked transaction's Phase A candidate, made where the
 * transaction is checked and read back where its batch is judged against the
 * ledger. These two functions are the only code that knows the encoding.
 *
 * The encoding leaves out the transaction's bytes, which travel beside it,
 * and its arrival sequence and admission time, which the pending pool
 * assigns: decoding takes all three from the pending tx. Decoded byte fields
 * are views over the encoded bytes, not copies.
 */
import * as v8 from "node:v8";

import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import {
  deserializePhaseACandidate,
  serializePhaseACandidate,
  type WirePhaseACandidateV1,
} from "@al-ft/midgard-validation/wire";

import type { PendingTx } from "../../services/pending-pool.js";

type EncodedSubmission = Pick<
  WirePhaseACandidateV1["submission"],
  "sourceKind"
>;

type EncodedCandidate = Omit<WirePhaseACandidateV1, "submission"> & {
  readonly submission: EncodedSubmission;
};

export const encodeCheckedCandidate = (
  candidate: PhaseAValidatedTx,
): Uint8Array => {
  const wire = serializePhaseACandidate({
    ...candidate,
    submission: { ...candidate.submission, txCbor: Buffer.alloc(0) },
  });
  const encoded: EncodedCandidate = {
    ...wire,
    submission: { sourceKind: wire.submission.sourceKind },
  };
  return v8.serialize(encoded);
};

/** The Phase A candidate of a tx taken from the pending pool: it arrived at
 * its admission order, at its admission time. */
export const decodeCheckedCandidate = (tx: PendingTx): PhaseAValidatedTx => {
  const encoded = v8.deserialize(tx.candidate) as EncodedCandidate;
  return deserializePhaseACandidate({
    ...encoded,
    submission: {
      ...encoded.submission,
      txCbor: tx.txCbor,
      arrivalSeq: BigInt(tx.seq),
      createdAt: new Date(tx.admittedAtMs),
    },
  });
};
