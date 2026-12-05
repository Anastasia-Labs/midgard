/**
 * The encoding of a checked transaction's Phase A candidate, made where the
 * transaction is checked and read back where it is judged against the ledger:
 * by Phase B, and by a block commit. These two functions are the only code
 * that knows the encoding.
 *
 * The encoding leaves out the transaction's bytes, which travel beside it,
 * and its arrival sequence and creation time, which the reader assigns:
 * decoding takes all three from its caller. Decoded byte fields are views
 * over the encoded bytes, not copies.
 */
import * as v8 from "node:v8";

import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import {
  deserializePhaseACandidate,
  serializePhaseACandidate,
  type WirePhaseACandidateV1,
} from "@al-ft/midgard-validation/wire";

type EncodedSubmission = Pick<
  WirePhaseACandidateV1["submission"],
  "sourceKind"
>;

type EncodedCandidate = Omit<WirePhaseACandidateV1, "arena" | "submission"> & {
  readonly submission: EncodedSubmission;
};

export const encodeCheckedCandidate = (
  candidate: PhaseAValidatedTx,
): Buffer => {
  // Each byte field is written out by itself, so the arena that backs them
  // for a worker transfer would be a second copy of them all.
  const { arena, submission, ...fields } = serializePhaseACandidate(candidate, {
    omitTxCbor: true,
  });
  const encoded: EncodedCandidate = {
    ...fields,
    submission: { sourceKind: submission.sourceKind },
  };
  return v8.serialize(encoded);
};

/** The candidate `encoded` holds, of the transaction `txCbor`, arriving at
 * `arrivalSeq` and created at `createdAt`. */
export const decodeCheckedCandidate = (
  encoded: Uint8Array,
  tx: {
    readonly txCbor: Buffer;
    readonly arrivalSeq: bigint;
    readonly createdAt: Date;
  },
): PhaseAValidatedTx => {
  const candidate = v8.deserialize(encoded) as EncodedCandidate;
  return deserializePhaseACandidate({
    ...candidate,
    submission: { ...candidate.submission, ...tx },
  });
};
