import type { Columns } from "../../database/pendingBlockFinalizations.columns.js";
import type { Record } from "../../database/pendingBlockFinalizations.parse-ledger-delta.js";
import type {
  NativeMpfOwnerService,
  PersistedNativeMpfReplay,
} from "./protocol.js";

type Journal = Pick<
  Record,
  | Columns.APPEND_INDEX
  | Columns.HEADER_HASH
  | Columns.BASE_TAIL_HEADER_HASH
  | Columns.INTENDED_TX_HASH
  | "nativeMpfReplay"
>;

/**
 * A signed append can still land. Its handle spans the whole append, but
 * merged or processed children have already left the live journal. Match
 * the remaining suffix by submission and replay only from the durable root.
 * An unsigned preparation is discarded by the next commit attempt.
 */
export const recoverNativeMpfJournals = async (
  owner: Pick<NativeMpfOwnerService, "recover" | "currentDurableRoot">,
  journals: readonly Journal[],
  submitted?: { readonly submittedTxHash: string; readonly baseRoot: string },
): Promise<boolean> => {
  const first = journals[0];
  if (!submitted && journals.every((row) => row.intended_tx_hash == null))
    return false;
  const hash = first?.intended_tx_hash;
  if (
    first === undefined ||
    hash == null ||
    (submitted && submitted.submittedTxHash !== hash.toString("hex"))
  )
    throw new Error("Native MPF journal mismatch after submission");

  // Check the whole chain before advancing the marker for its first child.
  const replays: PersistedNativeMpfReplay[] = journals.map((row, i) => {
    const replay = row.nativeMpfReplay;
    if (!replay)
      throw new Error("Signed journal is missing native replay data");
    const previous = journals[i - 1];
    if (
      !row.intended_tx_hash?.equals(hash) ||
      (previous &&
        (row.append_index !== previous.append_index + 1 ||
          !row.base_tail_header_hash.equals(previous.header_hash) ||
          !previous.nativeMpfReplay?.candidateRoot.equals(replay.baseRoot))) ||
      (submitted &&
        row.append_index === 0 &&
        replay.baseRoot.toString("hex") !== submitted.baseRoot)
    )
      throw new Error("Native MPF journal mismatch in live append");
    return {
      ...replay,
      ownerBinarySha256: replay.ownerBinarySha256.toString("hex"),
      baseRoot: replay.baseRoot.toString("hex"),
      candidateRoot: replay.candidateRoot.toString("hex"),
      eventLogDigest: replay.eventLogDigest.toString("hex"),
    };
  });
  const durable = owner.currentDurableRoot();
  // Recovery may itself be interrupted after any promotion. The owner's
  // idempotent candidate check verifies the boundary log even at the tip.
  const index = replays
    .map((replay) => replay.candidateRoot)
    .lastIndexOf(durable);
  if (index < 0 && replays[0]!.baseRoot !== durable)
    throw new Error("Native MPF durable root is outside the live append");
  for (const replay of replays.slice(Math.max(0, index)))
    await owner.recover(replay);
  return true;
};
