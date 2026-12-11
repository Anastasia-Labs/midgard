import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  advanceMmrPeaks,
  appendMmrLeafToPeaks,
  buildEventBlockProof,
  buildEventBlockProofs,
  buildMmrAppendWitness,
  buildMmrAppendWitnessFromPeaks,
  buildMmrAppendWitnessWithRoot,
  computeMmrPeaks,
  computeMmrRoot,
  EMPTY_MMR_PEAK_STATE,
  type EventBlockProof,
  type EventBlockProofJson,
  eventBlockProofToJson,
  headerNeedsMmrEntry,
  MMR_EMPTY_ROOT,
  mmrAppendRoot,
  type MmrAppendWitness,
  type MmrLeafInput,
  type MmrPeakAdvance,
  type MmrPeakAppendResult,
  mmrPeakHeights,
  type MmrPeakState,
  mmrRootFromPeaks,
  mmrVerifyEventBlockProof,
  parseEventBlockProofJson,
} from "@al-ft/midgard-core/mmr";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "./common.js";

export {
  advanceMmrPeaks,
  appendMmrLeafToPeaks,
  buildEventBlockProof,
  buildEventBlockProofs,
  buildMmrAppendWitness,
  buildMmrAppendWitnessFromPeaks,
  buildMmrAppendWitnessWithRoot,
  computeMmrPeaks,
  computeMmrRoot,
  EMPTY_MMR_PEAK_STATE,
  type EventBlockProof,
  type EventBlockProofJson,
  eventBlockProofToJson,
  headerNeedsMmrEntry,
  MMR_EMPTY_ROOT,
  mmrAppendRoot,
  type MmrAppendWitness,
  type MmrLeafInput,
  type MmrPeakAdvance,
  type MmrPeakAppendResult,
  mmrPeakHeights,
  type MmrPeakState,
  mmrRootFromPeaks,
  mmrVerifyEventBlockProof,
  parseEventBlockProofJson,
};

export const MmrAppendWitnessDataSchema = Data.Object({
  carry_peaks: Data.Array(H32Schema),
  tail_bag: H32Schema,
});

export type MmrAppendWitnessData = Data.Static<
  typeof MmrAppendWitnessDataSchema
>;

export const MmrAppendWitnessData = asDataType<MmrAppendWitnessData>(
  MmrAppendWitnessDataSchema,
);

export const EventBlockProofDataSchema = Data.Object({
  withdrawals_root: H32Schema,
  forced_transactions_root: H32Schema,
  path_bits: Data.Integer({ minimum: 0 }),
  siblings: Data.Array(H32Schema),
  prefix_peaks: Data.Array(H32Schema),
  tail_bag: H32Schema,
});

export type EventBlockProofData = Data.Static<typeof EventBlockProofDataSchema>;

export const EventBlockProofData = asDataType<EventBlockProofData>(
  EventBlockProofDataSchema,
);

export const WithdrawalBlockWitnessDataSchema = Data.Object({
  block_proof: EventBlockProofDataSchema,
  phas_root: H32Schema,
  count: Data.Integer({ minimum: 1 }),
});

export type WithdrawalBlockWitnessData = Data.Static<
  typeof WithdrawalBlockWitnessDataSchema
>;

export const WithdrawalBlockWitnessData =
  asDataType<WithdrawalBlockWitnessData>(WithdrawalBlockWitnessDataSchema);

export const toMmrAppendWitnessData = (
  witness: MmrAppendWitness,
): MmrAppendWitnessData => ({
  carry_peaks: [...witness.carryPeaks],
  tail_bag: witness.tailBag,
});

export const toEventBlockProofData = (
  proof: EventBlockProof,
): EventBlockProofData => ({
  withdrawals_root: proof.withdrawalsRoot,
  forced_transactions_root: proof.forcedTransactionsRoot,
  path_bits: proof.pathBits,
  siblings: [...proof.siblings],
  prefix_peaks: [...proof.prefixPeaks],
  tail_bag: proof.tailBag,
});

export const toWithdrawalBlockWitnessData = (
  blockProof: EventBlockProof,
  phasRoot: string,
  count: bigint,
): WithdrawalBlockWitnessData => ({
  block_proof: toEventBlockProofData(blockProof),
  phas_root: phasRoot,
  count,
});
