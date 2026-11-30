import type { MidgardConsensusProfile } from "@al-ft/midgard-core/consensus-profile";
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { runPhaseBValidationWithPatch } from "@al-ft/midgard-validation";
import { evaluateMidgardCekVerdictAsync } from "@al-ft/midgard-validation/phase-b";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";

/** Classify normal block candidates. A failure stays Phase B's own, so the
 * commit can tell a transaction's failure from the node's. */
export const evaluateNormalBlockCandidates = (input: {
  readonly candidates: readonly PhaseAValidatedTx[];
  readonly state: Map<string, Buffer>;
  readonly blockSlot: bigint;
  readonly l1SlotConfig: L1SlotConfig;
  readonly bucketConcurrency: number;
  readonly consensusProfile: MidgardConsensusProfile;
}) =>
  runPhaseBValidationWithPatch(input.candidates, input.state, {
    nowCardanoSlotNo: input.blockSlot,
    l1SlotConfig: input.l1SlotConfig,
    bucketConcurrency: input.bucketConcurrency,
    enforceScriptBudget: true,
    evaluateCekVerdict: evaluateMidgardCekVerdictAsync,
    maxScriptExecutionSteps:
      input.consensusProfile.limits.maxValidationMachineStepCount,
  });
