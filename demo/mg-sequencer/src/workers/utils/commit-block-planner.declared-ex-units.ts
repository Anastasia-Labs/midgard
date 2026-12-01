import {
  decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence,
  decodeMidgardRedeemerWitnessFieldPreimage,
} from "@al-ft/midgard-core/codec";

import type { ExUnitsBudget } from "./commit-block-planner.commit-scheduler-evidence-key.js";

const NO_EX_UNITS: ExUnitsBudget = { memory: 0n, steps: 0n };

/**
 * The sum of a normal transaction's declared redeemer ex-units. Bytes that do
 * not decode count as none: Phase A refuses them when the block is built.
 */
export const declaredTxExUnits = (txCbor: Uint8Array): ExUnitsBudget => {
  let redeemers;
  try {
    // Only the redeemer field is read, so the other eight stay undecoded.
    redeemers = decodeMidgardRedeemerWitnessFieldPreimage(
      decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence(txCbor).witnessSet
        .redeemerTxWitsPreimageCbor,
    );
  } catch {
    return NO_EX_UNITS;
  }
  return redeemers.reduce(
    (total, { executionUnits }) => ({
      memory: total.memory + executionUnits.memory,
      steps: total.steps + executionUnits.steps,
    }),
    NO_EX_UNITS,
  );
};

/** Running sum of the declared ex-units of the normal transactions selected
 * for one block, held within the block budget in each component. */
export class DeclaredExUnitsTally {
  private selected: ExUnitsBudget = NO_EX_UNITS;

  constructor(private readonly budget: ExUnitsBudget) {}

  /** Adds the transaction when the sum stays within budget; else false. */
  admit(txCbor: Uint8Array): boolean {
    const tx = declaredTxExUnits(txCbor);
    const next = {
      memory: this.selected.memory + tx.memory,
      steps: this.selected.steps + tx.steps,
    };
    if (next.memory > this.budget.memory || next.steps > this.budget.steps) {
      return false;
    }
    this.selected = next;
    return true;
  }
}
