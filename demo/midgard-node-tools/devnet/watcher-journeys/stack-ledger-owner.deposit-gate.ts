import type { StackLedgerOwnerAbsorber } from "./stack-journey-attachment.js";
import type { StackLedgerOwnerFundingPorts } from "./stack-ledger-owner.js";

/**
 * When the funding may publish its deposit. Where operator-2's node may be
 * stopped when the deposit falls due (`ourNode`), the user-event gate
 * decides. Where every operator's node runs until the deposit is absorbed
 * (`anyOperator`), it is published at once: whichever operator the scheduler
 * appoints commits it, so no shift is waited for and nobody can be struck.
 */
export const stackLedgerOwnerDepositGate = (
  absorber: StackLedgerOwnerAbsorber,
  gate: Readonly<{
    beforeFunding(operator: string, notAfterMs?: number): Promise<void>;
    admitsFunding(operator: string, inclusionTimeMs: number): Promise<boolean>;
  }>,
  operator2: string,
): Pick<StackLedgerOwnerFundingPorts, "beforeDeposit" | "admitsDeposit"> =>
  absorber === "anyOperator"
    ? {
        beforeDeposit: () => Promise.resolve(),
        admitsDeposit: () => Promise.resolve(true),
      }
    : {
        beforeDeposit: (notAfterMs) =>
          gate.beforeFunding(operator2, notAfterMs),
        admitsDeposit: (inclusionTimeMs) =>
          gate.admitsFunding(operator2, inclusionTimeMs),
      };
