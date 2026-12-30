import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";

/**
 * The network and fee rules a transaction is checked under. The consensus
 * profile is no part of it: a commit builds only under the compiled one.
 */
export const admissionRulesKey = (rules: {
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
}): string =>
  `${rules.expectedNetworkId.toString()}:${rules.minFeeA.toString()}:${rules.minFeeB.toString()}`;

export const admissionCertRulesKey = (
  phaseARulesKey: string,
  l1SlotConfig: L1SlotConfig,
): string =>
  `${phaseARulesKey}:${l1SlotConfig.zeroTime.toString()}:${l1SlotConfig.zeroSlot.toString()}:${l1SlotConfig.slotLength.toString()}`;
