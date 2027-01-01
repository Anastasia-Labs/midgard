import type { SubmitSlotSnapshot } from "@al-ft/midgard-core/ogmios-slot";
import type { LucidEvolution } from "@lucid-evolution/lucid";

const EMULATOR_SLOT_LENGTH_MS = 1_000;

export const deriveEmulatorSubmitSlotSnapshot = ({
  currentSlot,
  observedAtMs,
}: {
  readonly currentSlot: number;
  readonly observedAtMs: number;
}): SubmitSlotSnapshot => {
  if (
    !Number.isSafeInteger(currentSlot) ||
    currentSlot < 0 ||
    !Number.isSafeInteger(observedAtMs) ||
    observedAtMs < 0
  ) {
    throw new Error(
      `Invalid emulator submit-slot snapshot: current_slot=${currentSlot.toString()},observed_at_ms=${observedAtMs.toString()}`,
    );
  }
  return {
    source: "emulator",
    currentSlot,
    observedAtMs,
    slotLengthMs: EMULATOR_SLOT_LENGTH_MS,
  };
};

export const nodeTipSnapshot = (
  lucid: LucidEvolution,
  currentSlot: number,
  ledgerTipSlot?: number,
): SubmitSlotSnapshot => ({
  source: "l1_node_tip",
  currentSlot,
  ...(ledgerTipSlot === undefined ? {} : { ledgerTipSlot }),
  observedAtMs: lucid.slotToUnixTime(currentSlot),
  slotLengthMs: EMULATOR_SLOT_LENGTH_MS,
});
