import { DA_MANIFEST_WINDOW_MS } from "@al-ft/midgard-core/da-blob";
import {
  blockSlotFromTime,
  type L1SlotConfig,
} from "@al-ft/midgard-core/l1-slot-config";
import type { FollowStatus } from "@al-ft/midgard-l1-follower";

/** The gossip horizon and the last slot a signed block must be held through
 * before checking whether it landed. The follower supplies both bounds. */
export class ManifestWindow {
  /** How many slots past the tip `DA_MANIFEST_WINDOW_MS` reaches. */
  readonly #aheadSlots: bigint;
  #tipSlot: bigint | null = null;
  #boundarySlot: bigint | null = null;

  /** `slotLength`: the L1 slot length in milliseconds. */
  constructor(private readonly slotTime: L1SlotConfig) {
    if (!(slotTime.slotLength > 0))
      throw new Error(`slot length must be positive: ${slotTime.slotLength}`);
    this.#aheadSlots = BigInt(
      Math.floor(DA_MANIFEST_WINDOW_MS / slotTime.slotLength),
    );
  }

  /** Takes the node's tip and the prune boundary from a follower status. */
  onStatus(status: Pick<FollowStatus, "tip" | "prune">): void {
    if (status.tip !== null) this.#tipSlot = BigInt(status.tip.slot);
    if (status.prune.prunedThroughSlot !== null)
      this.#boundarySlot = BigInt(status.prune.prunedThroughSlot);
  }

  readonly manifestSlot = (blockTimeMs: bigint): bigint | undefined => {
    const tip = this.#tipSlot;
    const boundary = this.#boundarySlot;
    if (tip === null || boundary === null) return undefined;
    const slot = blockSlotFromTime(this.slotTime, blockTimeMs);
    return slot > boundary && slot <= tip + this.#aheadSlots ? slot : undefined;
  };
}
