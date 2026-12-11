import { DA_MANIFEST_WINDOW_MS } from "@al-ft/midgard-core/da-blob";
import type { FollowStatus } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";

/**
 * The manifest window: the headers whose block the member accepts a
 * manifest for. A header's `block_slot` must be no more than
 * `DA_MANIFEST_WINDOW_MS` after the member's L1 tip, and above the
 * follower's prune boundary, at or below which the block store's signing
 * hold refuses it as unable to land.
 *
 * Both come from the follower's status, so a manifest costs no read. Until a
 * status has carried both, every manifest is refused.
 */
export class ManifestWindow {
  /** How many slots past the tip `DA_MANIFEST_WINDOW_MS` reaches. */
  readonly #aheadSlots: bigint;
  #tipSlot: bigint | null = null;
  #boundarySlot: bigint | null = null;

  /** `slotLength`: the L1 slot length in milliseconds. */
  constructor(slotTime: Readonly<{ slotLength: number }>) {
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

  /** Whether the window holds the header (its encoded bytes). */
  readonly inManifestWindow = (header: Uint8Array): boolean => {
    const tip = this.#tipSlot;
    const boundary = this.#boundarySlot;
    if (tip === null || boundary === null) return false;
    let blockSlot: bigint;
    try {
      blockSlot = SDK.decodeHeaderCbor(header).blockSlot;
    } catch {
      return false;
    }
    return blockSlot > boundary && blockSlot - tip <= this.#aheadSlots;
  };
}
