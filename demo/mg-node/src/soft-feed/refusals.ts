import type { SoftFeedRejection } from "@al-ft/midgard-core/soft-feed";

/** Refused transactions remembered; the oldest are forgotten first. */
const MAX_REMEMBERED = 50_000;

/**
 * The operator's signed refusals. They say nothing about a landed parent, so
 * they outlive the soft view and every rebase.
 */
export class SoftFeedRefusals {
  private readonly byTxId = new Map<string, Omit<SoftFeedRejection, "txId">>();

  record(rejections: readonly SoftFeedRejection[]): void {
    for (const { txId, code, detail } of rejections) {
      const id = txId.toString("hex");
      this.byTxId.delete(id);
      this.byTxId.set(id, { code, detail });
    }
    for (const id of this.byTxId.keys()) {
      if (this.byTxId.size <= MAX_REMEMBERED) break;
      this.byTxId.delete(id);
    }
  }

  get(txId: Buffer): Omit<SoftFeedRejection, "txId"> | undefined {
    return this.byTxId.get(txId.toString("hex"));
  }
}
