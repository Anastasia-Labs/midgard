import { encodeCborArrayRaw } from "./codec/cbor.js";
import { DA_BLOB_CLOSE_INNER_BYTES } from "./da-blob.constants.js";
import { failDaWire } from "./da-blob.errors.js";
import { canonicalCborArgumentSize } from "./da-payload-sizing.js";

/** One closed entry list: its inner bytes and its entries in order. */
export type DaCutList = {
  readonly inner: Buffer;
  readonly entries: readonly Uint8Array[];
};

/**
 * Cuts a stream of encoded entries into entry lists that each fit one blob.
 * A list closes when the next entry would take its inner bytes past
 * DA_BLOB_CLOSE_INNER_BYTES, or when the caller closes it. Each entry is
 * counted once on arrival and copied once when its list closes.
 */
export class DaBlobCutter {
  private pending: Uint8Array[] = [];
  private pendingBytes = 0;

  /** Inner bytes of the list as it stands, array head included. */
  get pendingInnerBytes(): number {
    return canonicalCborArgumentSize(this.pending.length) + this.pendingBytes;
  }

  /**
   * Adds one encoded entry. Returns the list it closed when the entry did not
   * fit; the entry then opens the next list.
   */
  append(entry: Uint8Array): DaCutList | undefined {
    if (
      canonicalCborArgumentSize(1) + entry.length >
      DA_BLOB_CLOSE_INNER_BYTES
    ) {
      return failDaWire(
        "entry_too_large",
        `entry of ${entry.length.toString()} bytes does not fit an empty blob`,
      );
    }
    const grown =
      canonicalCborArgumentSize(this.pending.length + 1) +
      this.pendingBytes +
      entry.length;
    const closed = grown > DA_BLOB_CLOSE_INNER_BYTES ? this.close() : undefined;
    this.pending.push(entry);
    this.pendingBytes += entry.length;
    return closed;
  }

  /** Closes the pending list, at a mark or at the end of a block. Nothing is
   * pending: nothing is returned. */
  close(): DaCutList | undefined {
    if (this.pending.length === 0) {
      return undefined;
    }
    const entries = this.pending;
    this.pending = [];
    this.pendingBytes = 0;
    return { inner: encodeCborArrayRaw(entries), entries };
  }

  /** Closes the pending list, or returns the empty list when nothing is
   * pending: the one blob a block with no entries carries. */
  closeOrEmpty(): DaCutList {
    return this.close() ?? { inner: encodeCborArrayRaw([]), entries: [] };
  }
}
