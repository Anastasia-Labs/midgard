// An accounting whose effects are recorded, and blobs and blocks for it.
import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";

import {
  type BlobCheckResult,
  DA_LEAF_ROOTS,
} from "../../src/da/blob-check.js";
import { BlobAccounting } from "../../src/member/accounting.js";
import type { AccountedBlock } from "../../src/member/producer-account.js";

/** Every blob's length in these tests. */
export const BLOB_BYTES = 1_000;

/** A slot above every boundary the tests prune through. */
export const LATE_SLOT = 1_000n;

/** The leaves of a blob that passed; the accounting only keeps them. */
export const LEAVES: BlobCheckResult = {
  requests: Object.fromEntries(
    DA_LEAF_ROOTS.map((root) => [root, new Uint8Array(4)]),
  ) as BlobCheckResult["requests"],
  canonicalTransactionBytes: 0,
  ledgerOperations: 0,
  largestStepIndex: 0n,
};

const numbered = (tag: number, n: number, size: number): Buffer => {
  const bytes = Buffer.alloc(size);
  bytes.writeUInt8(tag, 0);
  bytes.writeUInt32BE(n, 1);
  return bytes;
};

let nextBlob = 0;
let nextBlock = 0;

/** `count` fresh blob ids. */
export const blobIds = (count: number): Buffer[] =>
  Array.from({ length: count }, () => numbered(1, nextBlob++, 32));

export const refs = (ids: readonly Buffer[]): DaBlobRef[] =>
  ids.map((blobId) => ({ blobId, byteLength: BLOB_BYTES }));

/** A manifest's block over `ids`, with a fresh header hash. */
export const blockOver = (
  ids: readonly Buffer[],
  blockSlot = LATE_SLOT,
): Omit<AccountedBlock, "state"> => {
  const headerHash = numbered(2, nextBlock++, 28);
  return {
    blockTimeMs: 999n,
    headerHash,
    header: headerHash,
    blockSlot,
    blobs: refs(ids),
    manifest: headerHash,
  };
};

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

/**
 * An accounting that records its effects: `wanted` is what the network is
 * asked for now, with its order; `wants` counts the asks per blob.
 */
export const recordedAccounting = () => {
  const wanted = new Map<string, number | undefined>();
  const wants = new Map<string, number>();
  const released: string[] = [];
  const completed: AccountedBlock[] = [];
  const accounting = new BlobAccounting({
    want: (blobId, order) => {
      wanted.set(hex(blobId), order);
      wants.set(hex(blobId), (wants.get(hex(blobId)) ?? 0) + 1);
    },
    unwant: (blobId) => {
      wanted.delete(hex(blobId));
    },
    complete: (block) => {
      completed.push(block);
    },
    release: (ids) => {
      released.push(...ids.map(hex));
    },
    rejected: () => undefined,
  });
  /** Opens `block` for `producer` and collects it with nothing on file. */
  const collect = (
    producer: string,
    block: Omit<AccountedBlock, "state">,
    onFile: readonly Buffer[] = [],
  ): AccountedBlock => {
    const opened = accounting.open(producer, block);
    if (opened === undefined) {
      throw new Error("the block was not opened");
    }
    accounting.collect(opened, refs(onFile));
    return opened;
  };
  /** Each blob arrives, and passes when `pass` is set. */
  const arrive = (ids: readonly Buffer[], pass = true): boolean[] =>
    ids.map((id) => {
      const taken = accounting.arrived(id, BLOB_BYTES);
      if (taken && pass) {
        accounting.checked(id, LEAVES);
      }
      return taken;
    });
  return {
    accounting,
    collect,
    arrive,
    isWanted: (id: Uint8Array) => wanted.has(hex(id)),
    orderOf: (id: Uint8Array) => wanted.get(hex(id)),
    wantedCount: () => wanted.size,
    asks: (id: Uint8Array) => wants.get(hex(id)) ?? 0,
    isReleased: (id: Uint8Array) => released.includes(hex(id)),
    released,
    completed,
  };
};
