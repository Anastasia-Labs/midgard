import { DA_PRODUCER_MAX_OPEN_BLOCKS } from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  BLOB_BYTES,
  blobIds,
  blockOver,
  LATE_SLOT,
  LEAVES,
  recordedAccounting,
  refs,
} from "./helpers/member-accounting.js";

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

describe("BlobAccounting blocks", () => {
  it("keeps 256 blocks of a producer, rejected ones counted, and ignores a manifest past that", () => {
    const t = recordedAccounting();
    const [bad] = blobIds(1);
    const rejected = t.collect("p", blockOver([bad!], LATE_SLOT - 1n));
    t.arrive([bad!], false);
    t.accounting.checked(bad!, undefined);
    expect(rejected.state).toBe("rejected");
    for (let index = 1; index < DA_PRODUCER_MAX_OPEN_BLOCKS; index += 1) {
      t.collect("p", blockOver(blobIds(1)));
    }

    const past = blockOver(blobIds(1));
    expect(t.accounting.open("p", past)).toBeUndefined();
    expect(t.accounting.isNamed(past.blobs[0]!.blobId)).toBe(false);
    expect(t.accounting.open("q", blockOver(blobIds(1)))).toBeDefined();

    t.accounting.prunedThrough(LATE_SLOT - 1n);
    expect(t.accounting.open("p", past)).toBeDefined();
  });

  it("marks a blob that fails its checks bad: its blocks are rejected and no offer or manifest asks for it again", () => {
    const t = recordedAccounting();
    const [bad, other] = blobIds(2);
    t.accounting.offer("p", refs([bad!]));
    const first = t.collect("p", blockOver([bad!, other!]));
    t.arrive([bad!], false);
    t.accounting.checked(bad!, undefined);

    expect(first.state).toBe("rejected");
    expect(t.accounting.isNamed(bad!)).toBe(false);
    expect(t.released).toEqual([hex(bad!), hex(other!)]);
    const asks = t.asks(bad!);

    t.accounting.offer("p", refs([bad!]));
    const second = t.collect("p", blockOver([bad!]));
    expect(second.state).toBe("rejected");
    expect(t.asks(bad!)).toBe(asks);
    expect(t.isWanted(bad!)).toBe(false);
    expect(t.arrive([bad!])).toEqual([false]);

    // The first rejection already released the other, unheld blob. Pruning
    // must only forget the rejected manifest, without releasing it twice.
    t.accounting.prunedThrough(LATE_SLOT);
    expect(first.state).toBe("gone");
    expect(t.released).toEqual([hex(bad!), hex(other!)]);
  });

  it("counts a bad blob against the quota until it is evicted like a blob no block names", () => {
    const t = recordedAccounting();
    const [bad] = blobIds(1);
    t.accounting.offer("p", refs([bad!]));
    t.arrive([bad!], false);
    t.accounting.checked(bad!, undefined);
    const passed = blobIds(254);
    t.accounting.offer("p", refs(passed));
    t.arrive(passed);
    const next = blobIds(2);
    t.accounting.offer("p", refs(next));
    t.released.length = 0;

    // 255 held: the first arrives into the quota, the second evicts the
    // oldest arrival, the bad blob.
    expect(t.arrive(next)).toEqual([true, true]);
    expect(t.released).toEqual([hex(bad!)]);
  });

  it("asks for a blob two blocks list once, takes it once and completes both", () => {
    const t = recordedAccounting();
    const [shared, ofA, ofB] = blobIds(3);
    const a = t.collect("p", blockOver([shared!, ofA!]));
    const b = t.collect("p", blockOver([ofB!, shared!]));
    t.arrive([ofA!, ofB!]);

    expect(t.arrive([shared!, shared!])).toEqual([true, false]);
    expect(t.asks(shared!)).toBe(1);
    expect(t.completed).toEqual([a, b]);

    t.accounting.held(a);
    expect(t.released).toEqual([hex(ofA!)]);
    expect(t.accounting.isNamed(shared!)).toBe(true);
    expect(t.accounting.leavesOf(b)).toEqual([LEAVES, LEAVES]);
    t.accounting.held(b);
    expect(t.accounting.isNamed(shared!)).toBe(false);
    expect(t.released).toEqual([hex(ofA!), hex(ofB!), hex(shared!)]);
  });

  it("checks a held block's blob again when a later manifest names it, and counts it until that block is signed", () => {
    const t = recordedAccounting();
    const [blob] = blobIds(1);
    const held = t.collect("p", blockOver([blob!]));
    t.arrive([blob!]);
    t.accounting.held(held);
    expect(t.accounting.isNamed(blob!)).toBe(false);

    // A rebuilt header lists it again; the member has its file.
    const rebuilt = t.accounting.open("p", blockOver([blob!]))!;
    expect(t.accounting.unheldOf(rebuilt)).toEqual([blob]);
    expect(t.accounting.collect(rebuilt, refs([blob!]))).toEqual(refs([blob!]));
    expect(t.isWanted(blob!)).toBe(false);
    expect(t.completed).toEqual([held]);

    const offered = blobIds(256);
    t.accounting.offer("p", refs(offered));
    expect(t.wantedCount()).toBe(255);

    t.accounting.checked(blob!, LEAVES);
    expect(t.completed).toEqual([held, rebuilt]);
    t.accounting.held(rebuilt);
    expect(t.wantedCount()).toBe(256);
  });

  it("wants a held block's blob from peers when a later manifest names it and its file is gone", () => {
    const t = recordedAccounting();
    const [blob] = blobIds(1);
    const held = t.collect("p", blockOver([blob!]));
    t.arrive([blob!]);
    t.accounting.held(held);

    const rebuilt = t.collect("p", blockOver([blob!]));

    expect(t.isWanted(blob!)).toBe(true);
    expect(t.accounting.isNamed(blob!)).toBe(true);
    t.arrive([blob!]);
    expect(t.completed).toEqual([held, rebuilt]);
  });

  it("asks for a block's blobs with its manifest's place, before offered ones", () => {
    const t = recordedAccounting();
    const [offered, ofA, ofB] = blobIds(3);
    t.accounting.offer("p", refs([offered!]));
    expect(t.isWanted(offered!)).toBe(true);
    expect(t.orderOf(offered!)).toBeUndefined();

    t.collect("p", blockOver([ofA!]));
    t.collect("q", blockOver([ofB!, offered!]));

    expect(t.orderOf(ofA!)).toBe(0);
    expect(t.orderOf(ofB!)).toBe(1);
    expect(t.orderOf(offered!)).toBe(1);
  });

  it("rejects a block whose manifest gives a blob another length", () => {
    const t = recordedAccounting();
    const [blob] = blobIds(1);
    const block = t.collect("p", blockOver([blob!]));
    t.accounting.arrived(blob!, BLOB_BYTES + 1);
    t.accounting.checked(blob!, LEAVES);

    expect(block.state).toBe("rejected");
    expect(t.completed).toEqual([]);
  });

  it("keeps a complete block waiting for the DA parameters, then resumes the waiting ones oldest first", () => {
    const t = recordedAccounting();
    const [first, second] = [blobIds(1), blobIds(1)];
    const a = t.collect("p", blockOver(first));
    const b = t.collect("p", blockOver(second));
    t.arrive([...second, ...first]);
    t.accounting.wait(b);
    t.accounting.wait(a);
    expect([a.state, b.state]).toEqual(["waiting", "waiting"]);
    expect(t.accounting.isNamed(first[0]!)).toBe(true);

    expect(t.accounting.resume()).toEqual([a, b]);
    expect([a.state, b.state]).toEqual(["completing", "completing"]);
    expect(t.accounting.resume()).toEqual([]);
  });

  it("drops rejected and collecting blocks at or below the prune boundary, frees their blobs and keeps the rest", () => {
    const t = recordedAccounting();
    const boundary = LATE_SLOT - 1n;
    const [bad, unheld, kept, completing] = blobIds(4);
    const rejected = t.collect("p", blockOver([bad!], boundary));
    t.arrive([bad!], false);
    t.accounting.checked(bad!, undefined);
    const collecting = t.collect("p", blockOver([unheld!], boundary));
    const later = t.collect("p", blockOver([kept!]));
    const complete = t.collect("p", blockOver([completing!], boundary));
    t.arrive([completing!]);
    expect(t.isWanted(unheld!)).toBe(true);

    t.accounting.prunedThrough(boundary);

    expect(t.accounting.block(rejected.headerHash)).toBeUndefined();
    expect(t.accounting.block(collecting.headerHash)).toBeUndefined();
    expect(t.accounting.isNamed(unheld!)).toBe(false);
    expect(t.isWanted(unheld!)).toBe(false);
    expect(t.released).toContain(hex(unheld!));
    expect(later.state).toBe("collecting");
    expect(complete.state).toBe("completing");
  });
});
