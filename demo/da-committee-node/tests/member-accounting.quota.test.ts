import {
  DA_PRODUCER_MAX_OFFERED_IDS,
  DA_PRODUCER_MAX_UNSIGNED_BLOBS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { PRODUCER_MAX_HELD_BLOBS } from "../src/member/producer-account.js";
import {
  blobIds,
  blockOver,
  recordedAccounting,
  refs,
} from "./helpers/member-accounting.js";

const QUOTA = DA_PRODUCER_MAX_UNSIGNED_BLOBS;
const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

describe("BlobAccounting quota", () => {
  it("charges a blob to the producer whose offer or manifest named it first", () => {
    const t = recordedAccounting();
    const [offeredByP, namedByQ] = blobIds(2);
    t.accounting.offer("p", refs([offeredByP]));
    t.collect("q", blockOver([offeredByP, namedByQ]));
    t.accounting.offer("p", refs([namedByQ]));

    // P's quota fills with blobs still being checked.
    const checking = blobIds(QUOTA);
    t.accounting.offer("p", refs(checking));
    t.arrive(checking, false);

    expect(t.isWanted(offeredByP)).toBe(false);
    expect(t.isWanted(namedByQ)).toBe(true);
    expect(t.arrive([offeredByP, namedByQ], false)).toEqual([false, true]);
  });

  it("wants 256 offered blobs of a producer, then evicts the oldest arrival for the next", () => {
    const t = recordedAccounting();
    const offered = blobIds(QUOTA + 1);
    t.accounting.offer("p", refs(offered));
    expect(offered.map(t.isWanted)).toEqual([
      ...Array<boolean>(QUOTA).fill(true),
      false,
    ]);

    // They arrive newest offer first and pass; no block names them.
    const arrivals = offered.slice(0, QUOTA).reverse();
    t.arrive(arrivals);
    expect(t.released).toEqual([]);
    expect(t.isWanted(offered[QUOTA]!)).toBe(true);

    expect(t.arrive([offered[QUOTA]!])).toEqual([true]);
    expect(t.released).toEqual([hex(arrivals[0]!)]);
    expect(t.accounting.isNamed(arrivals[0]!)).toBe(false);
    expect(t.accounting.isNamed(arrivals[1]!)).toBe(true);
  });

  it("never evicts a blob a block in memory names", () => {
    const t = recordedAccounting();
    const held = blobIds(QUOTA);
    t.accounting.offer("p", refs(held));
    t.arrive(held);
    t.collect("p", blockOver([held[0]!]));

    const [next] = blobIds(1);
    t.accounting.offer("p", refs([next!]));
    expect(t.arrive([next!])).toEqual([true]);

    expect(t.released).toEqual([hex(held[1]!)]);
    expect(t.accounting.isNamed(held[0]!)).toBe(true);
  });

  it("forgets an evicted blob's offer: only a manifest asks for it again", () => {
    const t = recordedAccounting();
    const held = blobIds(QUOTA);
    t.accounting.offer("p", refs(held));
    t.arrive(held);
    const [next] = blobIds(1);
    t.accounting.offer("p", refs([next!]));
    t.arrive([next!]);
    const evicted = held[0]!;
    expect(t.released).toEqual([hex(evicted)]);
    expect(t.isWanted(evicted)).toBe(false);

    t.collect("p", blockOver([evicted]));

    expect(t.isWanted(evicted)).toBe(true);
  });

  it("past the quota wants only the blobs of the producer's oldest unsigned block, until it is signed", () => {
    const t = recordedAccounting();
    const offered = blobIds(QUOTA);
    t.accounting.offer("p", refs(offered));
    t.arrive(offered);
    const [madeForA, madeForB] = blobIds(2);
    const a = t.collect("p", blockOver([...offered.slice(0, 10), madeForA!]));
    t.collect("p", blockOver([...offered.slice(10), madeForB!]));

    expect(t.isWanted(madeForA!)).toBe(true);
    expect(t.isWanted(madeForB!)).toBe(false);
    expect(t.arrive([madeForB!])).toEqual([false]);

    expect(t.arrive([madeForA!])).toEqual([true]);
    expect(t.completed).toEqual([a]);
    t.accounting.held(a);

    expect(t.isWanted(madeForB!)).toBe(true);
  });

  it("holds at most 512 unsigned blobs of a producer, even of its oldest unsigned block", () => {
    const t = recordedAccounting();
    // A full quota of blobs still being checked, which cannot be evicted.
    const checking = blobIds(QUOTA);
    t.accounting.offer("p", refs(checking));
    t.arrive(checking, false);
    const ofA = blobIds(PRODUCER_MAX_HELD_BLOBS - QUOTA);
    const a = t.collect("p", blockOver(ofA));
    expect(ofA.every(t.isWanted)).toBe(true);
    expect(t.arrive(ofA, false).every(Boolean)).toBe(true);

    // A bad blob rejects A and can be evicted: room for one blob of B, now
    // the oldest unsigned block.
    t.accounting.checked(ofA[0]!, undefined);
    expect(a.state).toBe("rejected");
    const ofB = blobIds(2);
    t.collect("p", blockOver(ofB));
    expect(ofB.map(t.isWanted)).toEqual([true, false]);

    expect(t.arrive(ofB, false)).toEqual([true, false]);
  });

  it("remembers 2,048 offered blobs it does not hold and forgets the oldest past that", () => {
    const t = recordedAccounting();
    const offered = blobIds(DA_PRODUCER_MAX_OFFERED_IDS + 1);
    t.accounting.offer("p", refs(offered.slice(0, -1)));
    expect(offered.slice(0, -1).every((id) => t.accounting.isNamed(id))).toBe(
      true,
    );
    expect(t.released).toEqual([]);

    t.accounting.offer("p", refs(offered.slice(-1)));

    expect(t.accounting.isNamed(offered[0]!)).toBe(false);
    expect(t.released).toEqual([hex(offered[0]!)]);
    expect(t.isWanted(offered[0]!)).toBe(false);
    expect(t.isWanted(offered[QUOTA]!)).toBe(true);
    expect(t.accounting.isNamed(offered.at(-1)!)).toBe(true);
  });
});
