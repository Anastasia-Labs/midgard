import {
  DA_FIRST_HOP_ANNOUNCE_PEERS,
  DA_FIRST_HOP_BEHIND_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { DaFirstHop } from "../src/blob-client.first-hop.js";
import { testClock } from "./helpers/test-clock.js";

const firstHop = (peers: readonly string[]) => {
  const clock = testClock();
  const hop = new DaFirstHop(clock.timer);
  for (const peer of peers) {
    hop.add(peer);
  }
  return { clock, hop };
};

describe("DaFirstHop", () => {
  it("announces each blob to two peers, one step further along each time", () => {
    const { hop } = firstHop(["a", "b", "c", "d"]);

    expect(DA_FIRST_HOP_ANNOUNCE_PEERS).toBe(2);
    expect(Array.from({ length: 5 }, () => hop.announce())).toEqual([
      ["a", "b"],
      ["b", "c"],
      ["c", "d"],
      ["d", "a"],
      ["a", "b"],
    ]);
  });

  it("marks a peer behind once an announcement to it has gone unanswered for the whole wait, and a request clears it", () => {
    const { clock, hop } = firstHop(["a", "b", "c", "d"]);

    expect(hop.announce()).toEqual(["a", "b"]);
    hop.requested("b");
    clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS - 1);
    expect(hop.isBehind("a")).toBe(false);
    clock.advance(1);
    expect(hop.isBehind("a")).toBe(true);
    expect(hop.isBehind("b")).toBe(false);

    // Two of the peers not behind, by the rotation over them, and the peer
    // that is behind.
    expect(hop.announce()).toEqual(["c", "d", "a"]);
    expect(hop.announce()).toEqual(["d", "b", "a"]);

    hop.requested("a");
    expect(hop.isBehind("a")).toBe(false);
    expect(hop.announce()).toHaveLength(2);
  });

  it("keeps the clock of the first unanswered announcement: a later one does not restart it", () => {
    const { clock, hop } = firstHop(["a", "b"]);

    hop.announce();
    clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS - 1);
    hop.announce();
    clock.advance(1);

    expect(hop.isBehind("a")).toBe(true);
    expect(hop.isBehind("b")).toBe(true);
  });

  it("announces to every peer when fewer than two are not behind", () => {
    const { clock, hop } = firstHop(["a", "b", "c"]);

    hop.announce();
    hop.announce();
    hop.requested("c");
    clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS);
    expect(["a", "b", "c"].map((peer) => hop.isBehind(peer))).toEqual([
      true,
      true,
      false,
    ]);

    expect(hop.announce()).toEqual(["a", "b", "c"]);
  });

  it("announces to the only peer there is, and to none when there is none", () => {
    expect(firstHop(["a"]).hop.announce()).toEqual(["a"]);
    expect(firstHop([]).hop.announce()).toEqual([]);
  });

  it("forgets a removed peer's clock, and a peer added again starts afresh", () => {
    const { clock, hop } = firstHop(["a", "b"]);

    hop.announce();
    hop.remove("a");
    clock.advance(DA_FIRST_HOP_BEHIND_AFTER_MS);
    expect(hop.peers).toEqual(["b"]);
    expect(hop.isBehind("b")).toBe(true);
    expect(clock.pending()).toEqual([]);

    hop.add("b");
    expect(hop.isBehind("b")).toBe(false);
  });

  it("cancels every clock on stop", () => {
    const { clock, hop } = firstHop(["a", "b", "c"]);

    hop.announce();
    hop.stop();

    expect(clock.pending()).toEqual([]);
    expect(hop.peers).toEqual([]);
  });
});
