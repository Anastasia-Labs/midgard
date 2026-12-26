import {
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { blobs, rulesDriver, wantAt } from "./helpers/blob-request-rules.js";

const twoPeers = () => {
  const rules = rulesDriver();
  rules.connect("A");
  rules.connect("B");
  return rules;
};

/** Blob 9 in flight at B from `now`: B has more requests in flight than A. */
const busyB = (rules: ReturnType<typeof rulesDriver>, now = 0) =>
  wantAt(rules, "B", [9], now);

/** Blob 2, announced by A first and then by B: A is asked unless A is
 * suspect. */
const askAOrB = (rules: ReturnType<typeof rulesDriver>, now = 0) => {
  rules.announce("A", [2], now);
  rules.announce("B", [2], now);
  return rules.want(2, undefined, now).starts;
};

describe("rule 5: suspect", () => {
  it("makes a peer suspect once a request to it has been open 5 s", () => {
    const rules = twoPeers();
    expect(wantAt(rules, "A", [1]).wakeAt).toBe(DA_SUSPECT_AFTER_MS);
    expect(rules.announce("B", [1], DA_SUSPECT_AFTER_MS - 1).starts).toEqual(
      [],
    );

    const step = rules.tick(DA_SUSPECT_AFTER_MS);
    expect(step.starts).toEqual(["B 1"]);
    expect(step.wakeAt).toBe(2 * DA_SUSPECT_AFTER_MS);
  });

  it.each(["error", "not_found", "wrong_bytes"] as const)(
    "makes a peer suspect when a request ends with %s",
    (outcome) => {
      const rules = twoPeers();
      busyB(rules);
      wantAt(rules, "A", [1]);
      rules.end("A 1", outcome);

      expect(askAOrB(rules)).toEqual(["B 2"]);
    },
  );

  it.each([
    [DA_SUSPECT_AFTER_MS - 1, "A 2"],
    [DA_SUSPECT_AFTER_MS, "B 2"],
  ])("after a request completes in %i ms, asks %s", (elapsed, expected) => {
    const rules = twoPeers();
    wantAt(rules, "A", [1]);
    rules.end("A 1", "error");
    wantAt(rules, "A", [3], 10);
    rules.end("A 3", "found", 10 + elapsed);
    busyB(rules, 10 + elapsed);

    expect(askAOrB(rules, 10 + elapsed)).toEqual([expected]);
  });

  it("asks a suspect only when no peer that is not suspect can be asked", () => {
    const rules = twoPeers();
    wantAt(rules, "A", [1]);
    rules.end("A 1", "error");
    wantAt(rules, "B", blobs(10, DA_PEER_MAX_REQUESTS_IN_FLIGHT));

    expect(askAOrB(rules)).toEqual(["A 2"]);
    // Once B has a place, blob 2, open at a suspect, is asked of B too.
    expect(rules.end("B 10", "found").starts).toEqual(["B 2"]);
    rules.end("B 11", "found");
    rules.announce("A", [3]);
    rules.announce("B", [3]);
    expect(rules.want(3).starts).toEqual(["B 3"]);
  });

  it("never again asks a peer for a blob it served wrong bytes for", () => {
    const rules = twoPeers();
    wantAt(rules, "A", [1]);
    rules.end("A 1", "wrong_bytes");

    expect(rules.announce("A", [1]).starts).toEqual([]);
    rules.disconnect("A");
    rules.connect("A");
    expect(rules.announce("A", [1]).starts).toEqual([]);
    expect(rules.tick(3_600_000).starts).toEqual([]);
    expect(rules.announce("B", [1], 3_600_000).starts).toEqual(["B 1"]);
  });

  it.each(["error", "not_found"] as const)(
    "asks again after %s only once the peer announces the blob again",
    (outcome) => {
      const rules = rulesDriver();
      rules.connect("A");
      wantAt(rules, "A", [1, 2]);
      rules.end("A 1", outcome);
      rules.end("A 2", outcome);

      expect(rules.tick(3_600_000).starts).toEqual([]);
      expect(rules.announce("A", [1], 3_600_000).starts).toEqual(["A 1"]);
      // A reconnect announces again.
      rules.disconnect("A", 3_600_000);
      rules.connect("A", 3_600_000);
      expect(rules.announce("A", [2], 3_600_000).starts).toEqual(["A 2"]);
    },
  );
});

describe("rule 6: repeat", () => {
  /** Blob 1 open at A since 0, A suspect from 5 s. */
  const suspectA = () => {
    const rules = twoPeers();
    rules.connect("C");
    wantAt(rules, "A", [1]);
    expect(rules.tick(DA_SUSPECT_AFTER_MS).starts).toEqual([]);
    return rules;
  };

  it("repeats a request open at a suspect as soon as a peer that is not suspect announces the blob, and keeps the first whole copy", () => {
    const rules = suspectA();
    const late = rules.request("A 1");

    const repeat = rules.announce("B", [1], 6_000);
    expect(repeat.starts).toEqual(["B 1"]);
    expect(repeat.aborts).toEqual([]);

    expect(rules.end("B 1", "found", 6_100).aborts).toEqual(["A 1"]);
    // The aborted request's late answer changes nothing.
    expect(rules.endRequest(late, "found", 7_000)).toEqual({
      starts: [],
      aborts: [],
      announces: [],
      delivered: [],
      landedFiles: [],
      outOfPeers: [],
      wakeAt: undefined,
    });
    expect(rules.want(1, undefined, 7_000).starts).toEqual([]);
  });

  it("keeps the slow copy when it comes first", () => {
    const rules = suspectA();
    rules.announce("B", [1], 6_000);

    expect(rules.end("A 1", "found", 6_500).aborts).toEqual(["B 1"]);
    // A took longer than 5 s: it stays suspect.
    expect(askAOrB(rules, 6_500)).toEqual(["B 2"]);
  });

  it("never aborts a request only for being slow", () => {
    const rules = suspectA();
    for (const now of [10_000, 60_000, 3_600_000]) {
      expect(rules.tick(now).aborts).toEqual([]);
    }
    expect(rules.open()).toEqual(["A 1"]);
  });

  it("does not repeat a request at another suspect", () => {
    const rules = suspectA();
    wantAt(rules, "C", [7], 6_000);
    rules.end("C 7", "error", 6_000);

    expect(rules.announce("C", [1], 6_000).starts).toEqual([]);
    expect(rules.announce("B", [1], 6_000).starts).toEqual(["B 1"]);
  });
});

describe("disconnect, unwant and the timer", () => {
  it("aborts a disconnected peer's requests as errors and forgets what it announced", () => {
    const rules = twoPeers();
    wantAt(rules, "A", [1, 2]);
    rules.announce("A", [3]);

    const dropped = rules.disconnect("A");
    expect(dropped.aborts).toEqual(["A 1", "A 2"]);
    expect(dropped.wakeAt).toBeUndefined();
    expect(rules.announce("B", [1]).starts).toEqual(["B 1"]);

    rules.connect("A");
    expect(rules.want(3).starts).toEqual([]);
    expect(rules.announce("A", [2, 3]).starts).toEqual(["A 2", "A 3"]);
  });

  it("aborts the requests of a blob no longer wanted and forgets it", () => {
    const rules = rulesDriver();
    rules.connect("A");
    wantAt(rules, "A", [1]);

    expect(rules.unwant(1).aborts).toEqual(["A 1"]);
    expect(rules.announce("A", [1]).starts).toEqual([]);
    expect(rules.want(1).starts).toEqual(["A 1"]);
  });

  it("asks to be told the time when the next open request turns 5 s", () => {
    const rules = twoPeers();
    expect(wantAt(rules, "A", [1], 0).wakeAt).toBe(DA_SUSPECT_AFTER_MS);
    expect(wantAt(rules, "B", [2], 1_000).wakeAt).toBe(DA_SUSPECT_AFTER_MS);
    expect(rules.tick(DA_SUSPECT_AFTER_MS).wakeAt).toBe(
      DA_SUSPECT_AFTER_MS + 1_000,
    );
    expect(rules.tick(DA_SUSPECT_AFTER_MS + 1_000).wakeAt).toBeUndefined();
  });
});
