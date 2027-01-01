import {
  DA_HOLD_BACK_BLOBS,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_PEER_REMEMBERED_BLOB_IDS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { blobs, rulesDriver, wantAt } from "./helpers/blob-request-rules.js";

describe("rule 1: announce", () => {
  it("announces a written blob to every connected peer that has not announced it, before its checks end", () => {
    const rules = rulesDriver();
    for (const peer of ["A", "B", "C", "D"]) {
      rules.connect(peer);
    }
    rules.disconnect("D");
    expect(wantAt(rules, "A", [1]).starts).toEqual(["A 1"]);
    rules.announce("C", [1]);
    rules.end("A 1", "found");

    expect(rules.written(1).announces).toEqual([["B", [1]]]);
  });

  it("announces on a new connection the newest 2,048 blobs it holds", () => {
    const rules = rulesDriver();
    const held = blobs(0, DA_PEER_REMEMBERED_BLOB_IDS + 2);

    expect(rules.connect("A", 0, held).announces).toEqual([
      ["A", held.slice(2)],
    ]);
    expect(
      rules.connect("B", 0, held.slice(0, DA_PEER_REMEMBERED_BLOB_IDS))
        .announces,
    ).toEqual([["B", held.slice(0, DA_PEER_REMEMBERED_BLOB_IDS)]]);
    expect(rules.connect("C").announces).toEqual([]);
  });
});

describe("rule 2: remember", () => {
  it("requests a blob a peer announced before the blob was wanted", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.announce("A", [1]);

    expect(rules.want(1).starts).toEqual(["A 1"]);
  });

  it("keeps the last 2,048 ids a peer announced", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.announce("A", blobs(0, DA_PEER_REMEMBERED_BLOB_IDS));
    // Announced again, blob 0 is recent; blob 1 is now the oldest.
    rules.announce("A", [0]);
    rules.announce("A", [DA_PEER_REMEMBERED_BLOB_IDS]);

    expect(rules.want(1).starts).toEqual([]);
    expect(rules.want(0).starts).toEqual(["A 0"]);
    expect(rules.want(2).starts).toEqual(["A 2"]);
  });
});

describe("rule 3: request", () => {
  it("requests only a blob that is wanted and announced, and never asks a peer that did not announce it", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.connect("B");

    expect(rules.want(1).starts).toEqual([]);
    expect(rules.tick(3_600_000).starts).toEqual([]);
    expect(rules.announce("A", [2], 3_600_000).starts).toEqual([]);
    expect(rules.announce("A", [1], 3_600_000).starts).toEqual(["A 1"]);
  });

  it("does not request a blob it holds", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.connect("B");
    wantAt(rules, "A", [1]);
    rules.end("A 1", "found");

    // A second manifest names it while its checks run.
    expect(rules.want(1, 0).starts).toEqual([]);
    expect(rules.announce("B", [1]).starts).toEqual([]);
  });

  it("requests the blobs of the manifest accepted first, then blobs only offers name, in the order they became wanted", () => {
    const rules = rulesDriver();
    rules.connect("A");
    const busy = blobs(100, DA_PEER_MAX_REQUESTS_IN_FLIGHT - 1);
    wantAt(rules, "A", busy);
    rules.want(1);
    rules.want(2, 5);
    rules.want(3);
    rules.want(4, 3);
    rules.want(5);

    expect(rules.announce("A", [1, 2, 3, 4, 5]).starts).toEqual(["A 4"]);
    // A manifest accepted later names blob 3; a later one names blob 2
    // again and leaves it ahead of blob 3.
    rules.want(3, 7);
    rules.want(2, 9);
    const next = busy.map(
      (blob) => rules.end(`A ${blob.toString()}`, "found").starts,
    );
    expect(next.slice(0, 4)).toEqual([["A 2"], ["A 3"], ["A 1"], ["A 5"]]);
  });

  it("starts each blob in order when every one can start", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.want(1);
    rules.want(2, 1);
    rules.want(3, 0);

    expect(rules.announce("A", [1, 2, 3]).starts).toEqual([
      "A 3",
      "A 2",
      "A 1",
    ]);
  });

  it("has at most eight requests in flight at a peer", () => {
    const rules = rulesDriver();
    rules.connect("A");
    const wanted = blobs(0, DA_PEER_MAX_REQUESTS_IN_FLIGHT + 1);

    expect(wantAt(rules, "A", wanted).starts).toEqual(
      wanted.slice(0, -1).map((blob) => `A ${blob.toString()}`),
    );
    expect(rules.end("A 0", "found").starts).toEqual([
      `A ${DA_PEER_MAX_REQUESTS_IN_FLIGHT.toString()}`,
    ]);
  });

  it("asks the peer with the fewest of its requests in flight", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.connect("B");
    wantAt(rules, "A", [10, 11]);
    wantAt(rules, "B", [12]);
    rules.announce("A", [1]);
    rules.announce("B", [1]);

    expect(rules.want(1).starts).toEqual(["B 1"]);
  });

  it("breaks a tie for the peer that announced the blob first", () => {
    const rules = rulesDriver();
    rules.connect("A");
    rules.connect("B");
    rules.announce("B", [1]);
    rules.announce("A", [1, 2]);
    rules.announce("B", [2, 1]);

    expect(rules.want(1).starts).toEqual(["B 1"]);
    rules.end("B 1", "found");
    expect(rules.want(2).starts).toEqual(["A 2"]);
  });

  it("counts the member's manifest-by-header requests to a peer within its eight", () => {
    const rules = rulesDriver();
    expect(rules.rules.takeManifestPlace("A")).toBe(false);
    rules.connect("A");
    rules.connect("B");
    for (let place = 0; place < DA_PEER_MAX_REQUESTS_IN_FLIGHT; place += 1) {
      expect(rules.rules.takeManifestPlace("A")).toBe(true);
    }
    expect(rules.rules.takeManifestPlace("A")).toBe(false);

    expect(wantAt(rules, "A", [1]).starts).toEqual([]);
    expect(rules.releaseManifestPlace("A").starts).toEqual(["A 1"]);

    // With one manifest request in flight at A, a blob A announced first
    // goes to B.
    rules.end("A 1", "found");
    for (let place = 2; place < DA_PEER_MAX_REQUESTS_IN_FLIGHT; place += 1) {
      rules.releaseManifestPlace("A");
    }
    rules.announce("A", [2]);
    rules.announce("B", [2]);
    expect(rules.want(2).starts).toEqual(["B 2"]);
  });
});

describe("rule 4: hold back", () => {
  const peers = ["P0", "P1", "P2", "P3", "P4"];

  it("starts no request while 32 blobs wait for their checks or are in flight, across all peers", () => {
    const rules = rulesDriver();
    for (const peer of peers) {
      rules.connect(peer);
    }
    const wanted = blobs(0, DA_HOLD_BACK_BLOBS + 1);
    for (const blob of wanted) {
      rules.want(blob);
    }
    const started = peers.flatMap(
      (peer) => rules.announce(peer, wanted).starts,
    );
    expect(started).toHaveLength(DA_HOLD_BACK_BLOBS);
    expect(started).not.toContainEqual(
      expect.stringMatching(` ${DA_HOLD_BACK_BLOBS.toString()}$`),
    );

    // A whole copy keeps its place until its checks end.
    const [first] = started;
    expect(rules.end(first!, "found").starts).toEqual([]);
    expect(rules.checked(Number(first!.split(" ")[1])).starts).toEqual([
      expect.stringMatching(` ${DA_HOLD_BACK_BLOBS.toString()}$`),
    ]);
  });

  it("does not count a request open at a suspect", () => {
    const rules = rulesDriver();
    for (const peer of peers) {
      rules.connect(peer);
    }
    const perPeer = DA_PEER_MAX_REQUESTS_IN_FLIGHT;
    wantAt(rules, "P0", blobs(0, perPeer), 0);
    for (const [index, peer] of peers.slice(1, 4).entries()) {
      wantAt(rules, peer, blobs((index + 1) * perPeer, perPeer), 1_000);
    }
    expect(rules.open()).toHaveLength(DA_HOLD_BACK_BLOBS);
    expect(wantAt(rules, "P4", [100], 1_000).starts).toEqual([]);

    // P0's requests have been open 5 s: P0 is suspect and they stop
    // counting.
    expect(rules.tick(5_000).starts).toEqual(["P4 100"]);
  });

  it("does not count a request it starts at a suspect", () => {
    const rules = rulesDriver();
    for (const peer of peers) {
      rules.connect(peer);
    }
    wantAt(rules, "P0", [200]);
    rules.end("P0 200", "error");
    const perPeer = DA_PEER_MAX_REQUESTS_IN_FLIGHT;
    for (const [index, peer] of peers.slice(1).entries()) {
      wantAt(rules, peer, blobs(index * perPeer, perPeer));
    }
    expect(rules.open()).toHaveLength(DA_HOLD_BACK_BLOBS);
    rules.announce("P0", [300]);
    rules.announce("P1", [301]);
    rules.want(300);
    rules.want(301);
    rules.end("P1 0", "found");

    // One place frees: the request at the suspect takes none of it.
    expect(rules.checked(0).starts).toEqual(["P0 300", "P1 301"]);
  });
});
