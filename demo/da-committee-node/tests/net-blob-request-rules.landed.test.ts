import {
  DA_HOLD_BACK_BLOBS,
  DA_PEER_MAX_REQUESTS_IN_FLIGHT,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import { blobs, rulesDriver } from "./helpers/blob-request-rules.js";

const peersNamed = (...peers: string[]) => {
  const rules = rulesDriver();
  for (const peer of peers) {
    rules.connect(peer);
  }
  return rules;
};

describe("blobs backfill wants for landed blocks", () => {
  it("are asked of a connected peer that never announced them, and go to backfill", () => {
    const rules = peersNamed("A");
    expect(rules.wantLanded(1).starts).toEqual(["A 1"]);
    expect(rules.end("A 1", "found").delivered).toEqual([["A 1", "landed"]]);
  });

  it("prefer no announcer: the peer that announced the blob is not chosen over the first peer", () => {
    const rules = peersNamed("A", "B");
    rules.announce("B", [1]);
    expect(rules.wantLanded(1).starts).toEqual(["A 1"]);
  });

  it("come after every blob an offer or manifest wants when places are short", () => {
    const peers = ["P0", "P1", "P2", "P3", "P4"];
    const rules = peersNamed(...peers);
    const landed = blobs(1, DA_HOLD_BACK_BLOBS + 8);
    const started = landed.flatMap((blob) => rules.wantLanded(blob).starts);
    expect(started).toHaveLength(DA_HOLD_BACK_BLOBS);

    // Places are full: the offered blob waits, behind no landed blob.
    rules.announce("P4", [100]);
    expect(rules.want(100).starts).toEqual([]);
    const [first] = started;
    // A landed copy keeps its place until its file is written.
    expect(rules.end(first!, "found").starts).toEqual([]);
    expect(rules.landedWritten(Number(first!.split(" ")[1])).starts).toEqual([
      "P4 100",
    ]);
  });

  it("start no request while 32 places are taken", () => {
    const rules = peersNamed("P0", "P1", "P2", "P3", "P4");
    for (const blob of blobs(1, DA_HOLD_BACK_BLOBS)) {
      rules.wantLanded(blob);
    }
    expect(rules.open()).toHaveLength(DA_HOLD_BACK_BLOBS);
    const next = DA_HOLD_BACK_BLOBS + 1;
    expect(rules.wantLanded(next).starts).toEqual([]);
    // A copy backfill drops frees its place as a written one does.
    const [first] = rules.open();
    expect(rules.end(first!, "found").starts).toEqual([]);
    expect(rules.landedDropped(Number(first!.split(" ")[1])).starts).toEqual([
      expect.stringMatching(` ${next.toString()}$`),
    ]);
  });

  it("count within a peer's eight with the member's blobs and its manifest requests", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1, 2, 3]);
    for (const blob of [1, 2, 3]) {
      rules.want(blob);
    }
    expect(rules.rules.takeManifestPlace("A")).toBe(true);
    expect(rules.rules.takeManifestPlace("A")).toBe(true);
    const landed = blobs(10, DA_PEER_MAX_REQUESTS_IN_FLIGHT);
    const started = landed.flatMap((blob) => rules.wantLanded(blob).starts);
    expect(started).toEqual(["A 10", "A 11", "A 12"]);
    expect(rules.rules.takeManifestPlace("A")).toBe(false);
    expect(rules.releaseManifestPlace("A").starts).toEqual(["A 13"]);
  });

  it("are repeated at a peer that is not suspect, without aborting the first request", () => {
    const rules = peersNamed("A", "B");
    expect(rules.wantLanded(1).starts).toEqual(["A 1"]);
    const late = rules.tick(DA_SUSPECT_AFTER_MS);
    expect(late.starts).toEqual(["B 1"]);
    expect(late.aborts).toEqual([]);
  });
});

describe("out of peers", () => {
  it("is reported once every connected peer failed, and not while a request is open at a suspect", () => {
    const rules = peersNamed("A", "B");
    rules.wantLanded(1);
    expect(rules.end("A 1", "not_found").starts).toEqual(["B 1"]);
    // B is suspect with the request still open: not out of peers.
    expect(rules.tick(DA_SUSPECT_AFTER_MS).outOfPeers).toEqual([]);
    expect(rules.end("B 1", "error", DA_SUSPECT_AFTER_MS).outOfPeers).toEqual([
      1,
    ]);
    // Once.
    expect(rules.tick(2 * DA_SUSPECT_AFTER_MS).outOfPeers).toEqual([]);
    expect(rules.announce("A", [1]).starts).toEqual([]);
  });

  it("is reported when no peer is connected", () => {
    const rules = rulesDriver();
    expect(rules.wantLanded(1).outOfPeers).toEqual([1]);
  });

  it("is not reported for a blob the member alone wants", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1]);
    rules.want(1);
    expect(rules.end("A 1", "not_found").outOfPeers).toEqual([]);
  });

  it("ends when backfill says to try again: the same peers may be asked", () => {
    const rules = peersNamed("A", "B");
    rules.wantLanded(1);
    rules.end("A 1", "not_found");
    expect(rules.end("B 1", "error").outOfPeers).toEqual([1]);
    expect(rules.tryAgain(1).starts).toEqual(["A 1"]);
    expect(rules.end("A 1", "not_found").starts).toEqual(["B 1"]);
    expect(rules.end("B 1", "not_found").outOfPeers).toEqual([1]);
  });

  it("never makes a peer that served wrong bytes askable again", () => {
    const rules = peersNamed("A", "B");
    rules.wantLanded(1);
    expect(rules.end("A 1", "wrong_bytes").starts).toEqual(["B 1"]);
    expect(rules.end("B 1", "not_found").outOfPeers).toEqual([1]);
    expect(rules.tryAgain(1).starts).toEqual(["B 1"]);
    expect(rules.end("B 1", "not_found").outOfPeers).toEqual([1]);
    expect(rules.tryAgain(1).starts).toEqual(["B 1"]);
  });
});

describe("a blob the member and backfill both want", () => {
  it("is asked for as the member's: only of a peer that announced it", () => {
    const rules = peersNamed("A", "B");
    rules.want(1);
    expect(rules.wantLanded(1).starts).toEqual([]);
    expect(rules.announce("B", [1]).starts).toEqual(["B 1"]);
  });

  it("goes to the member, and backfill is told once the member wrote it", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1]);
    rules.want(1);
    rules.wantLanded(1);
    expect(rules.end("A 1", "found").delivered).toEqual([["A 1", "member"]]);
    expect(rules.written(1).landedFiles).toEqual([1]);
    expect(rules.checked(1).starts).toEqual([]);
  });

  it("is told to backfill at once when backfill wants a blob the member wrote and is still checking", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1]);
    rules.want(1);
    rules.end("A 1", "found");
    rules.written(1);
    expect(rules.wantLanded(1).landedFiles).toEqual([1]);
  });

  it("is asked for again for backfill when the member dropped its copy unwritten", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1]);
    rules.want(1);
    rules.wantLanded(1);
    rules.end("A 1", "found");
    expect(rules.checked(1).starts).toEqual(["A 1"]);
    expect(rules.end("A 1", "found").delivered).toEqual([["A 1", "landed"]]);
  });

  it("is not handed to the member while backfill's copy is unwritten", () => {
    const rules = peersNamed("A");
    rules.announce("A", [1]);
    rules.wantLanded(1);
    rules.end("A 1", "found");
    expect(rules.want(1).starts).toEqual([]);
    expect(rules.landedWritten(1).starts).toEqual(["A 1"]);
    expect(rules.end("A 1", "found").delivered).toEqual([["A 1", "member"]]);
  });

  it("stays wanted for backfill when the member no longer wants it", () => {
    const rules = peersNamed("A", "B");
    rules.announce("B", [1]);
    rules.want(1);
    rules.wantLanded(1);
    expect(rules.unwant(1).aborts).toEqual([]);
    expect(rules.end("B 1", "not_found").starts).toEqual(["A 1"]);
  });
});
