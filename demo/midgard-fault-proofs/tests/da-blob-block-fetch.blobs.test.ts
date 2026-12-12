import { DA_SUSPECT_AFTER_MS } from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  asked,
  block,
  expectEnded,
  network,
  NOT_FOUND,
  releaseAll,
  statuses,
} from "./support/da-blob-network.js";

describe("fetching a block's blobs", () => {
  it("asks different peers for different blobs at once, evenly", async () => {
    const target = await block(6);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => "hold" },
      c: { blob: () => "hold" },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 6);

    expect(["a", "b", "c"].map((peer) => net.open(peer, "blob"))).toEqual([
      2, 2, 2,
    ]);
    expect(new Set(net.held().map((entry) => entry.index)).size).toBe(6);
    // Responses arrive out of order. The verifier expects manifest order.
    for (const request of net.held().reverse()) request.release?.(true);
    const fetched = await result;
    expect(fetched.ok).toBe(true);
    expect(fetched.attempts).toEqual([]);
    expectEnded(net);
  });

  it("never has more than eight requests open at a peer, manifests included", async () => {
    const target = await block(30);
    let holding = true;
    const hold = () => (holding ? "hold" : undefined);
    const net = network(target, {
      a: { manifest: "hold", blob: hold },
      b: { blob: hold },
    });
    const most = new Map<string, number>();
    const record = () => {
      for (const peer of ["a", "b"]) {
        most.set(peer, Math.max(most.get(peer) ?? 0, net.open(peer)));
      }
      return false;
    };
    void net.until(record);
    const result = net.fetch();
    await net.until(() => net.held().length === 16);

    expect([net.open("a", "blob"), net.open("b", "blob")]).toEqual([7, 8]);
    holding = false;
    releaseAll(net);
    expect((await result).ok).toBe(true);
    expect(Object.fromEntries(most)).toEqual({ a: 8, b: 8 });
    expectEnded(net);
  });

  it("does not ask a suspect peer while another untried peer is left", async () => {
    const target = await block(30);
    let holding = true;
    const net = network(target, {
      a: { blob: () => NOT_FOUND },
      b: { blob: () => (holding ? "hold" : undefined) },
      c: { blob: () => (holding ? "hold" : undefined) },
    });
    const result = net.fetch();
    await net.until(
      () =>
        asked(net, "a").length === 8 &&
        net.open("a") === 0 &&
        net.held().length === 16,
    );

    holding = false;
    releaseAll(net);
    const fetched = await result;
    expect(fetched.ok).toBe(true);
    // Its first eight, all before it failed one; none after.
    expect(asked(net, "a")).toHaveLength(8);
    expect(statuses(fetched)).toEqual(
      Array.from({ length: 8 }, () => "a blob-by-id not_found"),
    );
    expectEnded(net);
  });

  it("asks a suspect peer when no other untried peer is left", async () => {
    const target = await block(2);
    const net = network(target, {
      a: { blob: (index) => (index === 0 ? NOT_FOUND : undefined) },
      b: { blob: (index) => (index === 1 ? new Error("reset") : undefined) },
    });
    const fetched = await net.fetch();

    expect(fetched.ok).toBe(true);
    expect(asked(net, "a")).toEqual([0, 1]);
    expect(asked(net, "b")).toEqual([1, 0]);
    expect(statuses(fetched)).toEqual([
      "a blob-by-id not_found",
      "b blob-by-id transport_error",
    ]);
    expectEnded(net);
  });

  it("repeats a request open for 5 s elsewhere, and aborts it once another copy wins", async () => {
    const target = await block(1);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => "hold" },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 1);
    const slow = net.held()[0];
    expect(slow.peerId).toBe("a");

    net.advance(DA_SUSPECT_AFTER_MS);
    await net.until(() => net.held().length === 2);
    expect(slow.signal.aborted).toBe(false);
    net.held()[1].release?.(true);
    const fetched = await result;

    expect(fetched.ok).toBe(true);
    expect(slow.signal.aborted).toBe(true);
    expect(statuses(fetched)).toEqual(["a blob-by-id timeout"]);
    expectEnded(net);
  });

  it("clears a peer's mark when a request to it finds within 5 s", async () => {
    const target = await block(4);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => "hold" },
      c: { blob: () => "hold" },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 4);
    const first = (peerId: string, index: number) =>
      net
        .held()
        .find((entry) => entry.peerId === peerId && entry.index === index);

    // a fails blob 0 and becomes suspect; blob 0 goes to b.
    first("a", 0)?.release?.(false);
    await net.until(() => asked(net, "b").includes(0));
    // a finds blob 3, which clears the mark; c fails blob 2, whose untried
    // peers are a, now trusted and idle, and b, trusted and busier.
    first("a", 3)?.release?.(true);
    first("c", 2)?.release?.(false);
    await net.until(
      () => asked(net, "a").includes(2) || asked(net, "b").includes(2),
    );

    expect(asked(net, "a")).toEqual([0, 3, 2]);
    releaseAll(net);
    expect((await result).ok).toBe(true);
    expectEnded(net);
  });
});
