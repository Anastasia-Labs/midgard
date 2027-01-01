import {
  DA_READER_REQUEST_LIMIT_MS,
  DA_SUSPECT_AFTER_MS,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  asked,
  block,
  expectEnded,
  network,
  NOT_FOUND,
  releaseAll,
  statuses,
  turn,
} from "./support/da-blob-network.js";

/** From the suspect limit to the reader's request limit. */
const REST_OF_LIMIT = DA_READER_REQUEST_LIMIT_MS - DA_SUSPECT_AFTER_MS;

describe("waiting for slow peers", () => {
  it("fetches a block over a slow link, every request open past 5 s, at most eight open at a peer", async () => {
    const target = await block(30);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => "hold" },
      c: { blob: () => "hold" },
    });
    const most = new Map<string, number>();
    void net.until(() => {
      for (const peer of ["a", "b", "c"]) {
        most.set(peer, Math.max(most.get(peer) ?? 0, net.open(peer)));
      }
      return false;
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 24);

    // Each round, the requests open now pass 5 s, then answer.
    while (net.held().length > 0) {
      const late = net.held();
      net.advance(DA_SUSPECT_AFTER_MS);
      await turn();
      for (const entry of late) entry.release?.(true);
      await turn();
    }
    const fetched = await result;

    expect(fetched.ok).toBe(true);
    expect(Object.fromEntries(most)).toEqual({ a: 8, b: 8, c: 8 });
    expect(statuses(fetched).map((status) => status.slice(2))).toEqual(
      Array.from({ length: 30 }, () => "blob-by-id timeout"),
    );
    expectEnded(net);
  });

  it("waits while every peer left is full of requests past 5 s, and fetches the block when they answer", async () => {
    const target = await block(17);
    let holding = true;
    const hold = () => (holding ? "hold" : undefined);
    const net = network(target, { a: { blob: hold }, b: { blob: hold } });
    const result = net.fetch();
    await net.until(() => net.held().length === 16);

    net.advance(DA_SUSPECT_AFTER_MS);
    await turn();
    // Blob 16 waits for a free slot; the others wait for their requests.
    expect([net.open("a"), net.open("b")]).toEqual([8, 8]);
    expect(net.sent).toHaveLength(18);
    holding = false;
    releaseAll(net);
    const fetched = await result;

    expect(fetched.ok).toBe(true);
    expect(statuses(fetched).sort()).toEqual([
      ...Array.from({ length: 8 }, () => "a blob-by-id timeout"),
      ...Array.from({ length: 8 }, () => "b blob-by-id timeout"),
    ]);
    expectEnded(net);
  });

  it("does not fail a blob tried at every peer while a request for it is open", async () => {
    const target = await block(1);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => NOT_FOUND },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 1);

    net.advance(DA_SUSPECT_AFTER_MS);
    await turn();
    expect(asked(net, "b")).toEqual([0]);
    expect(net.held()).toHaveLength(1);
    net.held()[0].release?.(true);
    const fetched = await result;

    expect(fetched.ok && fetched.sourcePeerId).toBe("a");
    expect(statuses(fetched)).toEqual([
      "a blob-by-id timeout",
      "b blob-by-id not_found",
    ]);
    expectEnded(net);
  });

  it("does not give up the manifest while a request for it is open", async () => {
    const target = await block(1);
    const net = network(target, {
      a: { manifest: "hold" },
      b: { manifest: NOT_FOUND },
    });
    const result = net.fetch();
    await turn();

    net.advance(DA_SUSPECT_AFTER_MS);
    await turn();
    expect(net.held()).toHaveLength(1);
    net.held()[0].release?.(true);
    const fetched = await result;

    expect(fetched.ok && fetched.sourcePeerId).toBe("a");
    expect(statuses(fetched)).toEqual([
      "b manifest-by-header not_found",
      "a manifest-by-header timeout",
    ]);
    expectEnded(net);
  });

  it("aborts a request open for 120 s, freeing its slot, and gives up once no peer is left", async () => {
    const target = await block(17);
    // Neither peer answers an aborted request: only the fetch frees a slot.
    const net = network(target, {
      a: { blob: () => "deaf" },
      b: { blob: () => "deaf" },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 16);
    const first = net.held();

    net.advance(DA_SUSPECT_AFTER_MS);
    await turn();
    net.advance(REST_OF_LIMIT);
    await turn();
    expect(first.filter((entry) => !entry.signal.aborted)).toEqual([]);
    // Each blob asked again at the other peer, in the slots the aborts freed.
    expect([net.open("a"), net.open("b")]).toEqual([8, 8]);

    net.advance(DA_SUSPECT_AFTER_MS);
    await turn();
    net.advance(REST_OF_LIMIT);
    const fetched = await result;

    expect(fetched.ok).toBe(false);
    // One attempt for each request, none for its abort.
    expect(statuses(fetched).map((status) => status.slice(2))).toEqual(
      Array.from({ length: 32 }, () => "blob-by-id timeout"),
    );
    expectEnded(net);
  });

  it("aborts only the request open for 120 s, not the rest of its blob's", async () => {
    const target = await block(1);
    const net = network(target, {
      a: { blob: () => "hold" },
      b: { blob: () => "hold" },
    });
    const result = net.fetch();
    await net.until(() => net.held().length === 1);
    const slow = net.held()[0];

    net.advance(DA_SUSPECT_AFTER_MS);
    await net.until(() => net.held().length === 2);
    const repeat = net.held()[1];
    net.advance(REST_OF_LIMIT);
    await turn();
    expect([slow.signal.aborted, repeat.signal.aborted]).toEqual([true, false]);
    expect(net.sent).toHaveLength(4);
    repeat.release?.(true);
    const fetched = await result;

    expect(fetched.ok && fetched.sourcePeerId).toBe("a");
    expect(statuses(fetched)).toEqual([
      "a blob-by-id timeout",
      "b blob-by-id timeout",
    ]);
    expectEnded(net);
  });
});
