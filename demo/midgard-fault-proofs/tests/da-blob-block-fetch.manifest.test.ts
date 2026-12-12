import { describe, expect, it } from "vitest";

import {
  asked,
  block,
  expectEnded,
  manifestOf,
  network,
  NOT_FOUND,
  statuses,
} from "./support/da-blob-network.js";

describe("choosing a block's manifest", () => {
  it("uses the next peer's manifest when the bytes built from one are refused", async () => {
    const target = await block(3);
    const net = network(target, {
      w: { manifest: manifestOf([...target.blobs].reverse()) },
      h: { manifest: "hold" },
    });
    const result = net.fetch();
    await net.until(() => net.sent.some((entry) => entry.index !== undefined));
    net.held()[0].release?.(true);
    const fetched = await result;

    expect(fetched.ok && fetched.sourcePeerId).toBe("h");
    expect(statuses(fetched)).toEqual([
      "w manifest-by-header failed_verification",
    ]);
    expectEnded(net);
  });

  it("uses the next peer's manifest when a blob one lists cannot be had", async () => {
    const target = await block(2);
    const stranger = (await block(1)).blobs[0];
    const net = network(target, {
      w: { manifest: manifestOf([...target.blobs, stranger]) },
      h: { manifest: "hold" },
    });
    const result = net.fetch();
    await net.until(
      () => asked(net, "h").includes(-1) && asked(net, "w").includes(-1),
    );
    net.held()[0].release?.(true);
    const fetched = await result;

    expect(fetched.ok && fetched.sourcePeerId).toBe("h");
    expect(statuses(fetched)).toEqual([
      "h blob-by-id not_found",
      "w blob-by-id not_found",
    ]);
    expectEnded(net);
  });

  it.each([1, -1])(
    "refuses a manifest that declares a blob's length off by %i",
    async (offBy) => {
      const target = await block(2);
      const declared = (blob: Buffer) => blob.length + offBy;
      const net = network(target, {
        w: { manifest: manifestOf(target.blobs, declared) },
        h: { manifest: "hold" },
      });
      const result = net.fetch();
      await net.until(() =>
        net.sent.some((entry) => entry.index !== undefined),
      );
      net.held()[0].release?.(true);
      const fetched = await result;

      expect(fetched.ok && fetched.sourcePeerId).toBe("h");
      expect(statuses(fetched)).toEqual([
        "w manifest-by-header invalid_content",
      ]);
      expectEnded(net);
    },
  );

  it("does not try a manifest again from a second peer", async () => {
    const target = await block(2);
    const net = network(target, {
      a: { blob: (index) => (index === 0 ? NOT_FOUND : undefined) },
      b: { blob: (index) => (index === 0 ? NOT_FOUND : undefined) },
    });
    const fetched = await net.fetch();

    expect(fetched.ok).toBe(false);
    expect(
      [...asked(net, "a"), ...asked(net, "b")].filter((i) => i === 0),
    ).toHaveLength(2);
    expectEnded(net);
  });
});

describe("ending a fetch", () => {
  it("aborts a manifest request still open when the block is fetched", async () => {
    const target = await block(1);
    const net = network(target, { a: {}, b: { manifest: "hold" } });

    expect((await net.fetch()).ok).toBe(true);
    expectEnded(net);
  });

  it("lets a verifier's fault escape rather than blame a peer", async () => {
    const target = await block(1);
    const net = network(target, { a: {} });

    await expect(
      net.fetch(() => Promise.reject(new Error("verifier fault"))),
    ).rejects.toThrow("verifier fault");
    expectEnded(net);
  });
});
