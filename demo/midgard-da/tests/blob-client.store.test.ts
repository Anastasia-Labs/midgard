import { randomBytes } from "node:crypto";
import { existsSync, readdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DA_SEQUENCER_BACKPRESSURE_BLOBS,
  daBlobId,
  decodeDaBlob,
  encodeDaBlob,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import {
  decodeDaBlockProposal,
  encodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import { describe, expect, it } from "vitest";

import { DaBlobStore } from "../src/blob-store.js";
import {
  block,
  daClientRig,
  FINGERPRINT,
  hex,
  memorySealedBlocks,
  TOPICS,
  transaction,
} from "./helpers/da-client-rig.js";

/** A committee every member of which is a first-hop peer. */
const SMALL = { size: 4, threshold: 3 } as const;
const BOUND = DA_SEQUENCER_BACKPRESSURE_BLOBS;

const rig = daClientRig();

/** The rig once every member is a ready first-hop peer. */
const readyRig = async (
  options: Omit<
    NonNullable<Parameters<typeof rig.start>[0]>,
    keyof typeof SMALL
  > = {},
) => {
  const net = await rig.start({ ...SMALL, ...options });
  await net.untilReady(net.members.map((member) => member.peerId));
  return net;
};

const pendingNames = (root: string) => readdirSync(join(root, "pending"));

describe("the DA client's blob files", () => {
  it("recovers a failed cut without deleting files a backfill is writing", async () => {
    const sealed = memorySealedBlocks();
    const put = sealed.store.put;
    let interrupted = false;
    sealed.store.put = async (key, manifest, time) => {
      await put(key, manifest, time);
      if (!interrupted) {
        interrupted = true;
        throw new Error("commit interrupted");
      }
    };
    const net = await readyRig({ sealed });
    const tx = transaction(64);
    await net.client.accept([tx]);
    await net.client.mark();
    await net.client.advanceSelection();
    await net.client.accept([transaction(64)]);
    await net.client.mark();
    const backfill = await encodeDaBlob(encodeDaEntryList([]));
    const id = daBlobId(backfill);
    await net.blobStore.writePending(id, backfill);
    const first = block([tx]);
    await expect(net.client.seal(first)).rejects.toThrow("commit interrupted");
    await net.client.discardSelection();
    expect(pendingNames(net.root)).toEqual([hex(id)]);
    await net.checkProof(await net.client.seal(first));
  });

  it("reserves twenty independent cuts, including an overlapping suffix, across a seal retry", async () => {
    const net = await readyRig();
    const tx = () => transaction(64);
    const first = block([tx()]);
    const rest = Array.from({ length: 19 }, () => block([tx(), tx()]));
    const offer = async (child: typeof first) => {
      for (const entry of child.transactions) {
        await net.client.accept([entry]);
        await net.client.mark();
      }
      expect(net.client.transactionCuts().map((c) => c.count)).toEqual(
        child.transactions.map(() => 1),
      );
    };
    // The first selection had one complete offer beyond its chosen prefix.
    await offer(block([...first.transactions, rest[0]!.transactions[0]!]));
    for (const child of rest) {
      await net.client.advanceSelection();
      expect(net.client.transactionCuts()).toEqual([]);
      await offer(child);
    }
    await expect(net.client.advanceSelection()).rejects.toMatchObject({
      code: "invalid_input",
    });
    expect(net.offered()).toHaveLength(39);
    const proof = await net.client.seal(first);
    await net.checkProof(proof);
    expect(pendingNames(net.root)).toHaveLength(38);
    // Re-collecting the first header must not discard the second book.
    expect((await net.client.seal(first)).daCommitment).toEqual(
      proof.daCommitment,
    );
    for (const child of rest) {
      const { blobs } = await net.checkProof(await net.client.seal(child));
      expect(blobs).toHaveLength(2);
      const entries = (
        await Promise.all(blobs.map((b) => decodeDaBlob(b)))
      ).flat();
      expect(
        entries.map((e) => (e.kind === "transaction" ? hex(e.tx) : e.kind)),
      ).toEqual(child.transactions.map((t) => hex(t.bytes)));
    }
    expect(net.offered()).toHaveLength(39);
    expect(net.client.health().outstandingBlobs).toBe(0);
    expect(pendingNames(net.root)).toEqual([]);
  });

  it("keeps later selections local beyond the shared network budget and releases all on worker replacement", async () => {
    const net = await readyRig();
    const cut = async () => {
      const entry = transaction(64);
      await net.client.accept([entry]);
      await net.client.mark();
      return entry;
    };
    const first = await cut();
    for (let i = 1; i < BOUND; i++) await cut();
    expect(net.client.health().cuttingStopped).toBe(true);
    await net.client.advanceSelection();
    expect(net.client.health().cuttingStopped).toBe(false);
    const later = [await cut(), await cut()];
    expect(net.client.transactionCuts().map((c) => c.count)).toEqual([1, 1]);
    expect(net.offered()).toHaveLength(BOUND);
    await net.checkProof(await net.client.seal(block([first])));
    expect(net.offered()).toHaveLength(BOUND + 2);
    const { blobs } = await net.checkProof(await net.client.seal(block(later)));
    expect(blobs).toHaveLength(2);
    expect(net.offered()).toHaveLength(BOUND + 2);
    await cut();
    await net.client.advanceSelection();
    await cut();
    await net.client.accept([transaction(32)]);
    await net.client.discardSelection();
    await net.client.mark();
    expect(net.client.transactionCuts()).toEqual([]);
    expect(net.client.health().outstandingBlobs).toBe(0);
    expect(pendingNames(net.root)).toEqual([]);
  });

  it("does not duplicate transactions when an interrupted selection starts again inside an open blob", async () => {
    const net = await readyRig();
    const selected = [transaction(64), transaction(64)];
    await net.client.accept([selected[0]!]);
    await net.client.accept(selected);
    await net.client.mark();
    const proof = await net.client.seal(block(selected));
    const { blobs } = await net.checkProof(proof);
    const entries = (
      await Promise.all(blobs.map((blob) => decodeDaBlob(blob)))
    ).flat();
    expect(
      entries.map((e) => (e.kind === "transaction" ? hex(e.tx) : e.kind)),
    ).toEqual(selected.map((tx) => hex(tx.bytes)));
  });

  it("recuts a stale witness even when the body id is unchanged", async () => {
    const net = await readyRig();
    const offered = transaction(64);
    await net.client.accept([offered]);
    await net.client.mark();

    const inner = encodeDaEntryList([
      { kind: "transaction", tx: offered.bytes },
    ]);
    expect(net.client.transactionCuts()).toEqual([
      {
        count: 1,
        digest: daBlobId(inner),
        byteLength: (await encodeDaBlob(inner)).length,
      },
    ]);
    const replacement = { id: offered.id, bytes: randomBytes(64) };
    const proof = await net.client.seal(block([replacement]));
    expect(net.client.transactionCuts()).toEqual([]);
    const { blobs } = await net.checkProof(proof);
    expect(await decodeDaBlob(blobs[0]!)).toEqual([
      { kind: "transaction", tx: replacement.bytes },
    ]);
  });

  it("clears early offers when a restarted round reuses a sealed manifest", async () => {
    const net = await readyRig();
    const selected = [transaction(64)];
    const entries = [
      {
        kind: "transitionStep" as const,
        key: Buffer.of(0),
        value: Buffer.of(1),
      },
    ];
    const final = block(selected, entries);
    const original = await net.client.seal(final);

    // A restarted port can replay just a prefix without closing any list.
    // Sealing the stored header must discard those open lists too.
    await net.client.accept(selected);
    await net.client.trace(entries, false);
    await net.client.seal(final);
    await net.client.mark();
    await net.client.trace([], true);
    expect(net.client.health().outstandingBlobs).toBe(0);

    const before = net.offered().length;
    for (let round = 0; round < 2; round += 1) {
      await net.client.accept(selected);
      await net.client.mark();
      await net.client.trace(entries, true);
    }
    expect(net.offered()).toHaveLength(before + 2);
    expect(net.client.health().outstandingBlobs).toBe(2);
    const retry = await net.client.seal(final);
    expect(retry.daCommitment).toEqual(original.daCommitment);
    expect(net.client.health().outstandingBlobs).toBe(0);
    expect(pendingNames(net.root)).toEqual([]);
    await net.checkProof(retry);
  });

  it("keeps a durable cut but publishes nothing if cancelled during the write", async () => {
    const cancelled = new AbortController();
    const sealed = memorySealedBlocks();
    const put = sealed.store.put;
    sealed.store.put = async (key, manifest, time) => {
      await put(key, manifest, time);
      cancelled.abort();
    };
    const net = await readyRig({ sealed });
    const selected = block([transaction(64)]);
    await expect(
      net.client.seal(selected, cancelled.signal),
    ).rejects.toMatchObject({ code: "aborted" });
    expect(net.offered()).toEqual([]);
    expect(net.publishedOn(TOPICS.manifests)).toEqual([]);
    expect(net.client.health().outstandingBlobs).toBe(0);
    expect(pendingNames(net.root)).toEqual([]);
    expect(sealed.puts).toHaveLength(1);
  });

  it("offers stable trace entries before seal and only reuses an exact match", async () => {
    const net = await readyRig();
    const step = {
      kind: "transitionStep" as const,
      key: Buffer.of(0),
      value: randomBytes(600_000),
    };
    const event = {
      kind: "eventToStep" as const,
      key: randomBytes(32),
      value: Buffer.of(0),
    };
    const pair = [step, event];
    const next = { ...step, key: Buffer.of(1), value: randomBytes(600_000) };
    await net.client.trace(pair, false);
    expect(net.offered()).toHaveLength(0);
    await net.client.trace([next], false);
    expect(net.offered()).toHaveLength(1);
    await net.client.trace([], true);
    const early = net.offered();
    expect(early).toHaveLength(2);

    // Changing a post-state root after a rebase invalidates the second blob.
    const changed = { ...next, value: randomBytes(600_000) };
    const proof = await net.client.seal(block([], [...pair, changed]));
    const { blobs } = await net.checkProof(proof);
    expect(blobs).toHaveLength(2);
    const ids = blobs.map((blob) => hex(daBlobId(blob)));
    expect(ids[0]).toBe(early[0]);
    expect(ids[1]).not.toBe(early[1]);
    expect(net.offered()).toEqual([...early, ids[1]]);
    const [rebuilt] = await decodeDaBlob(blobs[1]!);
    expect(
      rebuilt?.kind === "transitionStep" && changed.value.equals(rebuilt.value),
    ).toBe(true);
    expect(pendingNames(net.root)).toEqual([]);
    expect(net.client.health().outstandingBlobs).toBe(0);
  });

  it("lists a blob made early whose transactions are all in the block without offering it again, and deletes a mixed one and cuts its block transaction again", async () => {
    const net = await readyRig();
    const [t1, t2, t3, outside] = Array.from({ length: 4 }, () =>
      transaction(1_000),
    );
    await net.client.accept([t1!]);
    await net.client.mark();
    await net.client.accept([t2!, outside!]);
    await net.client.mark();
    const [allIn, mixed] = net.offered();

    const proof = await net.client.seal(block([t1!, t2!, t3!]));

    const { blobs } = await net.checkProof(proof);
    const [listed, cut] = blobs.map((blob) => hex(daBlobId(blob)));
    expect(blobs).toHaveLength(2);
    expect(listed).toBe(allIn);
    expect(net.offered()).toEqual([allIn, mixed, cut]);
    expect(
      (await decodeDaBlob(blobs[1]!)).map((entry) =>
        entry.kind === "transaction" ? hex(entry.tx) : entry.kind,
      ),
    ).toEqual([hex(t2!.bytes), hex(t3!.bytes)]);
    expect(
      await net.blobStore.read(Buffer.from(mixed!, "hex")),
    ).toBeUndefined();
    // The row was written and the block's files moved before anything about
    // it was published.
    expect(pendingNames(net.root)).toEqual([]);
    expect(net.publishedOn(TOPICS.offers)[2]!.pending).toEqual([]);
    expect(net.publishedOn(TOPICS.manifests)[0]!.pending).toEqual([]);
    expect(net.client.health().outstandingBlobs).toBe(0);
  });

  it("starts the next block at the first transaction left by a partial cut", async () => {
    const net = await readyRig();
    const [a, b, c, d, e] = Array.from({ length: 5 }, () => transaction(200));
    for (const batch of [[a!], [b!, c!], [d!]]) {
      await net.client.accept(batch);
      await net.client.mark();
    }
    await net.checkProof(await net.client.seal(block([a!, b!])));
    const next = [c!, d!, e!];
    await net.client.accept(next);
    await net.client.mark();
    const digest = daBlobId(
      encodeDaEntryList(
        next.map(({ bytes }) => ({ kind: "transaction" as const, tx: bytes })),
      ),
    );
    expect(net.client.transactionCuts()).toEqual([
      expect.objectContaining({ count: 3, digest }),
    ]);
    const offered = net.offered().at(-1);
    const { blobs } = await net.checkProof(await net.client.seal(block(next)));
    expect(blobs.map((blob) => hex(daBlobId(blob)))).toEqual([offered]);
    expect(pendingNames(net.root)).toEqual([]);
  });

  it("keeps a sealed blob when a later block splits a fresh offer of the same transactions", async () => {
    const net = await readyRig();
    const first = transaction(64);
    const second = transaction(64);
    await net.client.accept([first, second]);
    await net.client.mark();
    const original = await net.client.seal(block([first, second]));
    const { blobs } = await net.checkProof(original);
    const id = daBlobId(blobs[0]!);
    // A rollback re-admits the same batch, but this round ends earlier.
    await net.client.accept([first, second]);
    await net.client.mark();
    expect(pendingNames(net.root)).toContain(hex(id));
    await net.client.seal(block([first]));
    expect(pendingNames(net.root)).not.toContain(hex(id));
    expect((await net.blobStore.read(id))?.equals(blobs[0]!)).toBe(true);
  });

  it("stops cutting at the bound and releases unused offers at seal", async () => {
    const net = await readyRig();
    const cutOne = async () => {
      const one = transaction(64);
      await net.client.accept([one]);
      await net.client.mark();
      return one;
    };
    const first = await cutOne();
    for (let made = 1; made < BOUND - 1; made += 1) {
      await cutOne();
    }
    expect(net.client.health()).toMatchObject({
      outstandingBlobs: BOUND - 1,
      cuttingStopped: false,
    });

    // The second transaction closes the first blob at the limit. A mark
    // must not close the open tail too and take us one over.
    await net.client.accept([transaction(600_000), transaction(600_000)]);
    await net.client.mark();
    expect(net.client.health()).toMatchObject({
      outstandingBlobs: BOUND,
      cuttingStopped: true,
    });
    await cutOne();
    expect(net.client.health().outstandingBlobs).toBe(BOUND);
    expect(net.offered()).toHaveLength(BOUND);

    const stale = net.offered().slice(1);
    await net.checkProof(await net.client.seal(block([first])));
    expect(net.client.health()).toMatchObject({
      outstandingBlobs: 0,
      cuttingStopped: false,
    });
    expect(pendingNames(net.root)).toEqual([]);
    for (const blobId of stale)
      expect(
        await net.blobStore.read(Buffer.from(blobId, "hex")),
      ).toBeUndefined();
    await cutOne();
    expect(net.client.health().outstandingBlobs).toBe(1);
    expect(net.offered()).toHaveLength(BOUND + 1);
  });

  it("discards open and closed offers when a commit ends before seal", async () => {
    const net = await readyRig();
    await net.client.accept([transaction(64)]);
    await net.client.mark();
    await net.client.accept([transaction(64)]);
    await net.client.discardSelection();
    await net.client.mark();
    expect(net.client.transactionCuts()).toEqual([]);
    expect(pendingNames(net.root)).toEqual([]);
  });

  it("on start moves the pending files a sealed block names, deletes the rest, publishes each unlanded manifest once, and a seal of a sealed header cuts nothing", async () => {
    const root = await rig.tempDir();
    const files = new DaBlobStore(root);
    const blobs5 = await Promise.all(
      Array.from({ length: 5 }, () =>
        encodeDaBlob(
          encodeDaEntryList([{ kind: "transaction", tx: randomBytes(64) }]),
        ),
      ),
    );
    const [a, b, c, d, e] = blobs5 as [Buffer, Buffer, Buffer, Buffer, Buffer];
    await Promise.all(blobs5.map((x) => files.writePending(daBlobId(x), x)));
    await files.syncPending();
    await Promise.all([b, e].map((x) => files.move(daBlobId(x))));
    writeFileSync(join(root, "pending", "partial.tmp"), "torn");
    const sealed = memorySealedBlocks();
    const row = (xs: readonly Buffer[]) => {
      const header = randomBytes(64);
      const manifest = encodeDaBlockManifest({
        deploymentFingerprint: FINGERPRINT,
        header,
        blobs: xs.map((x) => ({ blobId: daBlobId(x), byteLength: x.length })),
      });
      const key = hex(computeHash28(header));
      sealed.rows.set(key, manifest);
      return { header, manifest, key };
    };
    const unlanded = row([a, b]);
    sealed.landed.add(row([c]).key);
    const alsoUnlanded = row([e]);
    const net = await readyRig({ root, sealed });

    expect(pendingNames(root)).toEqual([]);
    for (const blob of [a, c]) {
      const name = hex(daBlobId(blob));
      expect(existsSync(join(root, name.slice(0, 4), name))).toBe(true);
    }
    expect(
      await Promise.all(
        [a, b, c, e].map((x) => net.blobStore.read(daBlobId(x))),
      ),
    ).toEqual([a, b, c, e]);
    expect(await net.blobStore.read(daBlobId(d))).toBeUndefined();
    const publishedManifests = () =>
      net
        .publishedOn(TOPICS.manifests)
        .map(({ data }) => decodeDaBlockProposal(data));
    expect(publishedManifests().map((p) => hex(p.manifestBytes))).toEqual(
      [unlanded.manifest, alsoUnlanded.manifest].map(hex),
    );

    const proof = await net.client.seal({
      header: unlanded.header,
      blockTimeMs: 1_999,
      transactions: [transaction(1_000)],
      entries: [],
    });
    expect((await net.checkProof(proof)).blobs.map(hex)).toEqual(
      [a, b].map(hex),
    );
    expect(net.offered()).toEqual([]);
    expect(net.sealed.puts).toEqual([unlanded.key]);
    expect(net.sealed.blockTimes.get(unlanded.key)).toBe(1_999);
    expect(publishedManifests()[2]).toMatchObject({ blockTimeMs: 1_999n });
    expect(hex(publishedManifests()[2]!.manifestBytes)).toBe(
      hex(unlanded.manifest),
    );
  });
});
