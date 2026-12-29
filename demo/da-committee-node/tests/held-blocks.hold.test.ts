import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";

import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import type { Pool } from "pg";
import { beforeAll, describe, expect, it } from "vitest";

import type {
  BlockToHold,
  HeldBlocks,
  HoldProof,
} from "../src/store/held-blocks.js";
import {
  BACKFILL,
  blobRoot,
  countingSigner,
  expectStored,
  openHeldBlocks,
  openHeldBlocksDatabase,
  pendingPath,
  PRUNE_BOUNDARY,
  rowsFor,
  Stop,
  StoppingBlobStore,
  type TestBlob,
  testBlob,
  testBlock,
  testPool,
  writePending,
} from "./helpers/held-blocks.js";

let url: string;
let observer: Pool;

beforeAll(async () => {
  url = await openHeldBlocksDatabase();
  observer = testPool(url);
});

/** A fresh member: an empty blob root, its store and held blocks. */
const member = async () => {
  const root = await blobRoot();
  const store = new DaBlobStore(root);
  return { root, store, blocks: openHeldBlocks(url, store) };
};

const landed = async (headerHash: Uint8Array): Promise<boolean> =>
  (
    await observer.query<{ landed: boolean }>(
      "SELECT landed FROM committee_blocks WHERE header_hash = $1",
      [headerHash],
    )
  ).rows[0].landed;

/** The held block equals `block` with `signature`. */
const expectHeldAs = async (
  blocks: HeldBlocks,
  block: BlockToHold,
  signature: Buffer | null,
) => {
  const held = await blocks.lookup(block.headerHash);
  expect(held?.header.equals(block.header)).toBe(true);
  expect(held?.commitment.equals(block.commitment)).toBe(true);
  expect(
    signature === null
      ? held?.signature === null
      : held?.signature?.equals(signature),
  ).toBe(true);
  expect(held?.blobs).toHaveLength(block.blobs.length);
  block.blobs.forEach((blob, index) => {
    expect(Buffer.compare(held!.blobs[index].blobId, blob.blobId)).toBe(0);
    expect(held!.blobs[index].byteLength).toBe(blob.byteLength);
  });
};

const signatureOf = (result: { kind: string; signature?: Buffer | null }) => {
  expect(result.signature).toBeInstanceOf(Buffer);
  return result.signature as Buffer;
};

describe("holding a block", () => {
  it("writes the row, its signature and its blob list in order, and moves every file into the store", async () => {
    const { root, store, blocks } = await member();
    const blobs = [testBlob(), testBlob(2_048), testBlob(3)];
    await writePending(store, blobs);
    const block = testBlock(blobs);
    const signer = countingSigner();

    const result = await blocks.hold(block, signer.proof);

    expect(result.kind).toBe("held");
    expect(signatureOf(result)).toHaveLength(64);
    expect(signer.calls).toBe(1);
    await expectHeldAs(blocks, block, signatureOf(result));
    expect(await landed(block.headerHash)).toBe(false);
    expectStored(root, blobs);
  });

  it.each([
    { stop: "after syncing pending/", at: { afterSync: true }, signed: false },
    { stop: "after the commit", at: { movesBeforeStop: 0 }, signed: true },
    {
      stop: "after one of three moves",
      at: { movesBeforeStop: 1 },
      signed: true,
    },
  ])(
    "a stop $stop, a restart and the same hold end with the block held, every file stored and one signature",
    async ({ at, signed }) => {
      const root = await blobRoot();
      const stopping = new StoppingBlobStore(root, at);
      const blobs = [testBlob(), testBlob(), testBlob()];
      await writePending(stopping, blobs);
      const block = testBlock(blobs);
      const signer = countingSigner();

      await expect(
        openHeldBlocks(url, stopping).hold(block, signer.proof),
      ).rejects.toBeInstanceOf(Stop);
      expect(signer.calls).toBe(signed ? 1 : 0);
      expect(await rowsFor(observer, block.headerHash)).toEqual(
        signed ? { blocks: 1, blobs: 3 } : { blocks: 0, blobs: 0 },
      );
      const store = new DaBlobStore(root);
      const restarted = openHeldBlocks(url, store);
      const before = await restarted.lookup(block.headerHash);
      expect(before !== undefined).toBe(signed);
      await restarted.recoverPending();
      if (!signed) {
        // The restart deleted the unnamed files; the member receives them again.
        expect(await store.listPending()).toEqual([]);
        await writePending(store, blobs);
      }
      const result = await restarted.hold(block, signer.proof);

      expect(result.kind).toBe(signed ? "already_held" : "held");
      expect(signer.calls).toBe(1);
      if (before !== undefined) {
        expect(signatureOf(result).equals(before.signature!)).toBe(true);
      }
      await expectHeldAs(restarted, block, signatureOf(result));
      expectStored(root, blobs);
    },
  );
});

describe("one signature per header hash", () => {
  /** A block for the same header hash as `block`, over other blobs. */
  const rival = (block: BlockToHold, blobs: readonly TestBlob[]) => ({
    ...testBlock(blobs),
    headerHash: block.headerHash,
  });

  const heldBlock = async () => {
    const m = await member();
    const blobs = [testBlob(), testBlob()];
    await writePending(m.store, blobs);
    const block = testBlock(blobs);
    const signature = signatureOf(
      await m.blocks.hold(block, countingSigner().proof),
    );
    return { ...m, block, signature };
  };

  it("refuses another commitment for a held header hash, signing and changing nothing", async () => {
    const { root, store, blocks, block, signature } = await heldBlock();
    const otherBlobs = [testBlob(), testBlob(), testBlob()];
    await writePending(store, otherBlobs);
    const signer = countingSigner();

    await expect(
      blocks.hold(rival(block, otherBlobs), signer.proof),
    ).resolves.toEqual({ kind: "other_commitment" });

    expect(signer.calls).toBe(0);
    await expectHeldAs(blocks, block, signature);
    expect(await rowsFor(observer, block.headerHash)).toEqual({
      blocks: 1,
      blobs: 2,
    });
    for (const blob of otherBlobs) {
      expect(existsSync(pendingPath(root, blob.id))).toBe(true);
    }
  });

  it("returns the stored signature for the same commitment without signing again, before and after a restart", async () => {
    const { root, blocks, block, signature } = await heldBlock();
    const signer = countingSigner();

    const again = await blocks.hold(block, signer.proof);
    expect(again.kind).toBe("already_held");
    expect(signatureOf(again).equals(signature)).toBe(true);

    const restarted = openHeldBlocks(url, new DaBlobStore(root));
    await restarted.recoverPending();
    const afterRestart = await restarted.hold(block, signer.proof);
    expect(afterRestart.kind).toBe("already_held");
    expect(signatureOf(afterRestart).equals(signature)).toBe(true);
    await expect(
      restarted.hold({ ...block, commitment: randomBytes(40) }, signer.proof),
    ).resolves.toEqual({ kind: "other_commitment" });

    expect(signer.calls).toBe(0);
    await expectHeldAs(restarted, block, signature);
  });

  it("re-signs an unlanded held block when retried with a new blockTimeMs, but refuses after landing", async () => {
    const { blocks, block, signature } = await heldBlock();
    const retrySigner = countingSigner(undefined, 2_500n);

    const resigned = await blocks.resign(
      {
        headerHash: block.headerHash,
        commitment: block.commitment,
        blockSlot: block.blockSlot + 2n,
        blockTimeMs: 2_500n,
      },
      retrySigner.proof.sign,
    );
    expect(resigned.kind).toBe("held");
    expect(retrySigner.calls).toBe(1);
    const updatedSig = signatureOf(resigned);
    expect(updatedSig.equals(signature)).toBe(false);
    const afterResign = await blocks.lookup(block.headerHash);
    expect(afterResign?.signedBlockTimeMs).toBe(2_500n);
    expect(afterResign?.signature?.equals(updatedSig)).toBe(true);

    // Same blockTimeMs returns the cached signature without re-signing.
    const sameAgain = await blocks.resign(
      {
        headerHash: block.headerHash,
        commitment: block.commitment,
        blockSlot: block.blockSlot + 2n,
        blockTimeMs: 2_500n,
      },
      retrySigner.proof.sign,
    );
    expect(sameAgain.kind).toBe("already_held");
    expect(signatureOf(sameAgain).equals(updatedSig)).toBe(true);
    expect(retrySigner.calls).toBe(1);

    // Once landed, re-signing is refused even for a new blockTimeMs.
    await observer.query(
      "UPDATE committee_blocks SET landed = true WHERE header_hash = $1",
      [block.headerHash],
    );
    const afterLanding = await blocks.resign(
      {
        headerHash: block.headerHash,
        commitment: block.commitment,
        blockSlot: block.blockSlot + 5n,
        blockTimeMs: 5_500n,
      },
      retrySigner.proof.sign,
    );
    expect(afterLanding.kind).toBe("already_held");
    expect(signatureOf(afterLanding).equals(updatedSig)).toBe(true);
    expect(retrySigner.calls).toBe(1);
  });

  it("lets only one of two concurrent holds of a header hash sign, and writes one row", async () => {
    const { store, blocks } = await member();
    const firstBlobs = [testBlob(), testBlob()];
    const secondBlobs = [testBlob()];
    await writePending(store, [...firstBlobs, ...secondBlobs]);
    const first = testBlock(firstBlobs);
    const second = rival(first, secondBlobs);

    let firstSigning!: () => void;
    const firstIsSigning = new Promise<void>((resolve) => {
      firstSigning = resolve;
    });
    let releaseFirst!: () => void;
    const firstReleased = new Promise<void>((resolve) => {
      releaseFirst = resolve;
    });
    let firstCalls = 0;
    const firstProof: HoldProof = {
      kind: "sign",
      blockTimeMs: 0n,
      sign: async () => {
        firstCalls += 1;
        firstSigning();
        await firstReleased;
        return randomBytes(64);
      },
    };
    const secondSigner = countingSigner();

    const firstHold = blocks.hold(first, firstProof);
    await firstIsSigning;
    const secondHold = blocks.hold(second, secondSigner.proof);
    let secondEnded = false;
    const markEnded = () => {
      secondEnded = true;
    };
    void secondHold.then(markEnded, markEnded);
    // The second hold either waits on a lock the first holds, or (were the
    // holds not exclusive) signs or ends on its own.
    let waiting = 0;
    while (waiting === 0 && !secondEnded && secondSigner.calls === 0) {
      waiting = (
        await observer.query<{ n: number }>(
          `SELECT count(*)::int AS n FROM pg_stat_activity
            WHERE datname = current_database() AND wait_event_type = 'Lock'`,
        )
      ).rows[0].n;
    }
    expect(secondSigner.calls).toBe(0);
    expect(secondEnded).toBe(false);
    releaseFirst();

    const held = await firstHold;
    expect(held.kind).toBe("held");
    await expect(secondHold).resolves.toEqual({ kind: "other_commitment" });
    expect(firstCalls).toBe(1);
    expect(secondSigner.calls).toBe(0);
    expect(await rowsFor(observer, first.headerHash)).toEqual({
      blocks: 1,
      blobs: 2,
    });
    await expectHeldAs(blocks, first, signatureOf(held));
  });
});

describe("the prune boundary", () => {
  it("refuses to sign a header whose block_slot is the boundary and writes nothing; one slot later is held", async () => {
    const { root, store, blocks } = await member();
    const blobs = [testBlob()];
    await writePending(store, blobs);
    const signer = countingSigner();
    const atBoundary = testBlock(blobs, PRUNE_BOUNDARY);

    await expect(blocks.hold(atBoundary, signer.proof)).resolves.toEqual({
      kind: "cannot_land",
    });
    expect(signer.calls).toBe(0);
    expect(await rowsFor(observer, atBoundary.headerHash)).toEqual({
      blocks: 0,
      blobs: 0,
    });
    expect(existsSync(pendingPath(root, blobs[0].id))).toBe(true);

    const after = testBlock(blobs, PRUNE_BOUNDARY + 1n);
    expect((await blocks.hold(after, signer.proof)).kind).toBe("held");
    expect(signer.calls).toBe(1);
    expectStored(root, blobs);
  });
});

describe("backfill", () => {
  it("holds a landed block below the boundary, with no signature and landed set", async () => {
    const { root, store, blocks } = await member();
    const blobs = [testBlob(), testBlob()];
    await writePending(store, blobs);
    const block = testBlock(blobs, PRUNE_BOUNDARY - 10n);

    await expect(blocks.hold(block, BACKFILL)).resolves.toEqual({
      kind: "held",
      signature: null,
    });
    await expectHeldAs(blocks, block, null);
    expect(await landed(block.headerHash)).toBe(true);
    expectStored(root, blobs);
  });

  it("never signs a block it holds by backfill", async () => {
    const { store, blocks } = await member();
    const blobs = [testBlob()];
    await writePending(store, blobs);
    const block = testBlock(blobs);
    await blocks.hold(block, BACKFILL);
    const signer = countingSigner();

    await expect(blocks.hold(block, signer.proof)).resolves.toEqual({
      kind: "already_held",
      signature: null,
    });
    expect(signer.calls).toBe(0);
    await expectHeldAs(blocks, block, null);
  });

  it("leaves a signed block as it is when backfill verifies the same commitment, and refuses another", async () => {
    const { store, blocks } = await member();
    const blobs = [testBlob()];
    await writePending(store, blobs);
    const block = testBlock(blobs);
    const signature = signatureOf(
      await blocks.hold(block, countingSigner().proof),
    );

    const verified = await blocks.hold(block, BACKFILL);
    expect(verified.kind).toBe("already_held");
    expect(signatureOf(verified).equals(signature)).toBe(true);
    await expect(
      blocks.hold({ ...block, commitment: randomBytes(40) }, BACKFILL),
    ).resolves.toEqual({ kind: "other_commitment" });

    await expectHeldAs(blocks, block, signature);
    expect(await landed(block.headerHash)).toBe(false);
  });
});
