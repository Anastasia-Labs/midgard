import {
  DA_L1_READ_PAGE_ROWS,
  DA_WANTED_HEADERS_MAX,
} from "@al-ft/midgard-core/da-blob";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import { LandingComparison } from "../../src/l1/landing.js";
import {
  AT_TIP,
  type LandingHeader,
  landingHeader,
  nodeOutput,
  openLandingChain,
} from "./landing-chain.js";
import { queueOutput, rootDatum, SIM_K } from "./queue-sim-traffic.js";

const ROOT = SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME;
const GENESIS = "00".repeat(28);

const wanted = (landing: LandingComparison): string[] =>
  landing
    .oldestWanted(DA_WANTED_HEADERS_MAX)
    .map((entry) => entry.headerHash)
    .sort();

const hashes = (...headers: readonly LandingHeader[]): string[] =>
  headers.map((header) => header.headerHash).sort();

describe("the queue derivation", () => {
  it("writes a commit's node row with the header's da_commitment, and none on the root, which is not compared", async () => {
    const member = await openLandingChain();
    const header = landingHeader(1);
    const init = await member.forwardTxs([
      {
        inputs: [member.chain.outsideInput()],
        outputs: [queueOutput(ROOT, rootDatum(GENESIS, 0, null))],
        nonce: member.chain.nonce(),
      },
    ]);
    await member.forwardTxs([
      {
        inputs: [{ txHash: init.txHashes[0]!, index: 0 }],
        outputs: [
          queueOutput(ROOT, rootDatum(GENESIS, 0, header.headerHash)),
          nodeOutput(header),
        ],
        nonce: member.chain.nonce(),
      },
    ]);
    const rows = await member
      .store()
      .transaction("read", (tx) =>
        tx.query(
          "SELECT kind, header_hash, da_commitment FROM committee_queue_outputs WHERE spent_slot IS NULL ORDER BY output_index",
        ),
      );
    expect(rows).toEqual([
      { kind: "root", header_hash: GENESIS, da_commitment: null },
      {
        kind: "node",
        header_hash: header.headerHash,
        da_commitment: header.daCommitment,
      },
    ]);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 1 });
    expect(wanted(landing)).toEqual(hashes(header));
  });
});

describe("the landing comparison", () => {
  it("wants a header with no block or with a block of another commitment, and not one held as it landed", async () => {
    const member = await openLandingChain();
    const missing = landingHeader(1);
    const held = landingHeader(2);
    const other = landingHeader(3);
    await member.forward([
      nodeOutput(missing),
      nodeOutput(held),
      nodeOutput(other),
    ]);
    await member.hold(held);
    await member.hold(other, landingHeader(3, "another payload").commitment);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 3 });
    expect(wanted(landing)).toEqual(hashes(missing, other));
  });

  it("compares the whole queue once after a restart", async () => {
    const member = await openLandingChain();
    const missing = landingHeader(1);
    const held = landingHeader(2);
    const later = landingHeader(3);
    await member.forward([nodeOutput(missing), nodeOutput(held)]);
    await member.forward([nodeOutput(later)]);
    await member.hold(held);
    const before = new LandingComparison(member.reads);
    expect(await before.step(AT_TIP)).toEqual({ kind: "compared", rows: 3 });
    const restarted = new LandingComparison(member.reads);
    expect(await restarted.step(AT_TIP)).toEqual({ kind: "compared", rows: 3 });
    expect(wanted(restarted)).toEqual(hashes(missing, later));
    expect(await restarted.step(AT_TIP)).toEqual({ kind: "compared", rows: 0 });
  });

  it("reads only the rows created since the last step", async () => {
    const member = await openLandingChain();
    const [a, b, c, d] = [1, 2, 3, 4].map((nonce) => landingHeader(nonce));
    const first = await member.forwardTxs([
      {
        inputs: [member.chain.outsideInput()],
        outputs: [nodeOutput(a!), nodeOutput(b!), nodeOutput(c!)],
        nonce: member.chain.nonce(),
      },
    ]);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 3 });

    const reads = member.counts.transactions;
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 0 });
    expect(member.counts.transactions).toBe(reads + 1);

    // The next commit relinks `c` and adds `d`: two rows, `c`'s old row spent.
    await member.forward(
      [nodeOutput(c!, d!.headerHash), nodeOutput(d!)],
      [{ txHash: first.txHashes[0]!, index: 2 }],
    );
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 2 });
    expect(wanted(landing)).toEqual(hashes(a!, b!, c!, d!));
    await member.forward([]);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 0 });
  });

  it("steps back after a rollback and finds a header that lands again below its position", async () => {
    const member = await openLandingChain();
    const first = landingHeader(1);
    const second = landingHeader(2);
    await member.forward([nodeOutput(first)]);
    const position = await member.forward([nodeOutput(second)]);
    await member.hold(first);
    await member.hold(second);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 2 });
    expect(wanted(landing)).toEqual([]);

    await member.rollBack(2);
    const relanded = landingHeader(1, "another payload");
    expect(await member.forward([nodeOutput(relanded)])).toBeLessThan(position);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 1 });
    expect(wanted(landing)).toEqual(hashes(relanded));
  });

  it("stops while the wanted list is full and goes on once it has room", async () => {
    const member = await openLandingChain();
    const many = Array.from({ length: DA_WANTED_HEADERS_MAX }, (_, index) =>
      landingHeader(index + 1),
    );
    await member.forward(many.map((header) => nodeOutput(header)));
    const last = landingHeader(DA_WANTED_HEADERS_MAX + 1);
    await member.forward([nodeOutput(last)]);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({
      kind: "list_full",
      rows: DA_WANTED_HEADERS_MAX + 1,
    });
    expect(landing.listFull).toBe(true);
    expect(landing.wantedCount).toBe(DA_WANTED_HEADERS_MAX);
    expect(wanted(landing)).not.toContain(last.headerHash);

    const reads = { ...member.counts };
    expect(await landing.step(AT_TIP)).toEqual({ kind: "list_full", rows: 0 });
    expect(member.counts).toEqual(reads);

    const [oldest] = landing.oldestWanted(1);
    landing.removeWanted(oldest!.headerHash);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 1 });
    expect(wanted(landing)).toContain(last.headerHash);
    expect(wanted(landing)).not.toContain(oldest!.headerHash);
  }, 120_000);

  it("compares every row of a slot that a page boundary splits", async () => {
    const member = await openLandingChain();
    const shared = landingHeader(1);
    await member.forward(
      Array.from({ length: DA_L1_READ_PAGE_ROWS - 1 }, () =>
        nodeOutput(shared),
      ),
    );
    // One fits the rest of the first page; the other is on the second.
    const first = landingHeader(2);
    const second = landingHeader(3);
    await member.forward([nodeOutput(first), nodeOutput(second)]);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step(AT_TIP)).toEqual({
      kind: "compared",
      rows: DA_L1_READ_PAGE_ROWS + 1,
    });
    expect(wanted(landing)).toEqual(hashes(shared, first, second));
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 0 });
  }, 120_000);

  it("reads nothing while the follower is behind the tip or rebuilding, and starts from zero after a rebuild", async () => {
    const member = await openLandingChain();
    const missing = landingHeader(1);
    const held = landingHeader(2);
    await member.forward([nodeOutput(missing), nodeOutput(held)]);
    await member.hold(held);
    const landing = new LandingComparison(member.reads);
    expect(await landing.step({ atTip: false, replaying: false })).toEqual({
      kind: "waiting",
      reason: "behind_tip",
    });
    expect(await landing.step({ atTip: true, replaying: true })).toEqual({
      kind: "waiting",
      reason: "rebuilding",
    });
    expect(member.counts).toEqual({ transactions: 0, rewinds: 0 });
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 2 });
    // Backfill took it off the list.
    landing.removeWanted(missing.headerHash);

    await member.rebuild();
    const reads = { ...member.counts };
    expect(await landing.step({ atTip: true, replaying: true })).toEqual({
      kind: "waiting",
      reason: "rebuilding",
    });
    expect(member.counts).toEqual(reads);
    expect(await landing.step(AT_TIP)).toEqual({ kind: "compared", rows: 2 });
    expect(wanted(landing)).toEqual(hashes(missing));
  });

  it("tells backfill whether a header still has a node row, whether one is unspent, its commitment and whether it is final", async () => {
    const member = await openLandingChain();
    const confirmed = landingHeader(1);
    const live = landingHeader(2);
    const removed = landingHeader(3);
    const created = await member.forwardTxs([
      {
        inputs: [member.chain.outsideInput()],
        outputs: [
          queueOutput(ROOT, rootDatum(confirmed.headerHash, 0, null)),
          nodeOutput(live),
          nodeOutput(removed),
        ],
        nonce: member.chain.nonce(),
      },
    ]);
    await member.forward([], [{ txHash: created.txHashes[0]!, index: 2 }]);
    const landing = new LandingComparison(member.reads);
    const unspent = (final: boolean) => ({
      kind: "unspent",
      createdSlot: created.slot,
      daCommitment: Buffer.from(live.daCommitment, "hex"),
      final,
    });
    expect(await landing.queueRow(live.headerHash)).toEqual(unspent(false));
    expect(await landing.queueRow(removed.headerHash)).toEqual({
      kind: "spent",
    });
    // The root carries the confirmed header, which has left the queue.
    expect(await landing.queueRow(confirmed.headerHash)).toEqual({
      kind: "none",
    });
    expect(await landing.queueRow(landingHeader(4).headerHash)).toEqual({
      kind: "none",
    });

    // Final once the follower has pruned through the row's slot.
    for (let block = 0; block <= SIM_K; block += 1) {
      await member.forward([]);
    }
    const { prunedThroughSlot } = await member.prune();
    expect(prunedThroughSlot).toBeGreaterThanOrEqual(created.slot);
    expect(await landing.queueRow(live.headerHash)).toEqual(unspent(true));
  });
});
