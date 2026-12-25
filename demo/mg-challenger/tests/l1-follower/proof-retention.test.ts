/**
 * Proof retention on the fork simulator with pruning on: a
 * removed header's L1 history is held past k while a proof objective over
 * it is open and pruned on schedule once released (or when never pinned),
 * and the copied inputs of its txs with it.
 */
import {
  WATCHER_TX_INPUTS_TABLE,
  WATCHER_UNIT_HISTORY_TABLE,
} from "@al-ft/midgard-replica/l1-follower";
import { afterEach, describe, expect, it } from "vitest";

import {
  K,
  okValue,
  reasonOf,
} from "../support/l1-follower-raw-reads-fixture.js";
import {
  closeRemovedHeaders,
  departedRows,
  FOLLOWED_UNIT,
  historyRows,
  nodeUnit,
  removedHeader,
  txRows,
} from "../support/proof-retention-removed-header.js";

afterEach(closeRemovedHeaders);

describe("proof retention: a removed header's history past k", () => {
  it("holds the pinned history, txs and departed row while the proof runs past K blocks", async () => {
    const r = await removedHeader({ pin: true });
    expect(await departedRows(r)).toBe(1);
    // The proof runs: the tip moves well past K, pruning runs on schedule.
    await r.passK(2 * K + 4);

    expect(await historyRows(r)).toBeGreaterThan(0);
    expect(await departedRows(r)).toBe(1);
    expect(await txRows(r, r.commitHash)).toBe(1);
    expect(await txRows(r, r.removalHash)).toBe(1);
    const reads = r.h.reads();
    const history = okValue(
      await reads.unitHistoryAtPoint(nodeUnit(r.header), r.h.tipPoint()),
    );
    expect(history.transactions.map(({ txHash }) => txHash)).toEqual([
      r.commitHash,
      r.removalHash,
    ]);
    for (const { txHash, inclusionPoint } of history.transactions)
      expect(
        okValue(await reads.rawTransaction(txHash, inclusionPoint)).txHash,
      ).toBe(txHash);
  });

  it("releases the pin once the objective completes, and the rows prune", async () => {
    const r = await removedHeader({ pin: true });
    await r.passK();
    expect(await historyRows(r)).toBeGreaterThan(0);
    expect(
      await r.count(WATCHER_TX_INPUTS_TABLE, "tx_hash", r.commitHash),
    ).toBeGreaterThan(0);

    await r.retention.release(r.target);
    expect(await r.retention.pinned()).toEqual([]);
    await r.passK(1);
    expect(await historyRows(r)).toBe(0);
    expect(await departedRows(r)).toBe(0);
    expect(await txRows(r, r.commitHash)).toBe(0);
    expect(
      reasonOf(
        await r.h
          .reads()
          .unitHistoryAtPoint(nodeUnit(r.header), r.h.tipPoint()),
      ),
    ).toBe("beyond_retention");
    // The copied inputs go with the tx they belong to.
    await r.passK(1);
    expect(
      await r.count(WATCHER_TX_INPUTS_TABLE, "tx_hash", r.commitHash),
    ).toBe(0);
  });

  it("prunes an unpinned removed header's history on schedule (negative control)", async () => {
    const r = await removedHeader({ pin: false });
    await r.passK();
    expect(await historyRows(r)).toBe(0);
    expect(await departedRows(r)).toBe(0);
    expect(await txRows(r, r.commitHash)).toBe(0);
    expect(
      reasonOf(
        await r.h
          .reads()
          .unitHistoryAtPoint(nodeUnit(r.header), r.h.tipPoint()),
      ),
    ).toBe("beyond_retention");
  });

  it("holds the followed units a capture names while the header is pinned, and releases them with it", async () => {
    const r = await removedHeader({
      pin: true,
      followUnit: true,
    });
    const held = await r.retention.holdUnits(r.header, [FOLLOWED_UNIT]);
    expect(held).toEqual({ kind: "held" });
    await r.passK();
    expect(
      await r.count(WATCHER_UNIT_HISTORY_TABLE, "unit", FOLLOWED_UNIT),
    ).toBe(2);
    const history = okValue(
      await r.h.reads().unitHistoryAtPoint(FOLLOWED_UNIT, r.h.tipPoint()),
    );
    expect(history.transactions.map(({ txHash }) => txHash)).toEqual(r.unitTxs);

    await r.retention.release(r.target);
    await r.passK(1);
    expect(
      await r.count(WATCHER_UNIT_HISTORY_TABLE, "unit", FOLLOWED_UNIT),
    ).toBe(0);
  });

  it("pins a removed header whose history is closed but not yet k deep", async () => {
    const r = await removedHeader({ pin: false });
    expect(await r.retention.pin(r.target)).toEqual({ kind: "pinned" });
    await r.passK();
    expect(await historyRows(r)).toBeGreaterThan(0);
    expect(await departedRows(r)).toBe(1);
  });

  it("pins a second category on a header another pin already holds past k", async () => {
    const r = await removedHeader({ pin: true });
    await r.passK();
    const second = { category: "otherCategory", headerHash: r.header };
    expect(await r.retention.pin(second)).toEqual({ kind: "pinned" });
    await r.retention.release(r.target);
    await r.passK(1);
    expect(await historyRows(r)).toBeGreaterThan(0);
  });
});
