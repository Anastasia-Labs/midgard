/**
 * The production foreign replayer judges a block's transactions at its block
 * time (its state-queue node's `block_time`), whose slot the header carries,
 * not at its end: a block committed after its end imports at its block time,
 * and at its end its header's slot disagrees. It judges them by the fee
 * schedule the header commits, which L1 leaves to the block's operator.
 */
import type { FactStore } from "@al-ft/midgard-l1-follower";
import { afterEach, beforeEach, expect, it } from "vitest";

import { db } from "./helpers/forced-orders-node-store.js";
import { rebind } from "./helpers/foreign-block.js";
import {
  clock,
  emptyBlock,
  followChain,
  inNode,
  inputFor,
  replayerFor,
  retain,
  retainedRow,
} from "./landed-blocks-replay-foreign.fixture.js";
import { resetApplicationTables } from "./utils.js";

const opened: FactStore[] = [];

beforeEach(async () => {
  clock.offsetMs = 0;
  await db(resetApplicationTables);
});
afterEach(async () => {
  await Promise.all(opened.splice(0).map((store) => store.close()));
});

it("judges a block committed after its end at its block time's slot", async () => {
  const { store } = await followChain();
  opened.push(store);
  const empty = await emptyBlock();
  // A catch-up block: it covers (1, 2] and was committed at 5,999 ms, whose
  // slot (5) its header carries.
  const block = await rebind({
    ...empty.block,
    header: { ...empty.header, blockSlot: 5n },
  });
  await retain(await retainedRow(block));
  const replayAt = async (blockTime: bigint) =>
    inNode(
      replayerFor(store)({ ...(await inputFor(store, block)), blockTime }),
    );
  expect(await replayAt(5_999n)).toMatchObject({ kind: "replayed" });
  // Judged at its end's slot (0) instead, the header's slot disagrees.
  expect(await replayAt(block.header.endTime)).toMatchObject({
    kind: "invalid",
    detail: expect.stringContaining("validation context differs"),
  });
});

it("replays a block whose fee schedule is not this node's own", async () => {
  const { store } = await followChain();
  opened.push(store);
  const empty = await emptyBlock();
  const block = await rebind({
    ...empty.block,
    header: { ...empty.header, minFeeA: 44n, minFeeB: 155_381n },
  });
  await retain(await retainedRow(block));
  const { endTime } = block.header;
  expect(
    await inNode(
      replayerFor(store)({
        ...(await inputFor(store, block)),
        blockTime: endTime,
      }),
    ),
  ).toMatchObject({ kind: "replayed" });
});
