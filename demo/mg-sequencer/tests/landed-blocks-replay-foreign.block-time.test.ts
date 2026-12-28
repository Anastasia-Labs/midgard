/** Catch-up replay uses the authenticated queue time. */
import type { FactStore } from "@al-ft/midgard-l1-follower";
import { afterEach, beforeEach, expect, it } from "vitest";

import { db } from "./helpers/forced-orders-node-store.js";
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
  const block = await emptyBlock();
  await retain(await retainedRow(block));
  const replayAt = async (blockTime: bigint) =>
    inNode(
      replayerFor(store)({ ...(await inputFor(store, block)), blockTime }),
    );
  expect(await replayAt(5_999n)).toMatchObject({ kind: "replayed" });
});
