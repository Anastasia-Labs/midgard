import { Option } from "effect";
import { afterEach, beforeEach, expect, it, vi } from "vitest";

import { foreignDaFetchMemo } from "../src/da/foreign-retained-da.js";
import { payloadOf } from "../src/landed-blocks/replay-foreign.payload.js";
import { db } from "./helpers/forced-orders-node-store.js";
import {
  attested,
  AVAILABILITY,
} from "./landed-blocks-replay-foreign.availability.js";
import {
  forcedAndL2Block,
  inNode,
  retain,
  retained,
} from "./landed-blocks-replay-foreign.fixture.js";
import { serveDa } from "./landed-blocks-replay-foreign.transport.js";
import { resetApplicationTables } from "./utils.js";

beforeEach(async () => {
  await db(resetApplicationTables);
});
afterEach(() => {
  vi.restoreAllMocks();
});

it("retains a fetched block with forced and L2 events whose body carries no validation traces", async () => {
  const block = await forcedAndL2Block();
  const { header, headerHash } = block;
  expect(header.forcedTransactionCount).toBe(1n);
  expect(header.l2TransactionCount).toBe(1n);
  serveDa(() => block);
  const { acquired } = await inNode(
    payloadOf(
      foreignDaFetchMemo(),
      new Map(),
      headerHash,
      header,
      header.endTime,
      { ...(await attested(block)), authority: () => AVAILABILITY },
    ),
  );
  if (acquired === undefined) throw new Error("the payload was not fetched");
  await retain(acquired);
  const kept = await retained(block);
  if (Option.isNone(kept)) throw new Error("the payload was not retained");
  expect(kept.value).toEqual(block.bytes);
});
