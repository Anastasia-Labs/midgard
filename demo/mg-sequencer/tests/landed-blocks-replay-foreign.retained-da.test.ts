/**
 * A foreign block's fetched DA payload is retained under the empty
 * validation-trace pair its header pins, whatever validation traces its body
 * carries: no reader decodes them.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import { Option } from "effect";
import { afterEach, beforeEach, expect, it, vi } from "vitest";

import { foreignDaFetchMemo } from "../src/da/foreign-retained-da.js";
import { DaPayloadsDB } from "../src/database/index.js";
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
  const withTraces = await forcedAndL2Block();
  const block = {
    ...withTraces,
    block_body: { ...withTraces.block_body, validation_traces: [] },
  };
  const { header, header_hash: headerHash } = block.block_body;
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
  expect(kept.value[DaPayloadsDB.Columns.VALIDATION_TRACES_ROOT]).toBe(
    SDK.EMPTY_MERKLE_TREE_ROOT,
  );
  expect(kept.value[DaPayloadsDB.Columns.VALIDATION_TRACE_COUNT]).toBe(0n);
});
