import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import { openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import { eventKeyOfId } from "@al-ft/midgard-l1-follower/events";
import {
  followedUnitsSchemaSql,
  WATCHER_UNIT_HISTORY_TABLE,
} from "@al-ft/midgard-replica/l1-follower";
import {
  buildTestBlock,
  queuedFrom,
  type TestBlockAction,
  testOrderId,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { expect, it } from "vitest";

import { createFollowerL1EventsReader } from "../src/projection/l1-events.js";
import { startMgNodeRuntime } from "../src/runtime.js";
import {
  BOB_ADDR,
  BOB_ADDR_BYTES,
  commitTxHashOf,
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";

const FORCED_ORDER_POLICY_ID = "f0".repeat(28);
const tag = (byte: string) => byte.repeat(32);
const inputNotFound = (input_index: bigint): SDK.RejectionReason => ({
  InputNotFound: { source_kind: 0n, input_index },
});

it("serves a forced transaction as any other once a block applies it, and its rejection until then", async () => {
  const [coinA, coinB] = [tag("a1"), tag("a2")];
  const b1 = await buildTestBlock({
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    preLedger: new Map(),
    endTime: 10_000n,
    actions: [coinA, coinB].map((txHashHex) => ({
      kind: "deposit",
      outRef: makeOutRef(txHashHex),
      txHashHex,
      outputIndex: 0,
    })),
  });
  const spendB = { kind: "tx", spend: [makeOutRef(coinB)] } as const;
  const inOneBlock = async (actions: readonly TestBlockAction[]) =>
    (
      await buildTestBlock({
        prevHeaderHash: b1.headerHash,
        preLedger: b1.postLedger,
        endTime: 20_000n,
        actions,
      })
    ).txIds;
  const [ordinary] = (await inOneBlock([spendB])) as [string];
  const chained = { kind: "tx", spend: [makeOutRef(ordinary)] } as const;
  const [, resubmitted] = (await inOneBlock([spendB, chained])) as [
    string,
    string,
  ];
  const toBob = {
    kind: "tx",
    spend: [makeOutRef(coinA)],
    recipientBytes: BOB_ADDR_BYTES,
  } as const;
  const tooEarly = {
    kind: "tx",
    spend: [makeOutRef(resubmitted)],
    recipientBytes: BOB_ADDR_BYTES,
  } as const;
  // One order moves the coin; the other carries the same transaction and finds
  // the coin gone. The last two need what the block's own transactions pay,
  // which run after every order; one of them is also submitted as usual.
  const b2 = await buildTestBlock({
    prevHeaderHash: b1.headerHash,
    preLedger: b1.postLedger,
    endTime: 20_000n,
    actions: [
      { ...toBob, forced: { orderTxHashHex: tag("01") } },
      {
        ...toBob,
        forced: { orderTxHashHex: tag("02"), rejection: inputNotFound(0n) },
      },
      {
        ...tooEarly,
        forced: { orderTxHashHex: tag("03"), rejection: inputNotFound(0n) },
      },
      {
        ...chained,
        forced: { orderTxHashHex: tag("05"), rejection: inputNotFound(0n) },
      },
      spendB,
      chained,
    ],
  });
  const [applied, , retried] = b2.txIds as [string, string, string];
  const b3 = await buildTestBlock({
    prevHeaderHash: b2.headerHash,
    preLedger: b2.postLedger,
    endTime: 30_000n,
    actions: [{ ...tooEarly, forced: { orderTxHashHex: tag("04") } }],
  });
  const b3Replacement = await buildTestBlock({
    prevHeaderHash: b2.headerHash,
    preLedger: b2.postLedger,
    endTime: 30_000n,
    actions: [{ kind: "tx", spend: [makeOutRef(resubmitted)] }],
  });

  const follower = openSqliteFactStore({
    path: ":memory:",
    securityParameter: 10,
    trackedSet: {
      addresses: new Set(),
      paymentCredentials: new Set(),
      policies: new Set(),
    },
    schemas: [{ namespace: "units", sql: followedUnitsSchemaSql("sqlite") }],
  });
  await follower.start();
  // The order's own transaction, then the one that later spends the order.
  for (const [txHash, slot] of [
    [tag("0f"), 700],
    [tag("0e"), 100],
  ] as const)
    await follower.transaction("write", (tx) =>
      tx.query(
        `INSERT INTO ${WATCHER_UNIT_HISTORY_TABLE} (unit, tx_hash, block_hash, block_height, from_slot) VALUES (?, ?, x'', 0, ?)`,
        [
          Buffer.concat([
            Buffer.from(FORCED_ORDER_POLICY_ID, "hex"),
            eventKeyOfId(Buffer.from(testOrderId(tag("01")), "hex")),
          ]),
          Buffer.from(txHash, "hex"),
          slot,
        ],
      ),
    );

  const chain = new MutableTestChainSource();
  for (const block of [b1, b2, b3, b3Replacement]) chain.addBlock(block);
  const land = (blocks: readonly (typeof b1)[], rollback = false) =>
    chain.setCanonical(
      {
        tipHeight: 100,
        tipSlot: 1_000,
        confirmed: {
          headerHash: SDK.GENESIS_HEADER_HASH,
          utxosRoot: EMPTY_LEDGER_ROOT,
          endTimeMs: 0n,
          isFinal: true,
        },
        queue: blocks.map((block, index) =>
          queuedFrom(
            block,
            index === blocks.length - 1 ? "landed" : "safe",
            900,
            90,
          ),
        ),
      },
      rollback,
    );
  land([b1, b2]);
  const directory = mkdtempSync(join(tmpdir(), "mg-node-forced-"));
  const runtime = await startMgNodeRuntime({
    dataDir: directory,
    source: chain.source(),
    archive: true,
    l1SlotConfig: chain.source().l1SlotConfig,
    l1Events: createFollowerL1EventsReader({
      store: follower,
      network: "Preprod",
      forcedOrderPolicyId: FORCED_ORDER_POLICY_ID,
      projection: { queryWithdrawalProjection: () => undefined },
    }),
    protocolInfo: {
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      network: "Preprod",
      minFeeA: 0n,
      minFeeB: 0n,
      maxSubmitTxCborBytes: 16_384,
      currentSlot: () => 1_000n,
    },
    http: { host: "127.0.0.1", port: 0 },
  });
  const get = async (path: string) => {
    const response = await fetch(
      `http://127.0.0.1:${runtime.httpAddress!.port}${path}`,
    );
    return (await response.json()) as Record<string, unknown>;
  };
  /** Every entry of a list, read one per page. */
  const walk = async (list: string, query: string) => {
    const entries: Record<string, unknown>[] = [];
    let cursor: unknown = null;
    do {
      const page = await get(
        `/${list}?limit=1&${query}${cursor === null ? "" : `&cursor=${String(cursor)}`}`,
      );
      entries.push(...(Object.values(page)[0] as Record<string, unknown>[]));
      cursor = page.nextCursor;
    } while (cursor !== null);
    return entries;
  };
  const statusOf = (txId: string, query = "") =>
    get(`/tx-status?tx_hash=${txId}${query}`);
  const inB2 = `header_hash=${b2.headerHash}`;
  try {
    expect((await runtime.sync()).status).toBe("synced");

    expect(await statusOf(applied)).toMatchObject({
      status: "committed",
      headerHash: b2.headerHash,
    });
    const { tx } = await get(`/tx?tx_hash=${applied}`);
    expect(
      computeMidgardNativeTxId(
        decodeMidgardNativeTxFullFromCanonicalCbor(
          Buffer.from(tx as string, "hex"),
        ),
      ).toString("hex"),
    ).toBe(applied);
    const rejected = {
      txId: retried,
      status: "rejected",
      reasonCode: "InputNotFound",
      reasonDetail: "source_kind=0, input_index=0",
      headerHash: b2.headerHash,
      headLevel: "landed",
    };
    expect(await statusOf(retried)).toMatchObject(rejected);
    // The block that judged it is not at the level asked for.
    expect((await statusOf(retried, "&head=safe")).status).toBe("not_found");

    expect(
      (await walk("txs", inB2)).map(({ txId, forced }) => [txId, forced]),
    ).toEqual(
      [
        [applied, true],
        [ordinary, false],
        [resubmitted, false],
      ].sort(([left], [right]) => (left! < right! ? 1 : -1)),
    );
    expect(await walk("txs", `address=${BOB_ADDR}`)).toMatchObject([
      { txId: applied, forced: true },
    ]);
    expect(await get(`/block?${inB2}`)).toMatchObject({
      parentHash: b1.headerHash,
      cardanoTxHash: commitTxHashOf(b2.headerHash),
      utxosRoot: b2.header.utxosRoot,
      hashes: [ordinary, resubmitted].sort(),
      l2TransactionCount: 2,
      forcedTransactionCount: 4,
    });

    const judged = {
      reason: "InputNotFound",
      verdict: "rejected",
      cardanoTxHash: null,
      headerHash: b2.headerHash,
    };
    const ordersOfB2 = [
      { orderId: testOrderId(tag("05")), txId: resubmitted, ...judged },
      { orderId: testOrderId(tag("03")), txId: retried, ...judged },
      { orderId: testOrderId(tag("02")), txId: applied, ...judged },
      {
        orderId: testOrderId(tag("01")),
        txId: applied,
        verdict: "applied",
        reason: null,
        cardanoTxHash: tag("0e"),
        headerHash: b2.headerHash,
        blockTime: new Date(20_000).toISOString(),
      },
    ];
    land([b1, b2, b3]);
    expect((await runtime.sync()).status).toBe("synced");
    expect(await statusOf(retried)).toMatchObject({
      status: "committed",
      headerHash: b3.headerHash,
    });
    // Not `rejected`, though only the block that rejected it is safe.
    expect((await statusOf(retried, "&head=safe")).status).toBe("not_found");
    expect(await walk("forced-transactions", "")).toMatchObject([
      {
        orderId: testOrderId(tag("04")),
        verdict: "applied",
        headerHash: b3.headerHash,
        headLevel: "landed",
      },
      ...ordersOfB2,
    ]);
    expect(await walk("forced-transactions", inB2)).toMatchObject(ordersOfB2);

    land([b1, b2, b3Replacement], true);
    expect((await runtime.sync()).status).toBe("synced");
    expect(await statusOf(retried)).toMatchObject({
      ...rejected,
      headLevel: "safe",
    });
    expect(await walk("forced-transactions", "")).toMatchObject(ordersOfB2);
  } finally {
    await runtime.close();
    await follower.close();
    rmSync(directory, { recursive: true });
  }
});
