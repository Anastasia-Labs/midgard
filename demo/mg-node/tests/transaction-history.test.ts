import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  ALICE_ADDR_BYTES,
  buildTestBlock,
  queuedFrom,
  type TestBlockAction,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { expect, it } from "vitest";

import { startMgNodeRuntime } from "../src/runtime.js";
import {
  ALICE_ADDR,
  BOB_ADDR,
  BOB_ADDR_BYTES,
  BOB_KEY,
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";
import { makeOperatorSigner } from "./support/soft-feed-fixture.js";

type Entry = {
  readonly txId: string;
  readonly tx: string;
  readonly headerHash: string | null;
  readonly blockTime: string | null;
  readonly headLevel: string;
};

it("lists transactions newest first with their block, for everyone and for one address, across a rollback", async () => {
  const depositTx = "a1".repeat(32);
  const b1 = await buildTestBlock({
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    preLedger: new Map(),
    endTime: 10_000n,
    actions: [
      { kind: "deposit", outRef: makeOutRef(depositTx), txHashHex: depositTx },
    ],
  });
  // Bob is paid and pays it on within one block, so no ledger ever shows him.
  const toBob: TestBlockAction = {
    kind: "tx",
    spend: [makeOutRef(depositTx)],
    recipientBytes: BOB_ADDR_BYTES,
  };
  const build2 = (actions: readonly TestBlockAction[]) =>
    buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions,
    });
  const bobPaid = (await build2([toBob])).txIds[0]!;
  const b2 = await build2([
    toBob,
    {
      kind: "tx",
      spend: [makeOutRef(bobPaid)],
      recipientBytes: ALICE_ADDR_BYTES,
      signer: BOB_KEY,
    },
  ]);
  const bobPays = b2.txIds.find((txId) => txId !== bobPaid)!;
  const b3 = await buildTestBlock({
    prevHeaderHash: b2.headerHash,
    preLedger: b2.postLedger,
    endTime: 30_000n,
    actions: [{ kind: "tx", spend: [makeOutRef(bobPays)] }],
  });

  const chain = new MutableTestChainSource();
  for (const block of [b1, b2, b3]) chain.addBlock(block);
  const genesis = {
    headerHash: SDK.GENESIS_HEADER_HASH,
    utxosRoot: EMPTY_LEDGER_ROOT,
    endTimeMs: 0n,
    isFinal: true,
  };
  chain.setCanonical({
    tipHeight: 100,
    tipSlot: 1_000,
    confirmed: genesis,
    queue: [
      queuedFrom(b1, "safe", 900, 90),
      queuedFrom(b2, "landed", 950, 95),
      queuedFrom(b3, "landed", 990, 99),
    ],
  });
  const directory = mkdtempSync(join(tmpdir(), "mg-node-history-"));
  const runtime = await startMgNodeRuntime({
    dataDir: directory,
    source: chain.source(),
    archive: true,
    l1SlotConfig: chain.source().l1SlotConfig,
    protocolInfo: {
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      network: "Preprod",
      protocolFees: async () => ({ minFeeA: 0n, minFeeB: 0n }),
      maxSubmitTxCborBytes: 16_384,
    },
    http: { host: "127.0.0.1", port: 0 },
  });
  try {
    expect((await runtime.sync()).status).toBe("synced");
    const get = (path: string) =>
      fetch(`http://127.0.0.1:${runtime.httpAddress!.port}${path}`);
    /** Every entry, read one per page. */
    const walk = async (query = ""): Promise<Entry[]> => {
      const entries: Entry[] = [];
      let cursor: string | null = null;
      do {
        const response = await get(
          `/txs?limit=1${query}${cursor === null ? "" : `&cursor=${cursor}`}`,
        );
        expect(response.status).toBe(200);
        const page = (await response.json()) as {
          txs: Entry[];
          nextCursor: string | null;
        };
        expect(page.txs.length).toBeLessThanOrEqual(1);
        entries.push(...page.txs);
        cursor = page.nextCursor;
      } while (cursor !== null);
      return entries;
    };
    const places = (entries: readonly Entry[]) =>
      entries.map(({ txId, headerHash }) => [txId, headerHash]);
    const byId = (left: string, right: string) => (left < right ? 1 : -1);
    const inB2 = [bobPaid, bobPays].sort(byId).map((id) => [id, b2.headerHash]);

    const landed = await walk();
    expect(places(landed)).toEqual([[b3.txIds[0], b3.headerHash], ...inB2]);
    expect(landed[0]).toMatchObject({
      blockTime: new Date(Number(b3.header.endTime)).toISOString(),
      headLevel: "landed",
    });
    expect(places(await walk(`&address=${ALICE_ADDR}`))).toEqual(
      places(landed),
    );
    expect(places(await walk(`&address=${BOB_ADDR}`))).toEqual(inB2);

    // What the operator accepted since the last block leads the list.
    const operator = makeOperatorSigner();
    const softIds = ["01", "ff", "02"].map((byte) => byte.repeat(32));
    const applied = runtime.softOverlay!.applyVerifiedBatch(
      {
        ok: true,
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        signerKeyHash: operator.operatorKeyHash,
        batch: {
          hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
          parentHeaderHash: Buffer.from(b3.headerHash, "hex"),
          seq: 1n,
          publishedAtMs: BigInt(Date.now()),
          txs: softIds.map((id, index) => ({
            txId: Buffer.from(id, "hex"),
            txCbor: Buffer.from([index]),
            spentOutRefs: [makeOutRef("ee".repeat(32), index)],
            // Bob is paid by the first and the last of them.
            producedOutputs:
              index === 1
                ? []
                : [
                    {
                      outRef: makeOutRef(id),
                      outputCbor: encodeMidgardTxOutput({
                        address: BOB_ADDR_BYTES,
                        value: { lovelace: 1_000_000n, assets: new Map() },
                      }),
                    },
                  ],
          })),
        },
      } as unknown as Parameters<
        NonNullable<typeof runtime.softOverlay>["applyVerifiedBatch"]
      >[0],
      {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        landedTipHeaderHash: b3.headerHash,
        activeOperatorKey: operator.operatorKeyHash,
      },
    );
    expect(applied.accepted).toBe(true);
    const all = await walk();
    expect(places(all)).toEqual([
      ...[...softIds].reverse().map((id) => [id, null]),
      ...places(landed),
    ]);
    expect(all[0]).toMatchObject({ blockTime: null, headLevel: "soft" });
    expect(places(await walk(`&address=${BOB_ADDR}`))).toEqual([
      [softIds[2], null],
      [softIds[0], null],
      ...inB2,
    ]);

    // One block says what the list of blocks says of it.
    const { blocks } = (await (await get("/blocks?limit=2")).json()) as {
      blocks: Record<string, unknown>[];
    };
    const block = (await (
      await get(`/block?header_hash=${b2.headerHash}`)
    ).json()) as Record<string, unknown>;
    expect(block).toEqual({
      ...blocks[1],
      hashes: [bobPaid, bobPays].sort(),
      nextCursor: null,
    });
    expect(block).toMatchObject({ l2TransactionCount: 2, depositCount: 0 });
    expect((await get(`/block?header_hash=${"ab".repeat(28)}`)).status).toBe(
      404,
    );

    chain.setCanonical(
      {
        tipHeight: 105,
        tipSlot: 1_050,
        confirmed: genesis,
        queue: [queuedFrom(b1, "safe", 900, 90)],
      },
      true,
    );
    expect((await runtime.sync()).status).toBe("synced");
    expect(await walk(`&address=${BOB_ADDR}`)).toEqual([]);
    expect(
      (await walk()).filter(({ headerHash }) => headerHash !== null),
    ).toEqual([]);
  } finally {
    await runtime.close();
    rmSync(directory, { recursive: true });
  }
});
