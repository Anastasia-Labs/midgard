import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import { openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import {
  eventKeyOfId,
  type EventKind,
  eventOwner,
  EVENTS_TABLE,
  eventSchema,
} from "@al-ft/midgard-l1-follower/events";
import { queuedFrom } from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { signedWithdrawal } from "@al-ft/midgard-sdk/test-support/signed-withdrawal";
import { CML, Data } from "@lucid-evolution/lucid";
import { afterEach, beforeEach, expect, it } from "vitest";

import { createFollowerL1EventsReader } from "../src/projection/l1-events.js";
import { type MgNodeRuntime, startMgNodeRuntime } from "../src/runtime.js";
import {
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";
import {
  buildEventBlock,
  sampleDepositInfoCbor,
} from "./withdrawal-status-and-proofs.helpers.js";

type Move = {
  readonly eventId: string;
  readonly status: string;
} & Readonly<Record<string, unknown>>;

let directory: string;
let events: ReturnType<typeof openSqliteFactStore>;
let runtime: MgNodeRuntime;
let chain: MutableTestChainSource;

const eventIdOf = (txHash: string) =>
  Data.to({ transactionId: txHash, outputIndex: 0n }, SDK.OutputReference);

/** What the follower writes when L1 admits an event. */
const admit = (
  kind: EventKind,
  txHash: string,
  inclusionTimeMs: number,
  infoCbor: string,
  lovelace = 0n,
) => {
  const eventId = Buffer.from(eventIdOf(txHash), "hex");
  return events.transaction("write", (tx) =>
    tx.query(
      `INSERT INTO ${EVENTS_TABLE} (kind, event_key, event_id, inclusion_time, facts_cbor, payload_cbor, original_assets_cbor, admission_tx_hash, admission_output_index, admission_tx_index, admitted_block_hash, admitted_height, admitted_slot, owner) VALUES (?, ?, ?, ?, x'', ?, ?, ?, 0, 0, x'', 0, 0, ?)`,
      [
        kind,
        eventKeyOfId(eventId),
        eventId,
        inclusionTimeMs,
        Buffer.from(`d8799fd8799f00${infoCbor}ffff`, "hex"),
        Buffer.from(
          Data.to(new Map([["", new Map([["", lovelace]])]]), SDK.Value),
          "hex",
        ),
        Buffer.from(txHash, "hex"),
        eventOwner(kind, infoCbor),
      ],
    ),
  );
};

const list = async (
  kind: EventKind,
  address: string,
  query = "",
): Promise<{ moves: Move[]; nextCursor: string | null }> => {
  const response = await fetch(
    `http://127.0.0.1:${runtime.httpAddress!.port}/${kind}s?address=${address}${query}`,
  );
  expect(response.status).toBe(200);
  const body = (await response.json()) as Record<string, unknown>;
  return {
    moves: body[`${kind}s`] as Move[],
    nextCursor: body.nextCursor as string | null,
  };
};

const statuses = ({ moves }: { readonly moves: readonly Move[] }) =>
  moves.map(({ eventId, status }) => [eventId, status]);

beforeEach(async () => {
  await ledgerEd25519SignatureReady();
  events = openSqliteFactStore({
    path: ":memory:",
    securityParameter: 10,
    trackedSet: {
      addresses: new Set(),
      paymentCredentials: new Set(),
      policies: new Set(),
    },
    schemas: [eventSchema("sqlite")],
  });
  await events.start();
  chain = new MutableTestChainSource();
  directory = mkdtempSync(join(tmpdir(), "mg-node-moves-"));
  runtime = await startMgNodeRuntime({
    dataDir: directory,
    source: chain.source(),
    l1SlotConfig: chain.source().l1SlotConfig,
    l1Events: createFollowerL1EventsReader({
      store: events,
      network: "Preprod",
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
});

afterEach(async () => {
  await runtime.close();
  await events.close();
  rmSync(directory, { recursive: true });
});

const PAID_TAG = 0x51;
const PAID = CML.EnterpriseAddress.new(
  0,
  CML.Credential.new_pub_key(
    CML.Ed25519KeyHash.from_hex(PAID_TAG.toString(16).repeat(28)),
  ),
)
  .to_address()
  .to_bech32();

const GENESIS = {
  headerHash: SDK.GENESIS_HEADER_HASH,
  utxosRoot: EMPTY_LEDGER_ROOT,
  endTimeMs: 0n,
  isFinal: true,
};

it("lists an address's deposits from L1 to the block that credits them", async () => {
  const [credited, waiting, unreadable, someoneElses] = [
    "b1",
    "b2",
    "b3",
    "b4",
  ].map((byte) => byte.repeat(32)) as [string, string, string, string];
  const info = sampleDepositInfoCbor(PAID_TAG);
  await admit("deposit", credited, 9_000, info, 5_000_000n);
  await admit("deposit", waiting, 25_000, info, 7_000_000n);
  await admit("deposit", someoneElses, 26_000, sampleDepositInfoCbor(0x52));
  // Names the address, but its datum is one no deposit can carry.
  await admit(
    "deposit",
    unreadable,
    24_000,
    info.replace(/d87a80ff$/u, "05ff"),
    1_000_000n,
  );

  expect(statuses(await list("deposit", PAID))).toEqual([
    [eventIdOf(waiting), "awaiting"],
    [eventIdOf(unreadable), "awaiting"],
    [eventIdOf(credited), "awaiting"],
  ]);

  const block = await buildEventBlock({
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    preLedger: new Map(),
    endTime: 10_000n,
    actions: [
      {
        kind: "deposit",
        txHashHex: credited,
        outputIndex: 0,
        outRef: makeOutRef(credited),
        infoCbor: info,
      },
    ],
  });
  chain.addBlock(block);
  chain.setCanonical({
    tipHeight: 100,
    tipSlot: 1_000,
    confirmed: GENESIS,
    queue: [queuedFrom(block, "safe", 900, 90)],
  });
  expect((await runtime.sync()).status).toBe("synced");

  const pages: Move[] = [];
  let cursor: string | null = null;
  do {
    const page = await list(
      "deposit",
      PAID,
      `&limit=1${cursor === null ? "" : `&cursor=${cursor}`}`,
    );
    expect(page.moves).toHaveLength(1);
    pages.push(...page.moves);
    cursor = page.nextCursor;
  } while (cursor !== null);
  expect(pages).toMatchObject([
    {
      eventId: eventIdOf(waiting),
      status: "awaiting",
      inclusionTime: new Date(25_000).toISOString(),
      cardanoTxHash: waiting,
      headerHash: null,
      headLevel: null,
      assets: { lovelace: "7000000" },
    },
    { eventId: eventIdOf(unreadable), assets: null },
    {
      eventId: eventIdOf(credited),
      status: "projected",
      cardanoTxHash: credited,
      headerHash: block.headerHash,
      blockTime: new Date(10_000).toISOString(),
      headLevel: "safe",
    },
  ]);
});

it("lists the withdrawals an address signed until they are paid, and none it did not", async () => {
  const own = signedWithdrawal({ txId: "a1".repeat(32) });
  const orderTx = "c1".repeat(32);
  await admit("withdrawal", orderTx, 9_000, own.order.eventInfoCbor);
  // The same order with its signature zeroed still names the address.
  const { body, signature, validity } = Data.from(
    own.order.eventInfoCbor,
    SDK.WithdrawalInfo,
  );
  const unsigned = Data.to(
    { body, signature: [signature[0], "00".repeat(64)], validity },
    SDK.WithdrawalInfo,
  );
  await admit("withdrawal", "c2".repeat(32), 9_500, unsigned);

  const move = async () => {
    const { moves } = await list("withdrawal", own.holderAddress);
    expect(moves).toHaveLength(1);
    return moves[0]!;
  };
  expect(await move()).toMatchObject({
    eventId: eventIdOf(orderTx),
    status: "awaiting",
    validity: null,
    headerHash: null,
    assets: { lovelace: "7000000" },
    l2OutRef: `${"a1".repeat(32)}#0`,
    l1Address: own.holderAddress,
  });

  const block = await buildEventBlock({
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    preLedger: new Map(),
    endTime: 10_000n,
    actions: [
      {
        kind: "withdrawal",
        txHashHex: orderTx,
        outputIndex: 0,
        infoCbor: own.order.eventInfoCbor,
      },
      {
        kind: "withdrawal",
        txHashHex: "c2".repeat(32),
        outputIndex: 0,
        infoCbor: unsigned,
      },
    ],
  });
  chain.addBlock(block);
  chain.setCanonical({
    tipHeight: 100,
    tipSlot: 1_000,
    confirmed: GENESIS,
    queue: [queuedFrom(block, "safe", 900, 90)],
  });
  expect((await runtime.sync()).status).toBe("synced");
  expect(await move()).toMatchObject({
    status: "projected",
    validity: "WithdrawalIsValid",
    headerHash: block.headerHash,
  });

  // Merged and paid; the follower drops what L1 finished long ago.
  await events.transaction("write", (tx) =>
    tx.query(`DELETE FROM ${EVENTS_TABLE}`, []),
  );
  chain.setCanonical({
    tipHeight: 200,
    tipSlot: 2_000,
    confirmed: {
      headerHash: block.headerHash,
      utxosRoot: block.header.utxosRoot,
      endTimeMs: block.header.endTime,
      isFinal: true,
    },
    queue: [],
  });
  expect((await runtime.sync()).status).toBe("synced");
  expect(await move()).toMatchObject({
    eventId: eventIdOf(orderTx),
    status: "settled",
    cardanoTxHash: null,
    headLevel: "final",
  });
});
