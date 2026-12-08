import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";

import { MidgardNodeProvider } from "@al-ft/lucid-midgard";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createEagerLandedTipDriver,
  openReplicaLedgerStore,
} from "@al-ft/midgard-replica";
import { queuedFrom } from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import type {
  L1EventsReader,
  WithdrawalLookupResult,
} from "../src/projection/l1-events.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { startMgNodeRuntime } from "../src/runtime.js";
import {
  BOB_ADDR_BYTES,
  HUB_ORACLE_POLICY_ID,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";
import {
  buildEventBlock,
  sampleDepositInfoCbor,
  sampleWithdrawalInfoCbor,
  verifyCountedMembershipProof,
} from "./withdrawal-status-and-proofs.helpers.js";

describe("mg-node GET /withdrawal-status, GET /deposit-status MPF proofs, and time-based event retention", () => {
  it("serves verifiable counted-MPF proofs for withdrawals and deposits across lifecycle states and rejects tampered proofs", async () => {
    const dep1Tx = "10".repeat(32);
    const dep2Tx = "11".repeat(32);
    const wd1Tx = "20".repeat(32);
    const wd2Tx = "21".repeat(32);
    const wdAwaitingTx = "22".repeat(32);
    const dep1Ref = makeOutRef(dep1Tx, 0);
    const dep2Ref = makeOutRef(dep2Tx, 0);
    const dep1Info = sampleDepositInfoCbor(0xaa);
    const dep2Info = sampleDepositInfoCbor(0xbb);
    const wd1Info = sampleWithdrawalInfoCbor(dep1Tx, "WithdrawalIsValid");
    const wd2Info = sampleWithdrawalInfoCbor(
      dep2Tx,
      "IncorrectWithdrawalSignature",
    );

    const b1 = await buildEventBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "deposit",
          txHashHex: dep1Tx,
          outputIndex: 0,
          outRef: dep1Ref,
          infoCbor: dep1Info,
        },
        {
          kind: "deposit",
          txHashHex: dep2Tx,
          outputIndex: 0,
          outRef: dep2Ref,
          infoCbor: dep2Info,
          addressBytes: BOB_ADDR_BYTES,
        },
      ],
    });
    const b2 = await buildEventBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 20_000n,
      actions: [
        {
          kind: "withdrawal",
          txHashHex: wd1Tx,
          outputIndex: 0,
          infoCbor: wd1Info,
          spendOutRef: dep1Ref,
        },
        {
          kind: "withdrawal",
          txHashHex: wd2Tx,
          outputIndex: 0,
          infoCbor: wd2Info,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    chain.addBlock(b1);
    chain.addBlock(b2);
    chain.setCanonical({
      tipHeight: 100,
      tipSlot: 1_000,
      confirmed: {
        headerHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: EMPTY_LEDGER_ROOT,
        endTimeMs: 0n,
        isFinal: true,
      },
      queue: [queuedFrom(b1, "safe", 900, 90), queuedFrom(b2, "safe", 950, 95)],
    });

    const wd1EventId = b2.withdrawalEventIds[0]!;
    const wd2EventId = b2.withdrawalEventIds[1]!;
    const wdAwaitingEventId = Data.to(
      { transactionId: wdAwaitingTx, outputIndex: 0n },
      SDK.OutputReference,
    );
    const dep1EventId = b1.depositEventIds[0]!;
    let wd1Retired: "settled" | "refunded" | null = null;
    let wd2Retired: "settled" | "refunded" | null = null;

    const l1Events: L1EventsReader = {
      pendingWithdrawalOutRefs: async () => new Set(),
      bridgedPolicies: async () => ({}),
      lookupDeposit: async () => ({
        kind: "not_found",
        message: "Deposit not found",
      }),
      lookupWithdrawal: async (query): Promise<WithdrawalLookupResult> => {
        const idHex = query.eventId?.toString("hex");
        const txHex = query.cardanoTxHash?.toString("hex");
        if (idHex === wd1EventId || txHex === wd1Tx) {
          return {
            kind: "found",
            withdrawal: {
              eventIdHex: wd1EventId,
              inclusionTimeMs: 15_000,
              cardanoTxHashHex: wd1Tx,
              retiredReason: wd1Retired,
            },
          };
        }
        if (idHex === wd2EventId || txHex === wd2Tx) {
          return {
            kind: "found",
            withdrawal: {
              eventIdHex: wd2EventId,
              inclusionTimeMs: 16_000,
              cardanoTxHashHex: wd2Tx,
              retiredReason: wd2Retired,
            },
          };
        }
        if (idHex === wdAwaitingEventId || txHex === wdAwaitingTx) {
          return {
            kind: "found",
            withdrawal: {
              eventIdHex: wdAwaitingEventId,
              inclusionTimeMs: 25_000,
              cardanoTxHashHex: wdAwaitingTx,
              retiredReason: null,
            },
          };
        }
        return { kind: "not_found", message: "Withdrawal not found" };
      },
    };

    const dir = mkdtempSync(join(tmpdir(), "mg-node-wd-status-"));
    const runtime = await startMgNodeRuntime({
      dataDir: join(dir, "node"),
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      l1Events,
      protocolInfo: {
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        network: "Preprod",
        minFeeA: 0n,
        minFeeB: 0n,
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
        currentSlot: () => 1_000n,
      },
      http: { host: "127.0.0.1", port: 0 },
    });

    try {
      expect((await runtime.sync()).status).toBe("synced");
      const baseUrl = `http://${runtime.httpAddress!.host}:${runtime.httpAddress!.port}`;
      const provider = await MidgardNodeProvider.create({ endpoint: baseUrl });

      // 1. Projected valid withdrawal -> verified counted-MPF proof opening header.withdrawalsRoot
      const wd1Status = await provider.getWithdrawalStatus(wd1EventId);
      expect(wd1Status).toBeDefined();
      expect(wd1Status!.status).toBe("projected");
      expect(wd1Status!.headerHash).toBe(b2.headerHash);
      expect(wd1Status!.withdrawalsRoot).toBe(b2.header.withdrawalsRoot);
      expect(wd1Status!.validity).toBe("WithdrawalIsValid");
      expect(wd1Status!.membership).not.toBeNull();
      expect(wd1Status!.membership!.count).toBe(2n);
      expect(
        await verifyCountedMembershipProof({
          domain: "WithdrawalsRootDomain",
          expectedRootHex: b2.header.withdrawalsRoot,
          eventIdHex: wd1EventId,
          infoCborHex: wd1Info,
          ...wd1Status!.membership!,
        }),
      ).toBe(true);

      // Tampering with the value must fail local verification!
      expect(
        await verifyCountedMembershipProof({
          domain: "WithdrawalsRootDomain",
          expectedRootHex: b2.header.withdrawalsRoot,
          eventIdHex: wd1EventId,
          infoCborHex: wd2Info,
          ...wd1Status!.membership!,
        }),
      ).toBe(false);

      // 2. Projected invalid withdrawal reports exact validity tag & proof
      const wd2Status = await provider.getWithdrawalStatus(wd2EventId);
      expect(wd2Status!.status).toBe("projected");
      expect(wd2Status!.validity).toBe("IncorrectWithdrawalSignature");
      expect(
        await verifyCountedMembershipProof({
          domain: "WithdrawalsRootDomain",
          expectedRootHex: b2.header.withdrawalsRoot,
          eventIdHex: wd2EventId,
          infoCborHex: wd2Info,
          ...wd2Status!.membership!,
        }),
      ).toBe(true);

      // 3. Awaiting (on L1 follower, not yet in any L2 block)
      const awaitingStatus =
        await provider.getWithdrawalStatus(wdAwaitingEventId);
      expect(awaitingStatus).toMatchObject({
        eventId: wdAwaitingEventId,
        status: "awaiting",
        headerHash: null,
        withdrawalsRoot: null,
        membership: null,
      });

      // 4. Settled & Refunded lifecycle transitions
      wd1Retired = "settled";
      wd2Retired = "refunded";
      expect((await provider.getWithdrawalStatus(wd1EventId))!.status).toBe(
        "settled",
      );
      expect((await provider.getWithdrawalStatus(wd2EventId))!.status).toBe(
        "refunded",
      );

      // 5. Unknown withdrawal -> undefined (HTTP 404)
      const missingId = Data.to(
        { transactionId: "ff".repeat(32), outputIndex: 0n },
        SDK.OutputReference,
      );
      expect(await provider.getWithdrawalStatus(missingId)).toBeUndefined();

      // 6. Deposit status works even when L1 follower returns not_found, returning verified MPF proof!
      const dep1Status = await provider.getDepositStatus(dep1EventId);
      expect(dep1Status).toBeDefined();
      expect(dep1Status!.status).toBe("projected");
      expect(dep1Status!.projectedHeaderHash).toBe(b1.headerHash);
      expect(dep1Status!.depositsRoot).toBe(b1.header.depositsRoot);
      expect(dep1Status!.membership).not.toBeNull();
      expect(
        await verifyCountedMembershipProof({
          domain: "DepositsRootDomain",
          expectedRootHex: b1.header.depositsRoot,
          eventIdHex: dep1EventId,
          infoCborHex: dep1Info,
          ...dep1Status!.membership!,
        }),
      ).toBe(true);
    } finally {
      await runtime.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it("retains block_deposits and block_withdrawals for >= 2 * blockMaturityMs past txRetentionBlocks, supports archive mode, and rolls back cleanly", async () => {
    const depTx = "31".repeat(32);
    const wdTx = "32".repeat(32);
    const wdAltTx = "33".repeat(32);
    const depRef = makeOutRef(depTx, 0);
    const depInfo = sampleDepositInfoCbor(0x11);
    const wdInfo = sampleWithdrawalInfoCbor(depTx, "WithdrawalIsValid");
    const wdAltInfo = sampleWithdrawalInfoCbor(
      depTx,
      "IncorrectWithdrawalSignature",
    );

    const b1 = await buildEventBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 10_000n,
      actions: [
        {
          kind: "withdrawal",
          txHashHex: wdTx,
          outputIndex: 0,
          infoCbor: wdInfo,
        },
        {
          kind: "deposit",
          txHashHex: depTx,
          outputIndex: 0,
          outRef: depRef,
          infoCbor: depInfo,
        },
      ],
    });
    const b2 = await buildEventBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 25_000n,
      actions: [],
    });
    const b3 = await buildEventBlock({
      prevHeaderHash: b2.headerHash,
      preLedger: b2.postLedger,
      endTime: 35_000n,
      actions: [],
    });
    const b2Alt = await buildEventBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 22_000n,
      actions: [
        {
          kind: "withdrawal",
          txHashHex: wdAltTx,
          outputIndex: 0,
          infoCbor: wdAltInfo,
        },
      ],
    });

    const chain = new MutableTestChainSource();
    for (const b of [b1, b2, b3, b2Alt]) chain.addBlock(b);
    const dir = mkdtempSync(join(tmpdir(), "mg-node-wd-ret-"));

    const genesis = {
      headerHash: SDK.GENESIS_HEADER_HASH,
      utxosRoot: EMPTY_LEDGER_ROOT,
      endTimeMs: 0n,
      isFinal: true,
    };

    const ledger = openReplicaLedgerStore({ path: join(dir, "ledger.sqlite") });
    // txRetentionBlocks=1, retainedDaPayloadBlocks=1, blockMaturityMs=10_000 => event window = 20_000ms
    const projection = new MgNodeProjectionStore({
      path: join(dir, "projection.sqlite"),
      txRetentionBlocks: 1,
      retainedDaPayloadBlocks: 1,
      blockMaturityMs: 10_000,
    });
    const archiveLedger = openReplicaLedgerStore({
      path: join(dir, "archive-ledger.sqlite"),
    });
    const archiveProjection = new MgNodeProjectionStore({
      path: join(dir, "archive-projection.sqlite"),
      txRetentionBlocks: 1,
      retainedDaPayloadBlocks: 1,
      blockMaturityMs: 10_000,
      archive: true,
    });
    const driver = createEagerLandedTipDriver({
      store: ledger.store,
      source: chain.source(),
      handlers: projection.handlers(),
    });
    const archiveDriver = createEagerLandedTipDriver({
      store: archiveLedger.store,
      source: chain.source(),
      handlers: archiveProjection.handlers(),
    });

    try {
      // At b2 (endTime=25_000): b1 (10_000) is only 15_000ms old (< 2*10_000), so BOTH deposit & withdrawal MUST remain even though txRetentionBlocks=1!
      chain.setCanonical({
        tipHeight: 100,
        tipSlot: 1_000,
        confirmed: genesis,
        queue: [
          queuedFrom(b1, "safe", 900, 90),
          queuedFrom(b2, "landed", 950, 95),
        ],
      });
      expect((await driver.sync()).status).toBe("synced");
      expect((await archiveDriver.sync()).status).toBe("synced");

      const depIdBuf = Buffer.from(b1.depositEventIds[0]!, "hex");
      const wdIdBuf = Buffer.from(b1.withdrawalEventIds[0]!, "hex");
      expect(projection.queryDepositProjection(depIdBuf)).toBeDefined();
      expect(projection.queryWithdrawalProjection(wdIdBuf)).toBeDefined();

      // Reorg to [b1, b2Alt] -> b2Alt's withdrawal appears; reorg back to [b1, b2, b3] -> b2Alt's withdrawal is rolled back AND b1 (age 25_000ms > 20_000ms) is pruned on non-archive but kept on archive!
      chain.setCanonical(
        {
          tipHeight: 105,
          tipSlot: 1_050,
          confirmed: genesis,
          queue: [
            queuedFrom(b1, "safe", 900, 90),
            queuedFrom(b2Alt, "landed", 960, 96),
          ],
        },
        true,
      );
      expect((await driver.sync()).status).toBe("synced");
      const wdAltIdBuf = Buffer.from(b2Alt.withdrawalEventIds[0]!, "hex");
      expect(projection.queryWithdrawalProjection(wdAltIdBuf)).toBeDefined();

      chain.setCanonical(
        {
          tipHeight: 110,
          tipSlot: 1_100,
          confirmed: genesis,
          queue: [
            queuedFrom(b1, "safe", 900, 90),
            queuedFrom(b2, "safe", 950, 95),
            queuedFrom(b3, "landed", 990, 99),
          ],
        },
        true,
      );
      expect((await driver.sync()).status).toBe("synced");
      expect((await archiveDriver.sync()).status).toBe("synced");

      // Rolled-back fork's withdrawal is gone
      expect(projection.queryWithdrawalProjection(wdAltIdBuf)).toBeUndefined();
      // b1 (endTime 10_000 < 35_000 - 20_000 = 15_000) pruned on non-archive node
      expect(projection.queryDepositProjection(depIdBuf)).toBeUndefined();
      expect(projection.queryWithdrawalProjection(wdIdBuf)).toBeUndefined();
      // Archive node keeps b1 forever
      expect(archiveProjection.queryDepositProjection(depIdBuf)).toBeDefined();
      expect(
        archiveProjection.queryWithdrawalProjection(wdIdBuf),
      ).toBeDefined();
    } finally {
      projection.close();
      archiveProjection.close();
      await ledger.close();
      await archiveLedger.close();
      rmSync(dir, { recursive: true, force: true });
    }
  });

  it("upgrades an existing v1 projection SQLite DB cleanly without failing on missing end_time_ms", () => {
    const dir = mkdtempSync(join(tmpdir(), "mg-node-v1-upgrade-"));
    const dbPath = join(dir, "projection.sqlite");
    try {
      const legacy = new DatabaseSync(dbPath);
      legacy.exec(`
        CREATE TABLE landed_blocks (
          header_hash BLOB PRIMARY KEY,
          parent_hash BLOB NOT NULL,
          utxos_root BLOB NOT NULL,
          start_time_ms INTEGER NOT NULL,
          end_time_ms INTEGER NOT NULL,
          block_time_ms INTEGER NOT NULL,
          l2_transaction_count INTEGER NOT NULL,
          deposit_count INTEGER NOT NULL,
          withdrawal_count INTEGER NOT NULL,
          forced_transaction_count INTEGER NOT NULL,
          total_event_count INTEGER NOT NULL,
          head_level TEXT NOT NULL,
          head_rank INTEGER NOT NULL,
          seq INTEGER NOT NULL
        );
        CREATE TABLE block_deposits (
          event_id BLOB PRIMARY KEY,
          header_hash BLOB NOT NULL,
          seq INTEGER NOT NULL
        );
      `);
      legacy.close();
      const upgraded = new MgNodeProjectionStore({ path: dbPath });
      expect(
        upgraded.queryDepositProjection(Buffer.alloc(32, 1)),
      ).toBeUndefined();
      upgraded.close();
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });
});
