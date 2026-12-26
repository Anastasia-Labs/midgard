import { maxDaBlockEntryBytes } from "@al-ft/midgard-core/da-payload-sizing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { Data, toUnit, type UTxO } from "@lucid-evolution/lucid";
import { Effect, Ref } from "effect";
import { afterEach, describe, expect, it, vi } from "vitest";

import { resolveMaxDaEnvelopeBytes } from "../src/da/da-backend.js";
import { shouldSkipIdleCommitPipelineBeforeSchedulerAlignment } from "../src/fibers/block-commitment.should-skip-for-detailed-scheduler-due-work.js";
import { NodeConfig } from "../src/services/config.make-config.js";
import { Globals } from "../src/services/globals.globals.js";
import { Lucid } from "../src/services/lucid.js";
import { modelSlotLucid } from "./helpers/driver-recompute.js";
import { modelSlotTime } from "./helpers/follower-view.js";
import { seedLandedStateQueue } from "./helpers/landed-state-queue.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";
import { provideDatabaseLayers, resetApplicationTables } from "./utils.js";

const POLICY = "aa".repeat(28);
const ADDRESS =
  "addr_test1wzylc3gg4h37gt69yx057gkn4egefs5t9rsycmryecpsenswtdp58";

const makeQueueUtxos = async (
  blockTimeMs: bigint,
  provenFraud: string | null = null,
): Promise<readonly UTxO[]> => {
  const header: SDK.Header = {
    prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: "11".repeat(32),
    withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 1n,
    depositCount: 0n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    validationTraceCount: 0n,
    startTime: blockTimeMs - 1_000n,
    endTime: blockTimeMs,
    blockSlot: blockTimeMs / 1_000n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: 0n,
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    operatorVkey: "22".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const rootDatum = SDK.encodeLinkedListNodeView({
    key: "Empty",
    next: { Key: { key: headerHash } },
    data: Data.castTo(
      {
        headerHash: SDK.GENESIS_HEADER_HASH,
        prevHeaderHash: SDK.GENESIS_HEADER_HASH,
        utxoRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        startTime: 0n,
        endTime: blockTimeMs - 1_000n,
        protocolVersion: 1n,
        eventBlocksCount: 0n,
        mmrRoot: "00".repeat(32),
      },
      SDK.ConfirmedState,
    ) as SDK.LinkedListNodeView["data"],
  });
  const nodeDatum = SDK.encodeLinkedListNodeView({
    key: { Key: { key: headerHash } },
    next: "Empty",
    data: Data.castTo(
      {
        header,
        block_time: blockTimeMs,
        da_commitment: "33".repeat(32),
        availability_challenge: null,
        proven_fraud: provenFraud,
      },
      SDK.StateQueueNode,
    ) as SDK.LinkedListNodeView["data"],
  });
  return [
    {
      txHash: "10".repeat(32),
      outputIndex: 0,
      address: ADDRESS,
      assets: {
        lovelace: 3_000_000n,
        [toUnit(POLICY, SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME)]: 1n,
      },
      datum: rootDatum,
    },
    {
      txHash: "20".repeat(32),
      outputIndex: 0,
      address: ADDRESS,
      assets: {
        lovelace: 3_000_000n,
        [toUnit(
          POLICY,
          `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${headerHash}`,
        )]: 1n,
      },
      datum: nodeDatum,
    },
  ];
};

describe("shouldSkipIdleCommitPipelineBeforeSchedulerAlignment (real Postgres)", () => {
  afterEach(() => {
    vi.restoreAllMocks();
  });

  it("enforces 15-min pacing, full-by-bytes bypass, 10-min L1 event clamp, and proven_fraud hold", async () => {
    const landedSlot = 1_700_000_000;
    const landedAt = modelSlotTime(landedSlot);
    // The commit TTL may be minutes after L1 inclusion. Pacing starts on landing.
    const tailBlockTimeMs = landedAt + 240_000;
    const config = makeTestNodeConfig({
      WAIT_BETWEEN_BLOCK_COMMITMENT: 900_000,
      COMMIT_MAX_L2_TX_COUNT: 6,
      MEMPOOL_RETRIEVE_PAGE_SIZE: 4,
    });
    const targetBytes = maxDaBlockEntryBytes(
      resolveMaxDaEnvelopeBytes(undefined, config),
    );
    const cleanUtxos = await makeQueueUtxos(BigInt(tailBlockTimeMs), null);
    const fraudUtxos = await makeQueueUtxos(
      BigInt(tailBlockTimeMs),
      "ff".repeat(32),
    );

    const runCase = async (options: {
      readonly nowMs: number;
      readonly mempoolBytes: number;
      readonly count?: number;
      readonly fit?: number;
      readonly withDeposit?: boolean;
      readonly fraud?: boolean;
      readonly waitingSinceMs?: number;
    }) => {
      vi.spyOn(Date, "now").mockReturnValue(options.nowMs);
      return Effect.runPromise(
        provideDatabaseLayers(
          Effect.gen(function* () {
            yield* resetApplicationTables;
            const sql = yield* SqlClient.SqlClient;
            yield* seedLandedStateQueue(
              { spendingScriptAddress: ADDRESS, policyId: POLICY },
              options.fraud ? fraudUtxos : cleanUtxos,
              landedSlot,
            );
            if (options.mempoolBytes > 0) {
              const rows = Array.from(
                { length: options.count ?? 1 },
                (_, i) => ({
                  tx_id: Buffer.alloc(32, i + 1),
                  tx: Buffer.alloc(options.mempoolBytes, 7),
                  time_stamp_tz: new Date(options.nowMs),
                }),
              );
              yield* sql`INSERT INTO mempool ${sql.insert(rows)}`;
            }
            if (options.withDeposit) {
              yield* sql`INSERT INTO deposits_utxos (
                event_id, event_info, inclusion_time, deposit_l1_tx_hash,
                ledger_tx_id, ledger_output, ledger_address, status
              ) VALUES (
                ${Buffer.alloc(32, 2)}, ${Buffer.from([1])},
                ${new Date(options.nowMs - 5_000)}, ${Buffer.alloc(32, 3)},
                ${Buffer.alloc(32, 4)}, ${Buffer.from([2])}, 'addr_test1test',
                'projected'
              )`;
            }
            const globals = yield* Globals;
            yield* Ref.set(globals.COMMIT_BLOCK_FIT, options.fit ?? 1);
            yield* Ref.set(
              globals.COMMIT_WAITING_SINCE_MS,
              options.waitingSinceMs ?? 0,
            );
            const skipped =
              yield* shouldSkipIdleCommitPipelineBeforeSchedulerAlignment;
            const waitingSinceMs = yield* Ref.get(
              globals.COMMIT_WAITING_SINCE_MS,
            );
            return { skipped, waitingSinceMs };
          }).pipe(
            Effect.ensuring(Effect.orDie(resetApplicationTables)),
            Effect.provide(Globals.Default),
            Effect.provideService(NodeConfig, config),
            Effect.provideService(Lucid, modelSlotLucid),
          ),
        ),
      );
    };

    // Three headers of four rows. The smaller retrieval page sets the
    // capacity, and the scheduling query sees beyond that first page.
    const load = { nowMs: landedAt + 1000, mempoolBytes: 64, fit: 3 };
    expect((await runCase({ ...load, count: 11 })).skipped).toBe(true);
    expect((await runCase({ ...load, count: 12 })).skipped).toBe(false);
    expect((await runCase({ ...load, fit: 2, count: 8 })).skipped).toBe(false);

    // Light mempool tx before 15 min -> pacing_wait.
    const light = { nowMs: landedAt + 300_000, mempoolBytes: 512 };
    expect((await runCase(light)).skipped).toBe(true);
    expect(
      (await runCase({ ...light, nowMs: landedAt + 900_000 })).skipped,
    ).toBe(false);

    // A full payload bypasses the time ceiling.
    expect(
      (
        await runCase({
          nowMs: landedAt + 1_000,
          mempoolBytes: targetBytes,
        })
      ).skipped,
    ).toBe(false);

    // A deposit shortens the ceiling to ten minutes.
    expect(
      (
        await runCase({
          nowMs: landedAt + 600_000,
          mempoolBytes: 0,
          withDeposit: true,
        })
      ).skipped,
    ).toBe(false);

    // Proven fraud holds even after the full interval.
    expect(
      (
        await runCase({
          nowMs: landedAt + 950_000,
          mempoolBytes: 512,
          fraud: true,
        })
      ).skipped,
    ).toBe(true);

    // Work that arrives long after the last block waits from its arrival.
    const late = { nowMs: landedAt + 50_000_000, mempoolBytes: 512 };
    expect((await runCase(late)).waitingSinceMs).toBe(late.nowMs);
    // It keeps waiting from there until a block lands, then from the landing.
    const arrivedMs = landedAt + 120_000;
    expect(
      (await runCase({ ...light, waitingSinceMs: arrivedMs })).waitingSinceMs,
    ).toBe(arrivedMs);
    expect(
      (await runCase({ ...light, waitingSinceMs: landedAt - 120_000 }))
        .waitingSinceMs,
    ).toBe(landedAt);
    // With nothing pending, nothing waits.
    expect(
      await runCase({
        ...light,
        mempoolBytes: 0,
        waitingSinceMs: arrivedMs,
      }),
    ).toEqual({ skipped: true, waitingSinceMs: 0 });
  });
});
