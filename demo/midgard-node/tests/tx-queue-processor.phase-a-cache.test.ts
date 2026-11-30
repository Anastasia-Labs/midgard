import {
  ledgerEd25519SignatureReady,
  MIDGARD_CONSENSUS_PROFILE,
} from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  makeNativeTx,
  makeQueued,
  outRefFromByte,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { serializePhaseACandidate } from "@al-ft/midgard-validation/wire";
import { Effect } from "effect";
import { beforeAll, describe, expect, it } from "vitest";

import { checkSubmittedTransactionWithCandidate } from "../src/commands/http/transaction-admission.js";
import { runPhaseAForBatch } from "../src/fibers/tx-queue-processor.run-phase-afor-batch.js";
import {
  type PhaseACache,
  phaseACacheRulesKey,
  putPhaseACache,
} from "../src/services/globals.globals.js";
import type { ValidationPoolService } from "../src/services/index.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

beforeAll(() => ledgerEd25519SignatureReady());

const config = makeTestNodeConfig({
  NETWORK: "Preprod",
  MIN_FEE_A: 0n,
  MIN_FEE_B: 0n,
  VALIDATION_PHASE_A_CONCURRENCY: 1,
  VALIDATION_WORKER_INLINE_THRESHOLD: 1,
  VALIDATION_WORKER_CHUNK_SIZE: 64,
});

const rules = {
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  slotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  consensusProfile: MIDGARD_CONSENSUS_PROFILE,
};

const rulesKey = phaseACacheRulesKey(rules);

const makeChecked = (seedByte: number) => {
  const tx = makeNativeTx({ spendInputs: [outRefFromByte(seedByte)] });
  const result = checkSubmittedTransactionWithCandidate(
    tx.txCbor,
    1_000_000,
    rules,
    Date.now(),
  );
  if (!result.check.ok || result.phaseACandidate === undefined) {
    throw new Error("expected valid Phase A candidate");
  }
  return {
    tx,
    txIdHex: result.check.normalized.txIdHex,
    wireCandidate: serializePhaseACandidate(result.phaseACandidate),
  };
};

describe("PHASE_A_CACHE in runPhaseAForBatch", () => {
  it("consumes one-shot hits, patches arrivalSeq/createdAt, and preserves batch order with misses", async () => {
    const first = makeChecked(0x21);
    const second = makeChecked(0x22);
    const third = makeChecked(0x23);

    const cache: PhaseACache = new Map();
    putPhaseACache(cache, first.txIdHex, {
      rulesKey,
      wireCandidate: first.wireCandidate,
    });
    putPhaseACache(cache, third.txIdHex, {
      rulesKey,
      wireCandidate: third.wireCandidate,
    });

    const dispatchedCounts: number[] = [];
    const pool = {
      poolSize: 1,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
      runPhaseAChunk: (txs) => {
        dispatchedCounts.push(txs.length);
        return runPhaseAForBatch(txs, config, {
          poolSize: 0,
          consensusProfile: MIDGARD_CONSENSUS_PROFILE,
        } as ValidationPoolService);
      },
    } as ValidationPoolService;

    const created1 = new Date("2026-01-01T00:00:01.000Z");
    const created2 = new Date("2026-01-01T00:00:02.000Z");
    const created3 = new Date("2026-01-01T00:00:03.000Z");
    const queued = [
      {
        ...makeQueued(first.tx.txId, first.tx.txCbor, 10n),
        createdAt: created1,
      },
      {
        ...makeQueued(second.tx.txId, second.tx.txCbor, 20n),
        createdAt: created2,
      },
      {
        ...makeQueued(third.tx.txId, third.tx.txCbor, 30n),
        createdAt: created3,
      },
    ];

    const result = await Effect.runPromise(
      runPhaseAForBatch(queued, config, pool, cache),
    );
    expect(dispatchedCounts).toEqual([1]);
    expect(cache.size).toBe(0);
    expect(result.rejected).toHaveLength(0);
    expect(
      result.accepted.map((c) => [
        c.ledgerTx.txId.toString("hex"),
        c.submission.arrivalSeq,
        c.submission.createdAt.getTime(),
      ]),
    ).toEqual([
      [first.txIdHex, 10n, created1.getTime()],
      [second.txIdHex, 20n, created2.getTime()],
      [third.txIdHex, 30n, created3.getTime()],
    ]);
  });

  it("falls back to Phase A on txCbor byte mismatch or rulesKey mismatch", async () => {
    const first = makeChecked(0x31);
    const other = makeChecked(0x32);

    const cache: PhaseACache = new Map();
    putPhaseACache(cache, first.txIdHex, {
      rulesKey,
      wireCandidate: other.wireCandidate,
    });

    const pool = {
      poolSize: 0,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
    } as ValidationPoolService;

    const queued = [makeQueued(first.tx.txId, first.tx.txCbor, 7n)];
    const result = await Effect.runPromise(
      runPhaseAForBatch(queued, config, pool, cache),
    );
    expect(result.accepted).toHaveLength(1);
    expect(result.accepted[0]!.ledgerTx.txId.toString("hex")).toBe(
      first.txIdHex,
    );
    expect(result.accepted[0]!.submission.txCbor.equals(first.tx.txCbor)).toBe(
      true,
    );

    const staleRulesCache: PhaseACache = new Map();
    putPhaseACache(staleRulesCache, first.txIdHex, {
      rulesKey: phaseACacheRulesKey({ ...rules, minFeeB: 999_999n }),
      wireCandidate: first.wireCandidate,
    });
    let poolCalls = 0;
    const trackingPool = {
      poolSize: 1,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
      runPhaseAChunk: (txs) => {
        poolCalls += 1;
        return runPhaseAForBatch(txs, config, pool);
      },
    } as ValidationPoolService;
    const staleResult = await Effect.runPromise(
      runPhaseAForBatch(queued, config, trackingPool, staleRulesCache),
    );
    expect(poolCalls).toBe(1);
    expect(staleResult.accepted).toHaveLength(1);
  });

  it("bypasses PHASE_A_CACHE for forced transactions", async () => {
    const entry = makeChecked(0x41);
    const cache: PhaseACache = new Map();
    putPhaseACache(cache, entry.txIdHex, {
      rulesKey,
      wireCandidate: entry.wireCandidate,
    });

    let poolCalls = 0;
    const pool = {
      poolSize: 1,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
      runPhaseAChunk: (txs) => {
        poolCalls += 1;
        return runPhaseAForBatch(txs, config, {
          poolSize: 0,
          consensusProfile: MIDGARD_CONSENSUS_PROFILE,
        } as ValidationPoolService);
      },
    } as ValidationPoolService;

    const forcedQueued = [
      {
        ...makeQueued(entry.tx.txId, entry.tx.txCbor, 99n),
        sourceKind: "forced" as const,
      },
    ];
    const result = await Effect.runPromise(
      runPhaseAForBatch(forcedQueued, config, pool, cache),
    );
    expect(poolCalls).toBe(1);
    expect(cache.has(entry.txIdHex)).toBe(true);
    expect(result.accepted.length + result.rejected.length).toBe(1);
  });

  it("evicts oldest entries in FIFO order when exceeding maxEntries", () => {
    const a = makeChecked(0x51);
    const b = makeChecked(0x52);
    const c = makeChecked(0x53);
    const cache: PhaseACache = new Map();
    putPhaseACache(
      cache,
      a.txIdHex,
      { rulesKey, wireCandidate: a.wireCandidate },
      2,
    );
    putPhaseACache(
      cache,
      b.txIdHex,
      { rulesKey, wireCandidate: b.wireCandidate },
      2,
    );
    putPhaseACache(
      cache,
      c.txIdHex,
      { rulesKey, wireCandidate: c.wireCandidate },
      2,
    );
    expect(cache.size).toBe(2);
    expect(cache.has(a.txIdHex)).toBe(false);
    expect(cache.has(b.txIdHex)).toBe(true);
    expect(cache.has(c.txIdHex)).toBe(true);
    // Re-inserting b refreshes it to the tail so c is evicted next.
    putPhaseACache(
      cache,
      b.txIdHex,
      { rulesKey, wireCandidate: b.wireCandidate },
      2,
    );
    putPhaseACache(
      cache,
      a.txIdHex,
      { rulesKey, wireCandidate: a.wireCandidate },
      2,
    );
    expect(cache.has(c.txIdHex)).toBe(false);
    expect(cache.has(b.txIdHex)).toBe(true);
    expect(cache.has(a.txIdHex)).toBe(true);
  });

  it("matches rulesKey for cloned consensusProfile and preserves order when interleaved misses reject", async () => {
    const clonedProfile = JSON.parse(JSON.stringify(MIDGARD_CONSENSUS_PROFILE));
    expect(
      phaseACacheRulesKey({ ...rules, consensusProfile: clonedProfile }),
    ).toBe(rulesKey);

    const hitFirst = makeChecked(0x61);
    const rejectedMiss = makeChecked(0x62);
    const hitLast = makeChecked(0x63);
    const cache: PhaseACache = new Map();
    putPhaseACache(cache, hitFirst.txIdHex, {
      rulesKey: phaseACacheRulesKey({
        ...rules,
        consensusProfile: clonedProfile,
      }),
      wireCandidate: hitFirst.wireCandidate,
    });
    putPhaseACache(cache, hitLast.txIdHex, {
      rulesKey,
      wireCandidate: hitLast.wireCandidate,
    });
    const pool = {
      poolSize: 0,
      consensusProfile: MIDGARD_CONSENSUS_PROFILE,
    } as ValidationPoolService;
    const queued = [
      makeQueued(hitFirst.tx.txId, hitFirst.tx.txCbor, 1n),
      makeQueued(rejectedMiss.tx.txId, Buffer.from([0xff]), 2n),
      makeQueued(hitLast.tx.txId, hitLast.tx.txCbor, 3n),
    ];
    const result = await Effect.runPromise(
      runPhaseAForBatch(queued, config, pool, cache),
    );
    expect(result.accepted.map((c) => c.ledgerTx.txId.toString("hex"))).toEqual(
      [hitFirst.txIdHex, hitLast.txIdHex],
    );
    expect(result.rejected).toHaveLength(1);
    expect(result.rejected[0]!.txId.toString("hex")).toBe(rejectedMiss.txIdHex);
  });
});
