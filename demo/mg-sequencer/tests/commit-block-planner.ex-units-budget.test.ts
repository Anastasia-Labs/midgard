import { CML } from "@lucid-evolution/lucid";
import { ConfigProvider, Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  Columns as TxColumns,
  EntryWithTimeStamp,
} from "../src/database/utils/tx.js";
import { blockExUnitsBudgetConfig } from "../src/services/config.block-ex-units-budget.js";
import {
  DEFAULT_BLOCK_EX_UNITS_BUDGET,
  DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
} from "../src/workers/utils/commit-block-planner.commit-scheduler-evidence-key.js";
import { declaredTxExUnits } from "../src/workers/utils/commit-block-planner.declared-ex-units.js";
import {
  planCommitBatchBudgets,
  selectCommitTxCandidates,
} from "../src/workers/utils/commit-block-planner.select-commit-tx-candidates.js";
import { buildNativeTx } from "./native-transaction-integration.build-native-tx.js";
import { makeRedeemersPreimageCbor } from "./native-transaction-integration.make-mint-preimage.js";

/** A normal transaction declaring one redeemer of the given ex-units. */
const scriptTx = (memory: bigint, steps: bigint): EntryWithTimeStamp => {
  const { txId, txCbor } = buildNativeTx({
    redeemerTxWitsPreimageCbor: makeRedeemersPreimageCbor([
      { tag: CML.RedeemerTag.Spend, index: 0n, exUnits: [memory, steps] },
    ]),
  });
  return {
    [TxColumns.TX_ID]: Buffer.from(txId),
    [TxColumns.TX]: Buffer.from(txCbor),
    [TxColumns.TIMESTAMPTZ]: new Date("2026-01-01T00:00:00.000Z"),
  };
};

const plan = (txs: readonly EntryWithTimeStamp[]) =>
  planCommitBatchBudgets({
    candidateSelection: selectCommitTxCandidates({
      mempoolTxs: txs,
      processedMempoolTxs: [],
    }),
    limits: DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
  });

describe("commit planner per-block ex-units budget", () => {
  it("reads the declared ex-units of a transaction's redeemers", () => {
    const tx = scriptTx(7_000_000n, 3_000_000_000n);
    expect(declaredTxExUnits(tx[TxColumns.TX])).toEqual({
      memory: 7_000_000n,
      steps: 3_000_000_000n,
    });
    expect(declaredTxExUnits(Buffer.from("not a transaction"))).toEqual({
      memory: 0n,
      steps: 0n,
    });
  });

  it("charges a redeemer whose final bytes also encode an empty list field", () => {
    const bytes = scriptTx(1n, 0x4180n)[TxColumns.TX];
    expect(bytes.subarray(-3, -1)).toEqual(Buffer.from("4180", "hex"));
    expect(declaredTxExUnits(bytes)).toEqual({ memory: 1n, steps: 0x4180n });
  });

  it("fills the memory budget exactly and stops before exceeding it", () => {
    const planned = plan([
      ...Array.from({ length: 100 }, () => scriptTx(16_500_000n, 1n)),
      scriptTx(1n, 1n),
    ]);
    expect(planned.plan.selectedTxCount).toBe(100);
    expect(planned.plan.stopReason).toBe("ex_units_budget");
    expect(planned.prunedTxCount).toBe(1);
  });

  it("fills the steps budget exactly and stops before exceeding it", () => {
    const planned = plan([
      ...Array.from({ length: 100 }, () => scriptTx(1n, 10_000_000_000n)),
      scriptTx(1n, 1n),
    ]);
    expect(planned.plan.selectedTxCount).toBe(100);
    expect(planned.plan.stopReason).toBe("ex_units_budget");
  });

  it("does not budget-gate transactions without redeemers", () => {
    const planned = plan([
      ...Array.from({ length: 100 }, () =>
        scriptTx(16_500_000n, 10_000_000_000n),
      ),
      ...Array.from({ length: 3 }, () => {
        const { txId, txCbor } = buildNativeTx();
        return {
          [TxColumns.TX_ID]: Buffer.from(txId),
          [TxColumns.TX]: Buffer.from(txCbor),
          [TxColumns.TIMESTAMPTZ]: new Date("2026-01-01T00:00:00.000Z"),
        };
      }),
    ]);
    expect(planned.plan.selectedTxCount).toBe(103);
    expect(planned.plan.stopReason).toBe("mempool_exhausted");
  });

  it("honours a configured budget in each component", () => {
    const txs = [scriptTx(10n, 10n), scriptTx(10n, 10n)];
    const withBudget = (memory: bigint, steps: bigint) =>
      planCommitBatchBudgets({
        candidateSelection: selectCommitTxCandidates({
          mempoolTxs: txs,
          processedMempoolTxs: [],
        }),
        limits: {
          ...DEFAULT_COMMIT_BATCH_BUDGET_LIMITS,
          blockExUnitsBudget: { memory, steps },
        },
      }).plan;
    expect(withBudget(20n, 20n).selectedTxCount).toBe(2);
    expect(withBudget(19n, 20n)).toMatchObject({
      selectedTxCount: 1,
      stopReason: "ex_units_budget",
    });
    expect(withBudget(20n, 19n)).toMatchObject({
      selectedTxCount: 1,
      stopReason: "ex_units_budget",
    });
  });

  it("reads the budget from node config, defaulting to one hundred times the cap", async () => {
    const read = (entries: readonly (readonly [string, string])[]) =>
      Effect.runPromise(
        Effect.withConfigProvider(
          blockExUnitsBudgetConfig,
          ConfigProvider.fromMap(new Map(entries)),
        ),
      );
    await expect(read([])).resolves.toEqual(DEFAULT_BLOCK_EX_UNITS_BUDGET);
    await expect(
      read([
        ["BLOCK_EX_UNITS_BUDGET_MEMORY", "100"],
        ["BLOCK_EX_UNITS_BUDGET_STEPS", "200"],
      ]),
    ).resolves.toEqual({ memory: 100n, steps: 200n });
    for (const bad of ["0", "-1", "1.5", "abc"]) {
      await expect(
        read([["BLOCK_EX_UNITS_BUDGET_STEPS", bad]]),
      ).rejects.toThrow(
        "BLOCK_EX_UNITS_BUDGET_STEPS must be a positive integer",
      );
    }
  });
});
