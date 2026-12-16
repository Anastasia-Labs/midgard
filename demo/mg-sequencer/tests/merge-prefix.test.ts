import type { FeeAccountNode } from "@al-ft/midgard-sdk/core";
import {
  fitQueuePrefix,
  StateQueueError,
} from "@al-ft/midgard-sdk/state-queue";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { planMergeFeeCredits } from "../src/transactions/state-queue/merge-to-confirmed-state.fee-credit.js";

describe("merge prefix sizing", () => {
  const overBudget = new StateQueueError({
    message: "E_MERGE_UPLC_EVAL_FAILED: Failed to finalize",
    cause: {
      details: {
        remote:
          "failed script execution Withdraw[0] execution went over budget Mem -4164 CPU 3640825048",
      },
    },
  });
  it("keeps the largest successful build without rebuilding it", async () => {
    const attempts: number[] = [];
    const result = await Effect.runPromise(
      fitQueuePrefix(200, (count) => {
        attempts.push(count);
        return count > 148
          ? Effect.fail(overBudget)
          : Effect.succeed(String(count));
      }),
    );
    expect(result).toEqual({ built: "148", count: 148, limit: "ledger" });
    expect(attempts[0]).toBe(200);
    expect(new Set(attempts).size).toBe(attempts.length);
    expect(attempts.length).toBeLessThanOrEqual(9);
  });
  it("names the limit that refused the next longer prefix", async () => {
    const outOfFunds = new StateQueueError({
      message: "Your wallet does not have enough funds to cover the outputs",
      cause: undefined,
    });
    // Both runs fit 15. Only a ledger refusal should lower future builds.
    for (const cause of [outOfFunds, overBudget]) {
      const fit = await Effect.runPromise(
        fitQueuePrefix(20, (count) =>
          count <= 15
            ? Effect.succeed(count)
            : Effect.fail(count > 17 ? outOfFunds : cause),
        ),
      );
      expect(fit.limit).toBe(cause === outOfFunds ? "funds" : "ledger");
    }
  });
  it("surfaces an unrelated completion failure without rebuilding smaller batches", async () => {
    const failure = new StateQueueError({
      message: overBudget.message,
      cause: {
        details: {
          remote:
            "failed script execution Withdraw[0]: validation returned false",
        },
      },
    });
    const attempts: number[] = [];
    const result = await Effect.runPromise(
      Effect.either(
        fitQueuePrefix(200, (count) => {
          attempts.push(count);
          return Effect.fail(failure);
        }),
      ),
    );
    expect(result).toMatchObject({ _tag: "Left", left: failure });
    expect(attempts).toEqual([200]);
  });
  it("propagates a failure of the head", async () => {
    const failure = new StateQueueError({
      message: overBudget.message,
      cause: { details: { remote: "Merge input index exceeds one byte" } },
    });
    const result = await Effect.runPromise(
      Effect.either(
        fitQueuePrefix(3, (count) =>
          Effect.fail(count === 1 ? overBudget : failure),
        ),
      ),
    );
    expect(result._tag === "Left" && result.left).toBe(overBudget);
  });
});

describe("fee plans for the ready prefix", () => {
  const a = "11".repeat(28),
    b = "22".repeat(28),
    c = "33".repeat(28);
  const accounts: FeeAccountNode[] = [a, b].map((key, i) => ({
    assetName: key,
    utxo: {
      txHash: "aa".repeat(32),
      outputIndex: i,
      address: "fee-account",
      assets: {},
    },
    datum: {
      key: { Key: { key } },
      next: i === 0 ? { Key: { key: b } } : "Empty",
      data: [],
    },
    feeAccount: { accrued_lovelace: 0n },
  }));
  const block = (operatorVkey: string, totalFees = 1n) => ({
    operatorVkey,
    totalFees,
  });
  it("pays existing producers once each, stopping at the first insertion", async () => {
    const { length, feeCredits } = await Effect.runPromise(
      planMergeFeeCredits(
        [block(b), block(c, 0n), block(a), block(b), block(c), block(a)],
        accounts,
      ),
    );
    expect(length).toBe(4);
    expect([...feeCredits].map(([key, p]) => [key, p.kind])).toEqual([
      [b, "credit-existing"],
      [a, "credit-existing"],
    ]);
  });
  it("keeps zero-fee blocks and repeated fees for a new producer before a different payee", async () => {
    const { length, feeCredits } = await Effect.runPromise(
      planMergeFeeCredits(
        [block(c), block(a, 0n), block(c), block(b)],
        accounts,
      ),
    );
    expect(length).toBe(3);
    expect([...feeCredits]).toEqual([
      [c, { kind: "create-and-credit", anchorNode: accounts[1] }],
    ]);
  });
});
