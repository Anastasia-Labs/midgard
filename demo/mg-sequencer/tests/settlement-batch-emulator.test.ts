import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { measureTxBudget } from "../src/services/settlement.read.js";
import {
  mkBatchProof,
  setupMultiSegmentBatchFixture,
} from "./settlement-batch-emulator.fixture.js";

describe("Blocker #2 multi-item Plutus V3 batch retirement E2E", () => {
  it("executes 10->1 multi-segment multi-block AbsorbDeposits then 6-valid + 1-invalid SettleWithdrawals in 1 tx each on real Plutus V3", async () => {
    const f = await setupMultiSegmentBatchFixture();
    const depDeploy = SDKUsers.eventHistoryDeploymentFromContracts(
      f.history.deposit,
    );
    const wdDeploy = SDKUsers.eventHistoryDeploymentFromContracts(
      f.history.withdrawal,
    );

    // 1. 10 -> 1 multi-segment, multi-block AbsorbDeposits
    const depByKey = new Map(
      (
        await Effect.runPromise(
          SDKUsers.fetchDepositUTxOsProgram(f.lucid, depDeploy),
        )
      ).map((d) => [d.assetName, d]),
    );
    const builtAbsorb = await Effect.runPromise(
      SDKUsers.buildAbsorbDepositsBatchTxProgram(f.lucid, f.contracts, {
        items: await Promise.all([
          ...f.depBlock1.map(async (d) => ({
            deposit: depByKey.get(d.key)!,
            settlementRefInput: f.setRef1,
            membershipProof: await mkBatchProof(
              SDK.ROOT_DOMAINS.deposits,
              f.depTree1,
              d.idCbor,
              d.infoCbor,
            ),
          })),
          ...f.depBlock2.map(async (d) => ({
            deposit: depByKey.get(d.key)!,
            settlementRefInput: f.setRef2,
            membershipProof: await mkBatchProof(
              SDK.ROOT_DOMAINS.deposits,
              f.depTree2,
              d.idCbor,
              d.infoCbor,
            ),
          })),
        ]),
        feeInput: f.opUtxos.find((u) => u.assets.lovelace === 30_000_000n)!,
        nowMs: f.emulator.now(),
        referenceScripts: {
          depositSpending: f.refByScript(
            f.contracts.deposit.spendingScript.script,
          ),
          historyRetirement: f.refByScript(
            f.history.deposit.retirement.withdrawalScript.script,
          ),
        },
      }),
    );
    expect(builtAbsorb.layout.segments).toHaveLength(2);
    const absorbMetrics = measureTxBudget(builtAbsorb.tx);
    expect(absorbMetrics.bytes).toBeLessThanOrEqual(16_384);
    expect(absorbMetrics.mem).toBeLessThanOrEqual(14_000_000n);
    expect(absorbMetrics.cpu).toBeLessThanOrEqual(10_000_000_000n);
    const signedAbsorb = await builtAbsorb.tx.sign.withWallet().complete();
    expect(await f.lucid.awaitTx(await signedAbsorb.submit())).toBe(true);
    expect(
      (
        await Effect.runPromise(
          SDKUsers.fetchDepositUTxOsProgram(f.lucid, depDeploy),
        )
      ).map((d) => d.assetName),
    ).toEqual([f.unconfirmedDepKey]);
    const reserveAfterAbsorb = await f.lucid.utxosAt(
      f.contracts.reserve.spendingScriptAddress,
    );
    expect(reserveAfterAbsorb).toHaveLength(1);
    expect(reserveAfterAbsorb[0]!.assets.lovelace).toBe(50_000_000n);

    // 2. 6-valid DirectPayout + 1-invalid RefundInvalid in 1 atomic tx
    const wdByKey = new Map(
      (
        await Effect.runPromise(
          SDKUsers.fetchWithdrawalUTxOsProgram(f.lucid, wdDeploy),
        )
      ).map((w) => [w.assetName, w]),
    );
    const mkWdItem = async (
      w: (typeof f.wdBlock1)[number],
      tree: typeof f.wdTree1,
      settlementRefInput: typeof f.setRef1,
    ): Promise<SDKUsers.SettleWithdrawalBatchItem> => {
      const membershipProof = await mkBatchProof(
        SDK.ROOT_DOMAINS.withdrawals,
        tree,
        w.idCbor,
        w.settlementInfoCbor,
      );
      return w.isInvalid
        ? {
            kind: "refund_invalid",
            withdrawal: wdByKey.get(w.key)!,
            settlementRefInput,
            membershipProof,
            validityOverride: "IncorrectWithdrawalSignature",
          }
        : {
            kind: "direct_payout",
            withdrawal: wdByKey.get(w.key)!,
            settlementRefInput,
            membershipProof,
          };
    };
    const builtSettle = await Effect.runPromise(
      SDKUsers.buildSettleWithdrawalsBatchTxProgram(f.lucid, f.contracts, {
        items: await Promise.all([
          ...f.wdBlock1.map((w) => mkWdItem(w, f.wdTree1, f.setRef1)),
          ...f.wdBlock2.map((w) => mkWdItem(w, f.wdTree2, f.setRef2)),
        ]),
        feeInput: f.opUtxos.find((u) => u.assets.lovelace === 31_000_000n)!,
        nowMs: f.emulator.now(),
        referenceScripts: {
          withdrawalSpending: f.refByScript(
            f.contracts.withdrawal.spendingScript.script,
          ),
          historyRetirement: f.refByScript(
            f.history.withdrawal.retirement.withdrawalScript.script,
          ),
          reserveSpending: f.refByScript(
            f.contracts.reserve.spendingScript.script,
          ),
          reserveObserver: f.refByScript(
            f.contracts.reserve.withdrawalScript.script,
          ),
        },
      }),
    );
    expect(builtSettle.layout.segments).toHaveLength(2);
    const settleMetrics = measureTxBudget(builtSettle.tx);
    expect(settleMetrics.bytes).toBeLessThanOrEqual(16_384);
    expect(settleMetrics.mem).toBeLessThanOrEqual(14_000_000n);
    expect(settleMetrics.cpu).toBeLessThanOrEqual(10_000_000_000n);
    const signedSettle = await builtSettle.tx.sign.withWallet().complete();
    expect(await f.lucid.awaitTx(await signedSettle.submit())).toBe(true);
    expect(
      (
        await Effect.runPromise(
          SDKUsers.fetchWithdrawalUTxOsProgram(f.lucid, wdDeploy),
        )
      ).map((w) => w.assetName),
    ).toEqual([f.unconfirmedWdKey]);
    for (const ben of f.beneficiaries) {
      expect(
        (await f.lucid.utxosAt(ben.address)).some(
          (u) => u.assets.lovelace === 8_000_000n,
        ),
      ).toBe(true);
    }
    expect(
      (await f.lucid.utxosAt(f.refundRecipient.address)).some(
        (u) => u.assets.lovelace === 4_000_000n,
      ),
    ).toBe(true);
    const reserveAfterSettle = await f.lucid.utxosAt(
      f.contracts.reserve.spendingScriptAddress,
    );
    expect(reserveAfterSettle).toHaveLength(1);
    expect(reserveAfterSettle[0]!.assets.lovelace).toBe(20_000_000n);
  }, 180_000);
});
