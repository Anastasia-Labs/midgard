import { compareOutRefs } from "@al-ft/midgard-core/out-ref";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  coreToTxOutput,
  Data,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  buildAbsorbConfirmedDepositToReserveTxProgram,
  buildConsolidateReserveTxProgram,
  buildRefundInvalidWithdrawalTxProgram,
  buildSettleWithdrawalTxProgram,
} from "../src/transactions/reserve-payout.js";
import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import {
  expectAbsorbRedeemerLayout,
  expectConsolidateReserveRedeemerLayout,
  expectRefundRedeemerLayout,
  expectRetirementLayout,
  expectSettleWithdrawalsRedeemerLayout,
} from "./reserve-payout-builders.expect-reserve-observer-redeemer-layout.js";
import { makeReserveLifecycleBuilderFixture } from "./reserve-payout-builders.make-reserve-lifecycle-builder-fixture.js";
import {
  expectAuthenticateMintRedeemerLayout,
  makeReservePayoutBuilderFixture,
} from "./reserve-payout-builders.make-reserve-payout-builder-fixture.js";
import { makeUserEventBuilderFixture } from "./reserve-payout-builders.make-user-event-builder-fixture.js";
import {
  expectLeft,
  mkUtxo,
  requireTxInputIndex,
  submitWithWallet,
  validityWindowSlots,
} from "./reserve-payout-builders.submit-with-wallet.js";

describe("reserve/settlement transaction builder primitives", () => {
  it("round-trips canonical SDK Value maps through Lucid assets", () => {
    const assets: Assets = {
      lovelace: 4_200_000n,
      [`${"ab".repeat(28)}${"cd".repeat(3)}`]: 17n,
      [`${"12".repeat(28)}${"34".repeat(2)}`]: 9n,
    };

    expect(SDKUsers.valueToAssets(SDKUsers.assetsToValue(assets))).toEqual(
      assets,
    );
  });

  it("normalizes PlutusData maps to Aiken cbor.serialise encoding for PHAS", () => {
    const outputReferenceCbor = Data.to(
      { transactionId: "01".repeat(32), outputIndex: 0n },
      SDK.OutputReference,
    );
    expect(aikenSerialisedPlutusDataCbor(outputReferenceCbor)).toBe(
      "d8799f5820010101010101010101010101010101010101010101010101010101010101010100ff",
    );

    const valueCbor = Data.to(
      SDKUsers.assetsToValue({ lovelace: 3_000_000n }),
      SDK.Value,
    );
    expect(aikenSerialisedPlutusDataCbor(valueCbor)).toBe("a140a1401a002dc6c0");
  });

  it("builds deposit authenticate mint redeemers from the final tx layout", async () => {
    const {
      beneficiary,
      contracts,
      depositMintingReference,
      hubOracleRefInput,
      lucid,
    } = await makeUserEventBuilderFixture();

    const built = await Effect.runPromise(
      SDKUsers.buildUnsignedDepositTxWithMetadataProgram(lucid, contracts, {
        additionalAssets: {},
        l2Address: beneficiary.address,
        l2Datum: null,
        lovelace: 5_000_000n,
        referenceScripts: {
          depositMinting: depositMintingReference,
        },
      }),
    );

    expectAuthenticateMintRedeemerLayout({
      tx: built.tx,
      policyId: contracts.deposit.policyId,
      eventAddress: built.metadata.depositAddress,
      eventUnit: built.metadata.depositAuthUnit,
      nonceInput: built.metadata.nonceInput,
      hubOracleRefInput,
    });
  });

  it("builds withdrawal authenticate mint redeemers from the final tx layout", async () => {
    const {
      beneficiary,
      contracts,
      hubOracleRefInput,
      lucid,
      withdrawalMintingReference,
    } = await makeUserEventBuilderFixture();
    const refundAddress = await Effect.runPromise(
      SDK.addressDataFromBech32(beneficiary.address),
    );

    const built = await Effect.runPromise(
      SDKUsers.buildUnsignedWithdrawalTxWithMetadataProgram(lucid, contracts, {
        body: {
          l2_outref: {
            transactionId: "33".repeat(32),
            outputIndex: 0n,
          },
          l2_owner: "44".repeat(28),
          l2_value: SDKUsers.assetsToValue({
            lovelace: 7_000_000n,
          }),
          l1_address: refundAddress,
          l1_datum: "NoDatum",
        },
        refundAddress,
        referenceScripts: {
          withdrawalMinting: withdrawalMintingReference,
        },
        signature: ["01", "02"],
      }),
    );

    expectAuthenticateMintRedeemerLayout({
      tx: built.tx,
      policyId: contracts.withdrawal.policyId,
      eventAddress: built.metadata.withdrawalAddress,
      eventUnit: built.metadata.withdrawalAuthUnit,
      nonceInput: built.metadata.nonceInput,
      hubOracleRefInput,
    });
  });

  it("builds, locally evaluates, and submits permissionless reserve consolidation", async () => {
    const {
      contracts,
      feeInputs,
      hubOracleRefInput,
      lucid,
      referenceScripts,
      reserveInputs,
    } = await makeReservePayoutBuilderFixture();

    const consolidated = await Effect.runPromise(
      buildConsolidateReserveTxProgram(lucid, contracts, {
        hubOracleRefInput,
        feeInput: feeInputs[0],
        reserveInputs,
        reserveOutputs: [{ lovelace: 12_000_000n }],
        referenceScripts,
      }),
    );
    expect(consolidated.layout.reserveInputIndices).toHaveLength(2);
    expect(consolidated.layout.reserveOutputIndices).toHaveLength(1);
    expectConsolidateReserveRedeemerLayout(consolidated);
    await lucid.awaitTx(await submitWithWallet(consolidated.tx));

    const reserves = await lucid.utxosAt(
      contracts.reserve.spendingScriptAddress,
    );
    expect(reserves).toHaveLength(1);
    expect(reserves[0]!.assets).toEqual({ lovelace: 12_000_000n });
  });

  it("skips a planted datum reserve UTxO, which the validators refuse, and consolidates honest reserves", async () => {
    const {
      contracts,
      feeInputs,
      hubOracleRefInput,
      lucid,
      referenceScripts,
      reserveInputs,
      reserveUtxos,
    } = await makeReservePayoutBuilderFixture({ plantedDatumReserve: true });
    const planted = reserveUtxos.find((utxo) => utxo.datum != null);
    if (planted === undefined) throw new Error("Missing planted reserve UTxO");
    expect(compareOutRefs(planted, reserveInputs[0]!)).toBeLessThan(0);

    const refused = expectLeft(
      await Effect.runPromise(
        Effect.either(
          buildConsolidateReserveTxProgram(lucid, contracts, {
            hubOracleRefInput,
            feeInput: feeInputs[0],
            reserveInputs: [planted, reserveInputs[0]!],
            reserveOutputs: [{ lovelace: 24_000_000n }],
            referenceScripts,
          }),
        ),
      ),
    );
    expect(refused.message).toContain("carries an inline datum");

    const plan = SDKUsers.planReserveConsolidation(
      reserveUtxos,
      lucid.config().protocolParameters!.coinsPerUtxoByte,
    );
    expect(plan).toBeDefined();
    expect(plan!.inputs).toHaveLength(2);
    expect(plan!.inputs.some((u) => u.datum != null)).toBe(false);

    const consolidated = await Effect.runPromise(
      buildConsolidateReserveTxProgram(lucid, contracts, {
        hubOracleRefInput,
        feeInput: feeInputs[0],
        reserveInputs: plan!.inputs,
        reserveOutputs: plan!.outputs,
        referenceScripts,
      }),
    );
    await lucid.awaitTx(await submitWithWallet(consolidated.tx));
    expect(await lucid.utxosByOutRef([planted])).toHaveLength(1);
  });

  it("builds and submits deposit absorption and 1-tx atomic direct withdrawal settlement", async () => {
    const {
      beneficiary,
      contracts,
      deposit,
      depositUnit,
      feeInputs,
      hubOracleRefInput,
      lucid,
      depositMembershipProof,
      withdrawalMembershipProof,
      referenceScriptsAddress,
      nowMs,
      referenceScripts,
      reserveAddress,
      settlementRefInput,
      withdrawal,
      withdrawalUnit,
    } = await makeReserveLifecycleBuilderFixture();

    const absorb = await Effect.runPromise(
      buildAbsorbConfirmedDepositToReserveTxProgram(lucid, contracts, {
        deposit,
        feeInput: feeInputs[0],
        hubOracleRefInput,
        membershipProof: depositMembershipProof,
        referenceScriptsAddress,
        nowMs,
        referenceScripts,
        settlementRefInput,
      }),
    );
    expect(absorb.layout.consolidatedReserveOutputIndex).toBeGreaterThanOrEqual(
      0n,
    );
    expectAbsorbRedeemerLayout(absorb);
    expect(validityWindowSlots(absorb.tx)).toBe(180n);
    await lucid.awaitTx(await submitWithWallet(absorb.tx));
    expect(
      (await lucid.utxosAt(contracts.deposit.spendingScriptAddress)).some(
        (utxo) => utxo.assets[depositUnit] === 1n,
      ),
    ).toBe(false);

    const reserveInput = (await lucid.utxosAt(reserveAddress)).find(
      (utxo) =>
        utxo.assets.lovelace === 8_000_000n &&
        Object.keys(utxo.assets).length === 1,
    );
    expect(reserveInput).toBeDefined();

    const settled = await Effect.runPromise(
      buildSettleWithdrawalTxProgram(lucid, contracts, {
        hubOracleRefInput,
        feeInput: feeInputs[1],
        membershipProof: withdrawalMembershipProof,
        referenceScriptsAddress,
        nowMs,
        referenceScripts,
        settlementRefInput,
        withdrawal,
      }),
    );
    expect(settled.layout.fundsOutputIndices).toHaveLength(1);
    expect(settled.layout.reserveOutputIndices).toHaveLength(1);
    expect(
      settled.layout.reserveObserverWithdrawalRedeemerIndex,
    ).not.toBeNull();
    expectSettleWithdrawalsRedeemerLayout(settled);
    expect(validityWindowSlots(settled.tx)).toBe(180n);
    await lucid.awaitTx(await submitWithWallet(settled.tx));

    expect(
      (await lucid.utxosAt(contracts.withdrawal.spendingScriptAddress)).some(
        (utxo) => utxo.assets[withdrawalUnit] === 1n,
      ),
    ).toBe(false);
    expect(
      (await lucid.utxosAt(beneficiary.address)).some(
        (utxo) => utxo.assets.lovelace === 7_000_000n,
      ),
    ).toBe(true);
    expect(
      (await lucid.utxosAt(reserveAddress)).some(
        (utxo) =>
          utxo.assets.lovelace === 4_000_000n &&
          Object.keys(utxo.assets).length === 1,
      ),
    ).toBe(true);
  });

  it("builds and submits the invalid-withdrawal refund path without touching reserve", async () => {
    const {
      beneficiary,
      contracts,
      feeInputs,
      hubOracleRefInput,
      lucid,
      withdrawalMembershipProof,
      referenceScriptsAddress,
      nowMs,
      referenceScripts,
      settlementRefInput,
      withdrawal,
      withdrawalUnit,
    } = await makeReserveLifecycleBuilderFixture({
      settlementWithdrawalValidity: "UnpayableWithdrawalValue",
    });

    const refund = await Effect.runPromise(
      buildRefundInvalidWithdrawalTxProgram(lucid, contracts, {
        hubOracleRefInput,
        feeInput: feeInputs[0],
        membershipProof: withdrawalMembershipProof,
        referenceScriptsAddress,
        nowMs,
        referenceScripts,
        settlementRefInput,
        validityOverride: "UnpayableWithdrawalValue",
        withdrawal,
      }),
    );
    expect(refund.layout.fundsOutputIndices).toHaveLength(1);
    expectRefundRedeemerLayout(refund, "UnpayableWithdrawalValue");
    await lucid.awaitTx(await submitWithWallet(refund.tx));

    expect(
      (await lucid.utxosAt(contracts.withdrawal.spendingScriptAddress)).some(
        (utxo) => utxo.assets[withdrawalUnit] === 1n,
      ),
    ).toBe(false);
    expect(
      (await lucid.utxosAt(beneficiary.address)).some(
        (utxo) => utxo.assets.lovelace === 3_000_000n,
      ),
    ).toBe(true);
  });

  it.each([
    { kind: "Deposit", refund: false },
    { kind: "Withdrawal", refund: false },
    { kind: "Withdrawal", refund: true },
  ] as const)(
    "retires external $kind data (refund=$refund), then reclaims through its exact owner",
    async ({ kind, refund }) => {
      const f = await makeReserveLifecycleBuilderFixture({
        externalKind: kind,
        settlementWithdrawalValidity: refund
          ? "UnpayableWithdrawalValue"
          : "WithdrawalIsValid",
        scriptOwner: kind === "Withdrawal",
        seedReserveLovelace:
          kind === "Withdrawal" && !refund ? 8_000_000n : undefined,
      });
      const reclaimConfig: SDKUsers.ReclaimEventHistoryDataConfig = {
        kind,
        retainedInput: f.retainedInput!,
        hubOracleRefInput: f.hubOracleRefInput,
        ...(kind === "Withdrawal"
          ? {
              scriptAuthorization: {
                script: f.authorizationScript,
                redeemer: Data.void(),
              },
            }
          : {}),
      };
      const live = await Effect.runPromise(
        Effect.either(
          SDKUsers.buildReclaimEventHistoryDataTxProgram(
            f.lucid,
            f.contracts,
            reclaimConfig,
          ),
        ),
      );
      expect(String(expectLeft(live).cause)).toContain("still present");
      const config = {
        hubOracleRefInput: f.hubOracleRefInput,
        settlementRefInput: f.settlementRefInput,
        referenceScriptsAddress: f.referenceScriptsAddress,
        nowMs: f.nowMs,
      };
      const retired =
        kind === "Deposit"
          ? await Effect.runPromise(
              buildAbsorbConfirmedDepositToReserveTxProgram(
                f.lucid,
                f.contracts,
                {
                  ...config,
                  deposit: f.deposit,
                  membershipProof: f.depositMembershipProof,
                },
              ),
            )
          : refund
            ? await Effect.runPromise(
                buildRefundInvalidWithdrawalTxProgram(f.lucid, f.contracts, {
                  ...config,
                  withdrawal: f.withdrawal,
                  membershipProof: f.withdrawalMembershipProof,
                  validityOverride: "UnpayableWithdrawalValue",
                }),
              )
            : await Effect.runPromise(
                buildSettleWithdrawalTxProgram(f.lucid, f.contracts, {
                  ...config,
                  withdrawal: f.withdrawal,
                  membershipProof: f.withdrawalMembershipProof,
                }),
              );
      const itemRef =
        "AbsorbDeposits" in retired.layout.action
          ? retired.layout.action.AbsorbDeposits.items[0]!
              .external_reference_index
          : retired.layout.action.SettleWithdrawals.items[0]!
              .external_reference_index;
      expect(itemRef).not.toBeNull();
      expectRetirementLayout(retired);
      await f.lucid.awaitTx(await submitWithWallet(retired.tx));
      expect(await f.lucid.utxosByOutRef([f.retainedInput!])).toHaveLength(1);
      if (kind === "Withdrawal") {
        const unauthorized = await Effect.runPromise(
          Effect.either(
            SDKUsers.buildReclaimEventHistoryDataTxProgram(
              f.lucid,
              f.contracts,
              {
                ...reclaimConfig,
                scriptAuthorization: undefined,
              },
            ),
          ),
        );
        expect(String(expectLeft(unauthorized).cause)).toContain(
          "exact retained script credential",
        );
      }
      const reclaimed = await Effect.runPromise(
        SDKUsers.buildReclaimEventHistoryDataTxProgram(
          f.lucid,
          f.contracts,
          reclaimConfig,
        ),
      );
      expect(reclaimed.layout.absenceReferenceIndex).toBe(
        requireTxInputIndex(
          reclaimed.tx.toTransaction().body().reference_inputs(),
          (
            await f.lucid.utxosAt(
              (kind === "Deposit" ? f.history.deposit : f.history.withdrawal)
                .list.spendingScriptAddress,
            )
          )[0]!,
          "absence witness",
        ),
      );
      await f.lucid.awaitTx(await submitWithWallet(reclaimed.tx));
      expect(await f.lucid.utxosByOutRef([f.retainedInput!])).toHaveLength(0);
    },
  );

  it("refreshes a moved Order and preserves its current predecessor when retiring", async () => {
    const f = await makeReserveLifecycleBuilderFixture();
    const candidates = await Promise.all(
      f.feeInputs.map(async (nonce) => ({
        nonce,
        key: await Effect.runPromise(
          SDKUsers.eventHistoryKey({
            transactionId: nonce.txHash,
            outputIndex: BigInt(nonce.outputIndex),
          }),
        ),
      })),
    );
    const following = candidates.find(
      (candidate) => candidate.key > f.deposit.assetName,
    );
    if (following === undefined)
      throw new Error("Fixture has no insertion nonce after the deposit");
    const inserted = await Effect.runPromise(
      SDKUsers.buildUnsignedDepositTxWithMetadataProgram(f.lucid, f.contracts, {
        nonceInput: following.nonce,
        l2Address: f.beneficiary.address,
        l2Datum: null,
        lovelace: 4_000_000n,
        additionalAssets: {},
        referenceScripts: { depositMinting: f.referenceScripts.depositMinting },
        validity: {
          validFrom: f.emulator.time - 60_000,
          validTo: f.emulator.time + 20_000,
        },
      }),
    );
    await f.lucid.awaitTx(await submitWithWallet(inserted.tx));
    const moved = (
      await Effect.runPromise(
        SDKUsers.fetchDepositUTxOsProgram(
          f.lucid,
          SDKUsers.eventHistoryDeploymentFromContracts(f.history.deposit),
        ),
      )
    ).find((event) => event.assetName === f.deposit.assetName)!;
    expect(moved.utxo.txHash).not.toBe(f.deposit.utxo.txHash);
    expect(moved.history.anchor.node.next).toBe(following.key);
    f.emulator.awaitBlock(5);
    const rootBefore = (
      await f.lucid.utxosAt(f.history.deposit.list.spendingScriptAddress)
    ).find((utxo) => utxo.assets[f.history.deposit.list.policyId] === 1n)!;
    const retired = await Effect.runPromise(
      buildAbsorbConfirmedDepositToReserveTxProgram(f.lucid, f.contracts, {
        deposit: f.deposit,
        hubOracleRefInput: f.hubOracleRefInput,
        settlementRefInput: f.settlementRefInput,
        referenceScriptsAddress: f.referenceScriptsAddress,
        nowMs: f.emulator.time,
        membershipProof: f.depositMembershipProof,
      }),
    );
    expect(retired.layout.segments[0]!.removed_input_indices[0]).toBe(
      requireTxInputIndex(
        retired.tx.toTransaction().body().inputs(),
        moved.utxo,
        "refreshed Order",
      ),
    );
    const continued = coreToTxOutput(
      retired.tx
        .toTransaction()
        .body()
        .outputs()
        .get(Number(retired.layout.segments[0]!.predecessor_output_index)),
    );
    expect(continued.assets).toEqual(rootBefore.assets);
    expect(
      Data.from(continued.datum!, SDKUsers.EventHistoryNode),
    ).toMatchObject({
      position: "Root",
      next: following.key,
      payload: "RootContent",
    });
    await f.lucid.awaitTx(await submitWithWallet(retired.tx));
    const remaining = await Effect.runPromise(
      SDKUsers.fetchDepositUTxOsProgram(
        f.lucid,
        SDKUsers.eventHistoryDeploymentFromContracts(f.history.deposit),
      ),
    );
    expect(remaining.map((event) => event.assetName)).toEqual([following.key]);
  });

  it.each(["absorb", "settle", "refund"] as const)(
    "refuses %s with settlement membership that does not authenticate the event",
    async (purpose) => {
      const f = await makeReserveLifecycleBuilderFixture({
        settlementWithdrawalValidity:
          purpose === "refund"
            ? "UnpayableWithdrawalValue"
            : "WithdrawalIsValid",
        seedReserveLovelace: purpose === "settle" ? 8_000_000n : undefined,
      });
      const config = {
        hubOracleRefInput: f.hubOracleRefInput,
        settlementRefInput: f.settlementRefInput,
        referenceScriptsAddress: f.referenceScriptsAddress,
        nowMs: f.nowMs,
      };
      const program: Effect.Effect<
        unknown,
        | SDKUsers.ReservePayoutTxError
        | SDK.HubOracleError
        | SDK.LucidError
        | SDK.Bech32DeserializationError
        | SDKStateQueue.StateQueueError
      > =
        purpose === "absorb"
          ? buildAbsorbConfirmedDepositToReserveTxProgram(
              f.lucid,
              f.contracts,
              {
                ...config,
                deposit: f.deposit,
                membershipProof: { ...f.depositMembershipProof, count: 2n },
              },
            )
          : purpose === "settle"
            ? buildSettleWithdrawalTxProgram(f.lucid, f.contracts, {
                ...config,
                withdrawal: f.withdrawal,
                membershipProof: { ...f.withdrawalMembershipProof, count: 2n },
              })
            : buildRefundInvalidWithdrawalTxProgram(f.lucid, f.contracts, {
                ...config,
                withdrawal: f.withdrawal,
                membershipProof: { ...f.withdrawalMembershipProof, count: 2n },
                validityOverride: "UnpayableWithdrawalValue",
              });
      const failure = await Effect.runPromise(Effect.either(program));
      expect(expectLeft(failure).message).toContain("local UPLC evaluation");
    },
  );

  it("refuses deposit retirement before its eligibility interval is confirmed, and rejects drift & protection backdating", async () => {
    const unconfirmed = await makeReserveLifecycleBuilderFixture({
      confirmedEnd: 0n,
    });
    const unconfirmedResult = await Effect.runPromise(
      Effect.either(
        buildAbsorbConfirmedDepositToReserveTxProgram(
          unconfirmed.lucid,
          unconfirmed.contracts,
          {
            deposit: unconfirmed.deposit,
            hubOracleRefInput: unconfirmed.hubOracleRefInput,
            settlementRefInput: unconfirmed.settlementRefInput,
            referenceScriptsAddress: unconfirmed.referenceScriptsAddress,
            nowMs: unconfirmed.nowMs,
            membershipProof: unconfirmed.depositMembershipProof,
          },
        ),
      ),
    );
    expect(String(expectLeft(unconfirmedResult).cause)).toContain(
      "not confirmed",
    );

    const f = await makeReserveLifecycleBuilderFixture();
    const drift = await Effect.runPromise(
      Effect.either(
        buildAbsorbConfirmedDepositToReserveTxProgram(f.lucid, f.contracts, {
          hubOracleRefInput: f.hubOracleRefInput,
          settlementRefInput: f.settlementRefInput,
          referenceScriptsAddress: f.referenceScriptsAddress,
          nowMs: f.nowMs,
          membershipProof: f.depositMembershipProof,
          deposit: { ...f.deposit, originalAssets: { lovelace: 1n } },
        }),
      ),
    );
    expect(String(expectLeft(drift).cause)).toContain(
      "immutable facts or original Value",
    );

    const protectedUntil = BigInt(Date.now() + 1_000_000);
    const protectedFixture = await makeReserveLifecycleBuilderFixture({
      protectedUntil,
    });
    const protectedResult = await Effect.runPromise(
      Effect.either(
        buildAbsorbConfirmedDepositToReserveTxProgram(
          protectedFixture.lucid,
          protectedFixture.contracts,
          {
            deposit: protectedFixture.deposit,
            hubOracleRefInput: protectedFixture.hubOracleRefInput,
            settlementRefInput: protectedFixture.settlementRefInput,
            referenceScriptsAddress: protectedFixture.referenceScriptsAddress,
            nowMs: protectedFixture.nowMs,
            membershipProof: protectedFixture.depositMembershipProof,
          },
        ),
      ),
    );
    const protectedCause = expectLeft(protectedResult).cause;
    expect(protectedCause).toBeInstanceOf(
      SDKUsers.HistoryRetirementProtectedError,
    );
    expect(
      (protectedCause as SDKUsers.HistoryRetirementProtectedError)
        .protectedUntilMs,
    ).toBe(protectedUntil);
  });

  it("fails with missing reference-script diagnostics and validates explicit hub oracle reference", async () => {
    const fixture = await makeReserveLifecycleBuilderFixture({
      settlementWithdrawalValidity: "UnpayableWithdrawalValue",
    });
    const missingRefs = await Effect.runPromise(
      Effect.either(
        buildRefundInvalidWithdrawalTxProgram(
          fixture.lucid,
          fixture.contracts,
          {
            withdrawal: fixture.withdrawal,
            hubOracleRefInput: fixture.hubOracleRefInput,
            settlementRefInput: fixture.settlementRefInput,
            membershipProof: fixture.withdrawalMembershipProof,
            validityOverride: "UnpayableWithdrawalValue",
            nowMs: fixture.nowMs,
            referenceScriptsAddress: fixture.beneficiary.address,
          },
        ),
      ),
    );
    const missingLeft = expectLeft(missingRefs);
    const missingDetail = String(
      (missingLeft.cause as { readonly cause?: unknown })?.cause ??
        missingLeft.cause,
    );
    expect(missingDetail).toContain("withdrawal spending");
    expect(missingDetail).toContain(fixture.beneficiary.address);

    const lucid = {
      config: () => ({ network: "Preprod" }),
    } as unknown as LucidEvolution;
    const contracts = await loadRealMidgardContractsForTest({
      txHash: "00".repeat(32),
      outputIndex: 0,
    });
    const badHub = await Effect.runPromise(
      Effect.either(
        buildRefundInvalidWithdrawalTxProgram(lucid, contracts, {
          hubOracleRefInput: mkUtxo("60", 0),
          withdrawal: {
            assetName: "bb".repeat(32),
            utxo: mkUtxo("61", 0),
          },
        } as any),
      ),
    );
    const hubLeft = expectLeft(badHub);
    expect(hubLeft.message).toContain("not authenticated");
  });
});
