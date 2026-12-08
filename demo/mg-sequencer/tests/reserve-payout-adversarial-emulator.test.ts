import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  assetsToValue,
  CML,
  Constr,
  credentialToAddress,
  Data,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid as makeLucid,
  scriptHashToCredential,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";
import {
  makeSeededScriptAccount,
  registerZeroRewardScript,
} from "./reserve-payout-builders.make-reserve-payout-builder-fixture.js";
import {
  countedSingletonMembershipRoot,
  EMULATOR_PROTOCOL_PARAMETERS,
  findPureAdaUtxo,
  findReferenceScriptUtxo,
  findUtxoWithUnit,
} from "./reserve-payout-builders.submit-with-wallet.js";
import {
  evaluationContext,
  withOutputs,
} from "./reserve-payout-economic-acceptance-emulator.evaluation-context.js";

const makeDistinctTokens = (
  prefixHex: string,
  count: number,
  lovelace: bigint,
): Assets => {
  const assets: Record<string, bigint> = { lovelace };
  for (let i = 0; i < count; i += 1) {
    const policy = `${prefixHex}${i.toString(16).padStart(56 - prefixHex.length, "0")}`;
    assets[`${policy}aa`] = 10n;
  }
  return assets as Assets;
};

const setupWithdrawalAndReserveEmulator = async ({
  reserveAssetSets,
  withdrawalL2Value,
  withdrawalOriginalAssets,
}: {
  readonly reserveAssetSets: readonly Assets[];
  readonly withdrawalL2Value: Assets;
  readonly withdrawalOriginalAssets: Assets;
}) => {
  const operator = generateEmulatorAccount({ lovelace: 30_000_000_000n });
  const beneficiary = generateEmulatorAccount({ lovelace: 2_000_000n });
  const contracts = await loadRealMidgardContractsForTest({
    txHash: "00".repeat(32),
    outputIndex: 0,
  });
  const history = SDKUsers.requireEventHistoryContracts(contracts);
  const withdrawalId = { transactionId: "33".repeat(32), outputIndex: 0n };
  const withdrawalAssetName = await Effect.runPromise(
    SDKUsers.eventHistoryKey(withdrawalId),
  );
  const withdrawalUnit = toUnit(
    contracts.withdrawal.policyId,
    withdrawalAssetName,
  );
  const hubUnit = toUnit(
    contracts.hubOracle.policyId,
    SDK.HUB_ORACLE_ASSET_NAME,
  );
  const settlementAssetName = "cc";
  const settlementUnit = toUnit(
    contracts.settlement.policyId,
    settlementAssetName,
  );
  const hubOracleAddress = credentialToAddress(
    "Custom",
    scriptHashToCredential(contracts.hubOracle.policyId),
  );
  const hubDatum = await Effect.runPromise(SDK.makeHubOracleDatum(contracts));
  const l1AddressData = await Effect.runPromise(
    SDK.addressDataFromBech32(beneficiary.address),
  );
  const ownerHash = getAddressDetails(operator.address).paymentCredential!.hash;
  const withdrawalEvent: SDK.WithdrawalEvent = {
    id: withdrawalId,
    info: {
      body: {
        l2_outref: { transactionId: "44".repeat(32), outputIndex: 0n },
        l2_owner: "55".repeat(28),
        l2_value: SDKUsers.assetsToValue(withdrawalL2Value),
        l1_address: l1AddressData,
        l1_datum: "NoDatum",
      },
      signature: ["01", "02"],
      validity: "WithdrawalIsValid",
    },
  };
  const withdrawalKeyCbor = aikenSerialisedPlutusDataCbor(
    Data.to(withdrawalEvent.id, SDK.OutputReference),
  );
  const withdrawalValueCbor = aikenSerialisedPlutusDataCbor(
    Data.to(withdrawalEvent.info, SDK.WithdrawalInfo),
  );
  const { root: withdrawalsRoot, phasRoot } =
    await countedSingletonMembershipRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      withdrawalKeyCbor,
      withdrawalValueCbor,
    );
  const withdrawalMembershipProof: SDK.RawRootMembershipProof = {
    domain: SDK.ROOT_DOMAINS.withdrawals,
    root: withdrawalsRoot,
    phas_root: phasRoot,
    count: 1n,
    key: withdrawalKeyCbor,
    value: withdrawalValueCbor,
    proof: [],
  };
  const settlementDatum: SDKStateQueue.SettlementDatum = {
    deposits_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawals_root: withdrawalsRoot,
    forced_transactions_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactions_root: "77".repeat(32),
    resolution_claim: null,
  };
  const withdrawalDatumCbor = Data.to(
    {
      position: { Key: [withdrawalAssetName] },
      next: null,
      protected_until: 0n,
      payload: {
        Order: {
          facts: {
            event_id: withdrawalEvent.id,
            inclusion_time: 1n,
            structural_lovelace: 0n,
            structural_refund_key: ownerHash,
            location: {
              Inline: {
                payload: {
                  WithdrawalPayload: {
                    event: withdrawalEvent,
                    refund_address: l1AddressData,
                    refund_datum: "NoDatum",
                  },
                },
              },
            },
          },
        },
      },
    },
    SDKUsers.EventHistoryNode,
  );
  const rootDatumCbor = Data.to(
    {
      position: "Root",
      next: withdrawalAssetName,
      protected_until: 0n,
      payload: "RootContent",
    },
    SDKUsers.EventHistoryNode,
  );
  const confirmedDatum = Data.to(
    new Constr(0, [
      new Constr(0, [
        Data.from(
          Data.to(
            {
              headerHash: "01".repeat(28),
              prevHeaderHash: "00".repeat(28),
              utxoRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
              startTime: 0n,
              endTime: 100n,
              protocolVersion: 1n,
            },
            SDK.ConfirmedState,
          ),
        ),
      ]),
      new Constr(1, []),
    ]),
  );
  const published = [
    ["withdrawal spending", contracts.withdrawal.spendingScript],
    [
      "withdrawal history retirement",
      history.withdrawal.retirement.withdrawalScript,
    ],
    ["reserve spending", contracts.reserve.spendingScript],
    ["reserve observer", contracts.reserve.withdrawalScript],
  ] as const;

  const emulator = new Emulator(
    [
      operator,
      beneficiary,
      makeSeededScriptAccount({
        address: operator.address,
        assets: { lovelace: 15_000_000n },
      }),
      makeSeededScriptAccount({
        address: operator.address,
        assets: { lovelace: 16_000_000n },
      }),
      ...published.map(([name, script]) =>
        makeSeededScriptAccount({
          address: operator.address,
          assets: {
            lovelace: 3_000_000n,
            [SDKStateQueue.referenceScriptAuthUnit(
              contracts.referenceScriptAuth.policyId,
              name,
            )]: 1n,
          },
          scriptRef: script,
        }),
      ),
      makeSeededScriptAccount({
        address: hubOracleAddress,
        assets: { lovelace: 3_000_000n, [hubUnit]: 1n },
        inlineDatum: Data.to(hubDatum, SDK.HubOracleDatum),
      }),
      makeSeededScriptAccount({
        address: contracts.stateQueue.spendingScriptAddress,
        assets: {
          lovelace: 3_000_000n,
          [contracts.stateQueue.policyId +
          SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME]: 1n,
        },
        inlineDatum: confirmedDatum,
      }),
      makeSeededScriptAccount({
        address: contracts.withdrawal.spendingScriptAddress,
        assets: { lovelace: 3_000_000n, [contracts.withdrawal.policyId]: 1n },
        inlineDatum: rootDatumCbor,
      }),
      makeSeededScriptAccount({
        address: contracts.withdrawal.spendingScriptAddress,
        assets: { ...withdrawalOriginalAssets, [withdrawalUnit]: 1n },
        inlineDatum: withdrawalDatumCbor,
      }),
      makeSeededScriptAccount({
        address: contracts.settlement.spendingScriptAddress,
        assets: { lovelace: 3_000_000n, [settlementUnit]: 1n },
        inlineDatum: Data.to(settlementDatum, SDKStateQueue.SettlementDatum),
      }),
      ...reserveAssetSets.map((assets) =>
        makeSeededScriptAccount({
          address: contracts.reserve.spendingScriptAddress,
          assets,
        }),
      ),
    ],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  registerZeroRewardScript(
    emulator,
    history.withdrawal.retirement.withdrawalScript,
  );
  registerZeroRewardScript(emulator, history.withdrawal.list.withdrawalScript);
  registerZeroRewardScript(emulator, contracts.reserve.withdrawalScript);
  const lucid = await makeLucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(operator.seedPhrase);
  emulator.awaitBlock(5);

  const hubOracleRefInput = findUtxoWithUnit(
    await lucid.utxosAt(hubOracleAddress),
    hubUnit,
  );
  const settlementRefInput = findUtxoWithUnit(
    await lucid.utxosAt(contracts.settlement.spendingScriptAddress),
    settlementUnit,
  );
  const refUtxos = await lucid.utxosAt(operator.address);
  const [withdrawal] = await Effect.runPromise(
    SDKUsers.fetchWithdrawalUTxOsProgram(
      lucid,
      SDKUsers.eventHistoryDeploymentFromContracts(history.withdrawal),
    ),
  );
  const ref = (script: Parameters<typeof findReferenceScriptUtxo>[1]) =>
    findReferenceScriptUtxo(refUtxos, script);
  return {
    lucid,
    contracts,
    operator,
    beneficiary,
    withdrawal: withdrawal!,
    withdrawalMembershipProof,
    hubOracleRefInput,
    settlementRefInput,
    nowMs: emulator.now(),
    feeInput: findPureAdaUtxo(refUtxos, 15_000_000n),
    referenceScripts: {
      withdrawalSpending: ref(contracts.withdrawal.spendingScript),
      historyRetirement: ref(history.withdrawal.retirement.withdrawalScript),
      reserveSpending: ref(contracts.reserve.spendingScript),
      reserveObserver: ref(contracts.reserve.withdrawalScript),
    },
  };
};

describe("F4 & F2 emulator adversarial tests (native tokens, ConsolidateReserve, multi-output change)", () => {
  it("F4: rejects native-token and lovelace leaks in ConsolidateReserve and DirectWithdrawal", async () => {
    const tokenUnit = `${"ab".repeat(28)}746f6b`;
    const f = await setupWithdrawalAndReserveEmulator({
      reserveAssetSets: [
        { lovelace: 8_000_000n, [tokenUnit]: 50n },
        { lovelace: 8_000_000n, [tokenUnit]: 50n },
      ],
      withdrawalOriginalAssets: { lovelace: 3_000_000n },
      withdrawalL2Value: { lovelace: 5_000_000n, [tokenUnit]: 60n },
    });

    // 1. ConsolidateReserve 2->1 multi-asset compaction + adversarial mutations
    const reserves = await f.lucid.utxosAt(
      f.contracts.reserve.spendingScriptAddress,
    );
    expect(reserves).toHaveLength(2);
    const consolidated = await Effect.runPromise(
      SDKUsers.buildConsolidateReserveTxProgram(f.lucid, f.contracts, {
        hubOracleRefInput: f.hubOracleRefInput,
        feeInput: f.feeInput,
        reserveInputs: reserves,
        reserveOutputs: [{ lovelace: 16_000_000n, [tokenUnit]: 100n }],
        referenceScripts: f.referenceScripts,
      }),
    );
    const consSigned = await consolidated.tx.sign.withWallet().complete();
    const consCbor = consSigned.toCBOR();
    const consReplay = await evaluationContext(f.lucid, consCbor);
    const mutateOutputAssets = (
      cbor: string,
      fromIdx: number,
      fromAssets: Assets,
      toIdx: number,
      toAssets: Assets,
    ) => {
      const outputs = CML.Transaction.from_cbor_hex(cbor).body().outputs();
      const src = outputs.get(fromIdx);
      const dst = outputs.get(toIdx);
      src.set_amount(assetsToValue(fromAssets));
      dst.set_amount(assetsToValue(toAssets));
      return withOutputs(
        cbor,
        new Map([
          [fromIdx, src],
          [toIdx, dst],
        ]),
      );
    };

    const consOutputs = CML.Transaction.from_cbor_hex(consCbor)
      .body()
      .outputs();
    const resIdx = Number(consolidated.layout.reserveOutputIndices[0]!);
    const feeIdx = resIdx === 0 ? 1 : 0;
    const feeAda = consOutputs.get(feeIdx).amount().coin();

    // 1a. Steal 1 native token from compacted reserve output to fee change -> MUST FAIL
    expect(() =>
      consReplay.evaluate(
        mutateOutputAssets(
          consCbor,
          resIdx,
          { lovelace: 16_000_000n, [tokenUnit]: 99n },
          feeIdx,
          { lovelace: feeAda, [tokenUnit]: 1n },
        ),
      ),
    ).toThrow(/Validator returned false|EvaluationFailure|failed script/i);

    // 1b. Steal 1 lovelace from compacted reserve output to fee change -> MUST FAIL
    expect(() =>
      consReplay.evaluate(
        mutateOutputAssets(
          consCbor,
          resIdx,
          { lovelace: 15_999_999n, [tokenUnit]: 100n },
          feeIdx,
          { lovelace: feeAda + 1n },
        ),
      ),
    ).toThrow(/Validator returned false|EvaluationFailure|failed script/i);

    // Unmutated 2->1 multi-asset compaction submits cleanly!
    expect(await f.lucid.awaitTx(await consSigned.submit())).toBe(true);

    // 2. DirectWithdrawal drawing 60 native tokens + adversarial 1-token reserve leak
    const settled = await Effect.runPromise(
      SDKUsers.buildSettleWithdrawalTxProgram(f.lucid, f.contracts, {
        withdrawal: f.withdrawal,
        hubOracleRefInput: f.hubOracleRefInput,
        settlementRefInput: f.settlementRefInput,
        membershipProof: f.withdrawalMembershipProof,
        nowMs: f.nowMs,
        referenceScripts: f.referenceScripts,
      }),
    );
    const setSigned = await settled.tx.sign.withWallet().complete();
    const setCbor = setSigned.toCBOR();
    const setReplay = await evaluationContext(f.lucid, setCbor);
    const setOutputs = CML.Transaction.from_cbor_hex(setCbor).body().outputs();
    const setResIdx = Number(settled.layout.reserveOutputIndices[0]!);
    const setFeeIdx = Array.from(
      { length: setOutputs.len() },
      (_, i) => i,
    ).find(
      (i) => setOutputs.get(i).address().to_bech32() === f.operator.address,
    )!;
    const setFeeAda = setOutputs.get(setFeeIdx).amount().coin();

    // Leak 1 native token from reserve change (40 -> 39) to operator fee change -> MUST FAIL
    expect(() =>
      setReplay.evaluate(
        mutateOutputAssets(
          setCbor,
          setResIdx,
          { lovelace: 14_000_000n, [tokenUnit]: 39n },
          setFeeIdx,
          { lovelace: setFeeAda, [tokenUnit]: 1n },
        ),
      ),
    ).toThrow(/Validator returned false|EvaluationFailure|failed script/i);

    // Unmutated native-token DirectWithdrawal submits cleanly!
    expect(await f.lucid.awaitTx(await setSigned.submit())).toBe(true);
    const userUtxos = await f.lucid.utxosAt(f.beneficiary.address);
    expect(userUtxos.some((u) => (u.assets[tokenUnit] ?? 0n) === 60n)).toBe(
      true,
    );
  }, 120_000);

  it("F2: settles a withdrawal spanning 3 dense (~2.2 KB) multi-asset reserve UTxOs via split reserve change outputs", async () => {
    const r1 = makeDistinctTokens("a1", 64, 15_000_000n);
    const r2 = makeDistinctTokens("a2", 64, 15_000_000n);
    const r3 = makeDistinctTokens("a3", 64, 15_000_000n);
    const t1 = Object.keys(r1).find((u) => u !== "lovelace")!;
    const t2 = Object.keys(r2).find((u) => u !== "lovelace")!;
    const t3 = Object.keys(r3).find((u) => u !== "lovelace")!;

    const f = await setupWithdrawalAndReserveEmulator({
      reserveAssetSets: [r1, r2, r3],
      withdrawalOriginalAssets: { lovelace: 3_000_000n },
      withdrawalL2Value: {
        lovelace: 6_000_000n,
        [t1]: 1n,
        [t2]: 1n,
        [t3]: 1n,
      },
    });

    const settled = await Effect.runPromise(
      SDKUsers.buildSettleWithdrawalTxProgram(f.lucid, f.contracts, {
        withdrawal: f.withdrawal,
        hubOracleRefInput: f.hubOracleRefInput,
        settlementRefInput: f.settlementRefInput,
        membershipProof: f.withdrawalMembershipProof,
        nowMs: f.nowMs,
        referenceScripts: f.referenceScripts,
      }),
    );
    expect(settled.layout.reserveOutputIndices.length).toBeGreaterThanOrEqual(
      2,
    );
    expect(settled.layout.reserveOutputIndices.length).toBeLessThanOrEqual(3);
    const signed = await settled.tx.sign.withWallet().complete();
    expect(await f.lucid.awaitTx(await signed.submit())).toBe(true);

    const remainingReserve = await f.lucid.utxosAt(
      f.contracts.reserve.spendingScriptAddress,
    );
    expect(remainingReserve.length).toBe(
      settled.layout.reserveOutputIndices.length,
    );
    for (const u of remainingReserve) {
      expect(SDKUsers.reserveValueCborBytes(u.assets)).toBeLessThanOrEqual(
        SDK.RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES,
      );
    }
  }, 120_000);
});
