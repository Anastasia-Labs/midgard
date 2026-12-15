import "./helpers/follower-emulator-installed.js";
import "./deposit-flow-emulator-shared.js";

import {
  aikenSerialisedPlutusDataCborPreservingMapOrder as ordered,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { coreToTxOutput } from "@lucid-evolution/lucid";
import { expect, it, vi } from "vitest";

import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../src/services/history-commit-window.js";
import {
  absorbConfirmedDepositToReserveProgram,
  advanceEmulatorPastLatestBlockEndTime,
  advanceHistoryAdmissionClock,
  alignCommitSchedulerBeforeTestWorker,
  assetsToValue,
  CML,
  commitLandAndMerge,
  Data,
  Effect,
  ensureSeparateCollateralUtxo,
  expectedAuthenticatedEventRoot,
  paymentCredentialOf,
  resolveEventSettlementProofProgram,
  SDK,
  utxosProgram,
  walletFromSeed,
} from "./deposit-flow-emulator-shared.js";
import { withoutFollowerJournal } from "./helpers/intent-journal.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";
import {
  findRedeemerDataCbor,
  getRedeemerPointersInContextOrder,
} from "./helpers/redeemer-inspection.js";
import {
  evaluationContext,
  outputValue,
  withOutputs,
  withRedeemer,
} from "./reserve-payout-economic-acceptance-emulator.evaluation-context.js";

/** Real owner-backed settlement establishes direct withdrawal authority. Mutants
 * are evaluated only; their unchanged signatures/integrity hashes do not
 * constitute ledger-valid transactions, and none are submitted to the emulator. */
it("enforces reserve accounting and exact direct-withdrawal payout economics on a real settled withdrawal", async () => {
  const h = await openProductionLifecycle();
  const { fixture, lucidService, globals, production } = h;
  const context = { fixture, lucidService, globals, production };
  const lucid = fixture.operatorLucid;
  const owner = fixture.depositorLucid;
  const pair = SDK.requireEventHistoryContracts(fixture.contracts);
  const failures: Record<string, unknown>[] = [];
  const rawDestinationDatum = "a3020a010b020c";
  const align = async () => {
    await alignCommitSchedulerBeforeTestWorker({
      fixture,
      lucidService,
      targetEndTimeMs:
        fixture.emulator.now() + HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
    });
    await h.synchronize();
  };
  const reject = (
    replay: Awaited<ReturnType<typeof evaluationContext>>,
    label: string,
    mutatedCbor: string,
  ) => {
    const originalBody = CML.Transaction.from_cbor_hex(
      replay.evidence.signedCbor,
    ).body();
    const mutatedBody = CML.Transaction.from_cbor_hex(mutatedCbor).body();
    const inputBytes = (inputs: CML.TransactionInputList | undefined) =>
      inputs === undefined
        ? undefined
        : Array.from({ length: inputs.len() }, (_, index) =>
            inputs.get(index).to_cbor_hex(),
          );
    expect(inputBytes(mutatedBody.inputs())).toEqual(
      inputBytes(originalBody.inputs()),
    );
    expect(inputBytes(mutatedBody.reference_inputs())).toEqual(
      inputBytes(originalBody.reference_inputs()),
    );
    expect(mutatedBody.fee()).toBe(originalBody.fee());
    expect(outputValue(mutatedCbor)).toEqual(
      outputValue(replay.evidence.signedCbor),
    );
    let failure: unknown;
    try {
      replay.evaluate(mutatedCbor);
    } catch (error) {
      failure = error;
    }
    expect(
      failure,
      `${label} must fail actual phase-two evaluation`,
    ).toBeDefined();
    const message = String(failure);
    failures.push({ label, mutatedCbor, error: message });
    expect(message).toMatch(
      /(?:Validator returned false|EvaluationFailure|failed script execution)/i,
    );
    expect(message).toMatch(/(?:Reward|Withdraw)[[(: ]+\d+[\]): ,]/i);
  };
  try {
    await advanceEmulatorPastLatestBlockEndTime(fixture);
    await ensureSeparateCollateralUtxo(owner);
    await advanceHistoryAdmissionClock(fixture, "deposit");
    await align();
    const ownerAddress = await owner.wallet().address();
    const depositTx = await Effect.runPromise(
      SDK.buildUnsignedDepositTxWithMetadataProgram(owner, fixture.contracts, {
        l2Address: ownerAddress,
        l2Datum: null,
        lovelace: 12_000_000n,
        additionalAssets: {},
        referenceScripts: fixture.referenceScripts.deposit,
      }),
    );
    const depositSigned = await depositTx.tx.sign.withWallet().complete();
    expect(await owner.awaitTx(await depositSigned.submit())).toBe(true);
    await h.synchronize();
    const deposits = await Effect.runPromise(
      SDK.fetchDepositUTxOsProgram(
        lucid,
        SDK.eventHistoryDeploymentFromContracts(pair.deposit),
      ),
    );
    expect(deposits).toHaveLength(1);
    const deposit = deposits[0]!;
    expect(deposit.originalAssets).toEqual({ lovelace: 12_000_000n });
    await h.deployment.chain.awaitLedgerTime(
      Number(deposit.facts.inclusion_time) + 1000,
    );
    vi.setSystemTime(fixture.emulator.now());
    await h.synchronize();
    const depositBlock = await commitLandAndMerge(context);
    expect(depositBlock.queuedHeader.depositsRoot).toBe(
      await expectedAuthenticatedEventRoot(SDK.ROOT_DOMAINS.deposits, [
        { key: deposit.idCbor, value: deposit.infoCbor },
      ]),
    );
    await ensureSeparateCollateralUtxo(lucid);
    await h.command(
      withoutFollowerJournal(
        absorbConfirmedDepositToReserveProgram({
          eventId: deposit.idCbor.toString("hex"),
        }),
      ),
    );
    const reserves = await lucid.utxosAt(
      fixture.contracts.reserve.spendingScriptAddress,
    );
    expect(reserves).toHaveLength(1);
    const reserve = reserves[0]!;
    expect(reserve.assets).toEqual(deposit.originalAssets);
    const l2 = await h.command(utxosProgram(ownerAddress));
    expect(l2.utxoCount).toBe(1);
    const target = l2.utxos[0]!;
    const ownerAddressData = await Effect.runPromise(
      SDK.addressDataFromBech32(ownerAddress),
    );
    const body: SDK.WithdrawalBody = {
      l2_outref: {
        transactionId: target.txHash,
        outputIndex: BigInt(target.outputIndex),
      },
      l2_owner: paymentCredentialOf(ownerAddress).hash,
      l2_value: assetsToValue(deposit.originalAssets),
      l1_address: ownerAddressData,
      l1_datum: { InlineDatum: { data: 0n } },
    };
    const bodyCbor = ordered(
      replacePlutusConstrFieldCbor(
        Data.to(body, SDK.WithdrawalBody),
        [4, 0],
        rawDestinationDatum,
      ),
    );
    const key = CML.PrivateKey.from_bech32(
      walletFromSeed(fixture.depositorAccount.seedPhrase, {
        network: "Preprod",
      }).paymentKey,
    );
    await ensureSeparateCollateralUtxo(owner);
    await advanceHistoryAdmissionClock(fixture, "withdrawal");
    await align();
    const withdrawalTx = await Effect.runPromise(
      SDK.buildUnsignedWithdrawalTxWithMetadataProgram(
        owner,
        fixture.contracts,
        {
          bodyCbor,
          signature: SDK.signWithdrawalBodyCbor(key, bodyCbor),
          refundAddress: ownerAddressData,
          refundDatum: "NoDatum",
          referenceScripts: fixture.referenceScripts.withdrawal,
        },
      ),
    );
    const withdrawalSigned = await withdrawalTx.tx.sign.withWallet().complete();
    expect(await owner.awaitTx(await withdrawalSigned.submit())).toBe(true);
    await h.synchronize();
    const withdrawals = await Effect.runPromise(
      SDK.fetchWithdrawalUTxOsProgram(
        lucid,
        SDK.eventHistoryDeploymentFromContracts(pair.withdrawal),
      ),
    );
    expect(withdrawals).toHaveLength(1);
    const withdrawal = withdrawals[0]!;
    await h.deployment.chain.awaitLedgerTime(
      Number(withdrawal.facts.inclusion_time) + 1000,
    );
    vi.setSystemTime(fixture.emulator.now());
    await h.synchronize();
    const withdrawalBlock = await commitLandAndMerge(context);
    const resolution = await h.command(
      resolveEventSettlementProofProgram({
        kind: "withdrawal",
        eventId: withdrawal.idCbor,
      }),
    );
    expect(resolution.kind).toBe("withdrawal");
    if (resolution.kind !== "withdrawal")
      throw new Error("Expected withdrawal settlement");
    expect(resolution.validity).toBe("WithdrawalIsValid");
    expect(resolution.confirmedStateRefInput).toEqual(
      withdrawalBlock.confirmedStateUtxo,
    );
    expect(resolution.root).toBe(
      await expectedAuthenticatedEventRoot(SDK.ROOT_DOMAINS.withdrawals, [
        { key: withdrawal.idCbor, value: withdrawal.infoCbor },
      ]),
    );
    expect((await h.command(utxosProgram(ownerAddress))).utxoCount).toBe(0);

    await ensureSeparateCollateralUtxo(lucid);
    const settled = await Effect.runPromise(
      SDK.buildSettleWithdrawalTxProgram(lucid, fixture.contracts, {
        withdrawal,
        confirmedRefInput: resolution.confirmedStateRefInput,
        blockProof: resolution.blockProof,
        membershipProof: resolution.proof,
        referenceScriptsAddress: fixture.referenceScriptsAccount.address,
        nowMs: fixture.emulator.now(),
      }),
    );
    const settledSigned = await settled.tx.sign.withWallet().complete();
    const settledCbor = settledSigned.toCBOR();
    const replay = await evaluationContext(lucid, settledCbor);
    const settledTx = CML.Transaction.from_cbor_hex(settledCbor);
    const settledBody = settledTx.body();
    const paymentIndex = Number(settled.layout.fundsOutputIndices[0]!);
    const reserveChangeIndex = Number(settled.layout.reserveOutputIndices[0]!);
    const payment = settledBody.outputs().get(paymentIndex);
    const paid = coreToTxOutput(payment);
    expect(paid.address).toBe(ownerAddress);
    expect(paid.assets).toEqual(deposit.originalAssets);
    expect(ordered(paid.datum!)).toBe(ordered(rawDestinationDatum));

    const operatorAddress = await lucid.wallet().address();
    const feeChangeIndex = Array.from(
      { length: settledBody.outputs().len() },
      (_, i) => i,
    ).find(
      (i) =>
        i !== paymentIndex &&
        i !== reserveChangeIndex &&
        coreToTxOutput(settledBody.outputs().get(i)).address ===
          operatorAddress,
    );
    if (feeChangeIndex === undefined)
      throw new Error("Missing ordinary fee change");

    const moveLovelace = (
      cbor: string,
      sourceIndex: number,
      destinationIndex: number,
      quantity: bigint,
    ) => {
      const outputs = CML.Transaction.from_cbor_hex(cbor).body().outputs();
      const source = outputs.get(sourceIndex);
      const destination = outputs.get(destinationIndex);
      const sourceValue = source.amount();
      const destinationValue = destination.amount();
      expect(sourceValue.coin()).toBeGreaterThan(quantity);
      source.set_amount(
        CML.Value.new(sourceValue.coin() - quantity, sourceValue.multi_asset()),
      );
      destination.set_amount(
        CML.Value.new(
          destinationValue.coin() + quantity,
          destinationValue.multi_asset(),
        ),
      );
      const mutated = withOutputs(
        cbor,
        new Map([
          [sourceIndex, source],
          [destinationIndex, destination],
        ]),
      );
      expect(outputValue(mutated)).toEqual(outputValue(cbor));
      return mutated;
    };

    // 1. Recipient underpayment
    reject(
      replay,
      "direct-withdrawal-underpayment",
      moveLovelace(settledCbor, paymentIndex, feeChangeIndex, 1_000_000n),
    );
    // 2. Wrong recipient address
    const wrongAddress = CML.TransactionOutput.from_cbor_hex(
      payment.to_cbor_hex(),
    );
    wrongAddress.set_address(CML.Address.from_bech32(operatorAddress));
    reject(
      replay,
      "direct-withdrawal-wrong-address",
      withOutputs(settledCbor, new Map([[paymentIndex, wrongAddress]])),
    );
    // 3. Wrong raw inline datum
    const wrongDatum = CML.TransactionOutput.new(
      payment.address(),
      payment.amount(),
      CML.DatumOption.new_datum(CML.PlutusData.from_cbor_hex("a3020a010b020d")),
    );
    reject(
      replay,
      "direct-withdrawal-wrong-raw-datum",
      withOutputs(settledCbor, new Map([[paymentIndex, wrongDatum]])),
    );
    // 4. Reserve drain (short-change reserve output to operator fee change)
    reject(
      replay,
      "direct-withdrawal-reserve-drain",
      moveLovelace(settledCbor, reserveChangeIndex, feeChangeIndex, 1_000_000n),
    );
    // 5. Inflated authorized_deficit in reserve_observer redeemer
    const observerPointer =
      getRedeemerPointersInContextOrder(settledTx)[
        Number(settled.layout.reserveObserverWithdrawalRedeemerIndex!)
      ]!;
    const observerCbor = findRedeemerDataCbor(settledTx, observerPointer);
    if (observerCbor === undefined)
      throw new Error("Missing reserve observer redeemer");
    const observerRedeemer = Data.from(
      observerCbor,
      SDK.ReserveObserverRedeemer,
    );
    if (!("DirectWithdrawal" in observerRedeemer))
      throw new Error("Expected DirectWithdrawal redeemer");
    const inflatedObserver = withRedeemer(
      settledCbor,
      observerPointer.index,
      Data.to(
        {
          DirectWithdrawal: {
            ...observerRedeemer.DirectWithdrawal,
            authorized_deficit: assetsToValue({
              lovelace: 12_000_000n,
            }),
          },
        },
        SDK.ReserveObserverRedeemer,
      ),
      CML.RedeemerTag.Reward,
    );
    reject(replay, "direct-withdrawal-inflated-deficit", inflatedObserver);

    // Original transaction still succeeds cleanly on chain.
    expect(await lucid.utxosByOutRef([withdrawal.utxo, reserve])).toHaveLength(
      2,
    );
    const settledHash = await settledSigned.submit();
    expect(await lucid.awaitTx(settledHash)).toBe(true);
    await h.synchronize();
    const terminalOutputs = await lucid.utxosByOutRef([
      { txHash: settledHash, outputIndex: paymentIndex },
    ]);
    expect(terminalOutputs).toHaveLength(1);
    expect(terminalOutputs[0]!.address).toBe(ownerAddress);
    expect(terminalOutputs[0]!.assets).toEqual(deposit.originalAssets);
    expect(ordered(terminalOutputs[0]!.datum!)).toBe(
      ordered(rawDestinationDatum),
    );
    expect(await lucid.utxosByOutRef([withdrawal.utxo])).toHaveLength(0);
    const receipts = h.receipts.filter(
      ({ transaction }) => transaction.txHash === settledHash,
    );
    expect(receipts).toHaveLength(1);
    expect(receipts[0]!.signedCbor).toBe(settledCbor);
    expect(failures).toHaveLength(5);
  } finally {
    try {
      await h.close();
    } finally {
      vi.useRealTimers();
    }
  }
});
