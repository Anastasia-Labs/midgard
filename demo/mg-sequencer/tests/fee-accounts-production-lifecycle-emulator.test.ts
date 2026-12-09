import "./helpers/follower-emulator-installed.js";
import "./deposit-flow-emulator-shared.js";

import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import { reconstructDaPayload } from "@al-ft/midgard-fault-proofs/test-support/transition-trace-reconstruct";
import { detectTransitionTraceFaults } from "@al-ft/midgard-fault-proofs/transition-trace/detect";
import {
  fromText,
  mintingPolicyToId,
  scriptFromNative,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect, Option, Schedule } from "effect";
import { expect, it, vi } from "vitest";

import { inspectDeploymentProgram } from "../src/commands/inspect.js";
import { runOperatorFeeAccountTeardownPhase } from "../src/commands/teardown.fee-accounts.js";
import {
  buildTransferTx,
  buildTransferTxWithMinFee,
} from "../src/commands/transfer-build-core.build-terminal-drain-tx.js";
import { DaPayloadsDB } from "../src/database/index.js";
import { l2FeeClaimFiber } from "../src/fibers/l2-fee-claim.js";
import { NodeConfig } from "../src/services/config.js";
import { Globals } from "../src/services/globals.globals.js";
import { HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS } from "../src/services/history-commit-window.js";
import { IntentJournal } from "../src/services/intent-journal.js";
import { Lucid as LucidService } from "../src/services/lucid.js";
import { MidgardContracts } from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  checkOwnL2FeeClaimReadinessProgram,
  claimOwnL2FeesProgram,
} from "../src/transactions/fee-accounts/claim-l2-fees.js";
import {
  absorbConfirmedDepositToReserveProgram,
  advanceEmulatorPastLatestBlockEndTime,
  advanceHistoryAdmissionClock,
  alignCommitSchedulerBeforeTestWorker,
  assetsToValue,
  CML,
  commitLandAndMerge,
  Data,
  Database,
  ensureSeparateCollateralUtxo,
  paymentCredentialOf,
  SDK,
  settleWithdrawalProgram,
  walletFromSeed,
} from "./deposit-flow-emulator-shared.js";
import { assertClaimL2FeesPhaseTwoMutationsRejected } from "./fee-accounts-production-lifecycle-emulator.mutations.js";
import {
  admitTransfer,
  depositorL2Utxos,
} from "./helpers/emulator-l2-transfer.js";
import {
  drainJournaledWithoutFollower,
  withoutFollowerJournal,
} from "./helpers/intent-journal.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";

const DEPOSIT_LOVELACE = 20_000_000n;
const NATIVE_TOKEN_QTY = 500n;
const TRANSFER_TWO_FEE = 50_000n;

const sumLovelace = (
  utxos: readonly { readonly assets: Record<string, bigint> }[],
) => utxos.reduce((sum, u) => sum + (u.assets.lovelace ?? 0n), 0n);

it("runs full production L2 fee collection: deposit(ADA+tokens) -> L2 txs -> CreateAndCredit -> CreditFees -> l2FeeClaimFiber -> UPLC mutation rejections -> teardown close -> exact zero-residue withdrawal", async () => {
  const h = await openProductionLifecycle();
  const { fixture, lucidService, globals, production } = h;
  const context = { fixture, lucidService, globals, production };
  const operatorLucid = fixture.operatorLucid;
  const depositorLucid = fixture.depositorLucid;
  const pair = SDK.requireEventHistoryContracts(fixture.contracts);
  const fetchFeeNodes = () =>
    Effect.runPromise(
      SDK.fetchFeeAccountNodesProgram(operatorLucid, {
        feeAccountsAddress: fixture.contracts.feeAccounts.spendingScriptAddress,
        feeAccountsPolicyId: fixture.contracts.feeAccounts.policyId,
      }),
    );
  const fetchReserve = () =>
    operatorLucid.utxosAt(fixture.contracts.reserve.spendingScriptAddress);
  const runWithRuntime = <A, E>(
    effect: Effect.Effect<
      A,
      E,
      LucidService | MidgardContracts | Globals | NodeConfig | IntentJournal
    >,
    thresholdLovelace = production.nodeConfig.FEE_CLAIM_THRESHOLD_LOVELACE,
  ) =>
    Effect.runPromise(
      effect.pipe(
        Effect.provideService(LucidService, lucidService as never),
        Effect.provideService(MidgardContracts, fixture.contracts as never),
        Effect.provideService(Globals, globals),
        Effect.provideService(NodeConfig, {
          ...production.nodeConfig,
          FEE_CLAIM_THRESHOLD_LOVELACE: thresholdLovelace,
        }),
        Effect.provideService(IntentJournal, production.journal),
      ),
    );
  const alignScheduler = async () => {
    await alignCommitSchedulerBeforeTestWorker({
      fixture,
      lucidService,
      targetEndTimeMs:
        fixture.emulator.now() + HISTORY_COMMIT_MINIMUM_FUTURE_BUFFER_MS,
    });
    await h.synchronize();
  };

  try {
    // 1. Mint real native tokens on depositor and deposit 20 ADA + 500 tokens.
    const depositorAddress = await depositorLucid.wallet().address();
    const depositorKeyHash = paymentCredentialOf(depositorAddress).hash;
    const tokenPolicy = scriptFromNative({
      type: "sig",
      keyHash: depositorKeyHash,
    });
    const tokenPolicyId = mintingPolicyToId(tokenPolicy);
    const tokenNameHex = fromText("MIDGARD_FEE_TOK");
    const nativeUnit = toUnit(tokenPolicyId, tokenNameHex);
    const l2NativeUnit = toUnit(
      deriveBridgedL1PolicyId(tokenPolicyId),
      tokenNameHex,
    );
    const mintTx = await depositorLucid
      .newTx()
      .mintAssets({ [nativeUnit]: NATIVE_TOKEN_QTY })
      .attach.MintingPolicy(tokenPolicy)
      .pay.ToAddress(depositorAddress, {
        lovelace: 25_000_000n,
        [nativeUnit]: NATIVE_TOKEN_QTY,
      })
      .complete({ localUPLCEval: true });
    expect(
      await depositorLucid.awaitTx(
        await (await mintTx.sign.withWallet().complete()).submit(),
      ),
    ).toBe(true);
    await h.synchronize();

    await advanceEmulatorPastLatestBlockEndTime(fixture);
    await ensureSeparateCollateralUtxo(depositorLucid);
    await advanceHistoryAdmissionClock(fixture, "deposit");
    await alignScheduler();
    const depositBuilt = await Effect.runPromise(
      SDK.buildUnsignedDepositTxWithMetadataProgram(
        depositorLucid,
        fixture.contracts,
        {
          l2Address: depositorAddress,
          l2Datum: null,
          lovelace: DEPOSIT_LOVELACE,
          additionalAssets: { [nativeUnit]: NATIVE_TOKEN_QTY },
          referenceScripts: fixture.referenceScripts.deposit,
        },
      ),
    );
    expect(
      await depositorLucid.awaitTx(
        await (await depositBuilt.tx.sign.withWallet().complete()).submit(),
      ),
    ).toBe(true);
    await h.synchronize();

    const deposits = await Effect.runPromise(
      SDK.fetchDepositUTxOsProgram(
        operatorLucid,
        SDK.eventHistoryDeploymentFromContracts(pair.deposit),
      ),
    );
    expect(deposits).toHaveLength(1);
    const deposit = deposits[0]!;
    await h.deployment.chain.awaitLedgerTime(
      Number(deposit.facts.inclusion_time) + 1000,
    );
    vi.setSystemTime(fixture.emulator.now());
    await h.synchronize();

    const block1 = await commitLandAndMerge(context);
    expect(block1.queuedHeader.totalFees).toBe(0n);
    const feeNodesAfterBlock1 = await fetchFeeNodes();
    expect(feeNodesAfterBlock1).toHaveLength(1);
    expect(feeNodesAfterBlock1[0]!.datum.key).toBe("Empty");

    // Absorb deposit into L1 reserve_addr (real ADA + native tokens).
    await ensureSeparateCollateralUtxo(operatorLucid);
    await h.command(
      withoutFollowerJournal(
        absorbConfirmedDepositToReserveProgram({
          eventId: deposit.idCbor.toString("hex"),
        }),
      ),
    );
    const reserveAfterDeposit = await fetchReserve();
    expect(reserveAfterDeposit).toHaveLength(1);
    expect(reserveAfterDeposit[0]!.assets).toEqual({
      lovelace: DEPOSIT_LOVELACE,
      [nativeUnit]: NATIVE_TOKEN_QTY,
    });

    // 2. Real signed L2 Transfer #1 (min-fee convergence with .env.example MIN_FEE_A=10, MIN_FEE_B=10) -> Block 2 -> CreateAndCredit.
    const l2BeforeTx1 = await depositorL2Utxos(h);
    expect(l2BeforeTx1).toHaveLength(1);
    expect(l2BeforeTx1[0]!.assets).toEqual({
      lovelace: DEPOSIT_LOVELACE,
      [l2NativeUnit]: NATIVE_TOKEN_QTY,
    });
    const depositorSigner = walletFromSeed(
      fixture.depositorAccount.seedPhrase,
      {
        network: "Preprod",
      },
    ).paymentKey;
    const tx1 = await buildTransferTxWithMinFee({
      senderAddress: depositorAddress,
      destinationAddress: depositorAddress,
      signer: depositorSigner,
      availableUtxos: l2BeforeTx1,
      requestedAssets: { lovelace: 8_000_000n },
      network: "Preprod",
      networkId: 0n,
      minFeeA: 10n,
      minFeeB: 10n,
    });
    expect(tx1.fee).toBeGreaterThan(0n);
    expect(await admitTransfer(h, tx1)).toBe("accepted");
    await advanceEmulatorPastLatestBlockEndTime(fixture);
    await alignScheduler();
    const block2 = await commitLandAndMerge({
      ...context,
      expectedL2TxIds: [tx1.txId],
    });
    expect(block2.queuedHeader.totalFees).toBe(tx1.fee);

    const feeNodesAfterBlock2 = await fetchFeeNodes();
    expect(feeNodesAfterBlock2).toHaveLength(2);
    expect(
      SDK.findFeeAccountNodeByOperator(
        feeNodesAfterBlock2,
        fixture.operatorKeyHash,
      )?.feeAccount?.accrued_lovelace,
    ).toBe(tx1.fee);

    // Verify real PostgreSQL DA payload passes transition-trace & StepFeeFault detector with 0 faults.
    const storedBlock2Da = Option.getOrThrow(
      await Effect.runPromise(
        DaPayloadsDB.retrieveByHeaderHash(
          Buffer.from(block2.queuedHeaderHash, "hex"),
        ).pipe(Effect.provide(Database.layer)),
      ),
    );
    const reconstructedBlock2 = await reconstructDaPayload({
      payloadEnvelopeCbor: storedBlock2Da[DaPayloadsDB.Columns.PAYLOAD_CBOR],
      expectedHeaderHash: block2.queuedHeaderHash,
      committedHeader: block2.queuedHeader,
    });
    expect(await detectTransitionTraceFaults(reconstructedBlock2)).toEqual([]);

    // 3. Real signed L2 Transfer #2 (spending tx1 outputs + explicit fee) -> Block 3 -> CreditFees.
    const l2BeforeTx2 = await depositorL2Utxos(h);
    expect(l2BeforeTx2.length).toBeGreaterThanOrEqual(2);
    const totalFees = tx1.fee + TRANSFER_TWO_FEE;
    const remainingAdaAfterTx2 = DEPOSIT_LOVELACE - totalFees;
    const tx2 = await buildTransferTx({
      senderAddress: depositorAddress,
      destinationAddress: depositorAddress,
      signer: depositorSigner,
      selectedInputs: l2BeforeTx2,
      requestedAssets: {
        lovelace: remainingAdaAfterTx2,
        [l2NativeUnit]: NATIVE_TOKEN_QTY,
      },
      network: "Preprod",
      networkId: 0n,
      fee: TRANSFER_TWO_FEE,
    });
    expect(tx2.fee).toBe(TRANSFER_TWO_FEE);
    expect(await admitTransfer(h, tx2)).toBe("accepted");
    await advanceEmulatorPastLatestBlockEndTime(fixture);
    await alignScheduler();
    const block3 = await commitLandAndMerge({
      ...context,
      expectedL2TxIds: [tx2.txId],
    });
    expect(block3.queuedHeader.totalFees).toBe(TRANSFER_TWO_FEE);

    expect(
      SDK.findFeeAccountNodeByOperator(
        await fetchFeeNodes(),
        fixture.operatorKeyHash,
      )?.feeAccount?.accrued_lovelace,
    ).toBe(totalFees);

    // Exact cross-L1/L2 ADA & native-token conservation before claim.
    const l2AfterTx2 = await depositorL2Utxos(h);
    expect(l2AfterTx2).toHaveLength(1);
    expect(l2AfterTx2[0]!.assets).toEqual({
      lovelace: remainingAdaAfterTx2,
      [l2NativeUnit]: NATIVE_TOKEN_QTY,
    });
    expect(DEPOSIT_LOVELACE - l2AfterTx2[0]!.assets.lovelace!).toBe(totalFees);

    const inspectBeforeClaim = await runWithRuntime(inspectDeploymentProgram());
    expect(inspectBeforeClaim.feeAccounts.accounts).toHaveLength(1);
    expect(inspectBeforeClaim.feeAccounts.accounts[0]!.accruedLovelace).toBe(
      totalFees.toString(),
    );

    // 4. Real l2FeeClaimFiber: skip above threshold, submit at threshold, guard in-flight, reject UPLC mutants.
    drainJournaledWithoutFollower();
    await ensureSeparateCollateralUtxo(operatorLucid);
    const operatorAdaBeforeClaim = sumLovelace(
      await operatorLucid.utxosAt(lucidService.operatorMainAddress),
    );

    await runWithRuntime(l2FeeClaimFiber(Schedule.recurs(0)), totalFees + 1n);
    expect(
      drainJournaledWithoutFollower().filter(
        ({ intent }) =>
          intent.kind === "journaled" && intent.family === "claim_l2_fees",
      ),
    ).toHaveLength(0);

    await runWithRuntime(l2FeeClaimFiber(Schedule.recurs(0)), totalFees);
    const recordedClaims = drainJournaledWithoutFollower().filter(
      ({ intent }) =>
        intent.kind === "journaled" && intent.family === "claim_l2_fees",
    );
    expect(recordedClaims).toHaveLength(1);
    const claimRecord = recordedClaims[0]!;

    // While claim_l2_fees is unconfirmed in IntentJournalLive, readiness & direct claim both back off.
    expect(
      await runWithRuntime(checkOwnL2FeeClaimReadinessProgram(1n)),
    ).toEqual({ status: "not_due" });
    expect(await runWithRuntime(claimOwnL2FeesProgram())).toEqual({
      status: "skipped_in_flight",
      operatorKeyHash: fixture.operatorKeyHash,
      accruedLovelace: totalFees.toString(),
    });

    // Real Phase-2 UPLC economic mutation rejections on the actual signed ClaimL2Fees CBOR.
    const claimFee = await assertClaimL2FeesPhaseTwoMutationsRejected({
      lucid: operatorLucid,
      signedTxCbor: claimRecord.signedTxCbor,
      reserveAddress: fixture.contracts.reserve.spendingScriptAddress,
      feeAccountsAddress: fixture.contracts.feeAccounts.spendingScriptAddress,
      operatorAddress: lucidService.operatorMainAddress,
      operatorKeyHash: fixture.operatorKeyHash,
      nativeUnit,
    });

    // Confirm the real ClaimL2Fees transaction on L1 and sync follower.
    expect(await operatorLucid.awaitTx(claimRecord.txHash)).toBe(true);
    await h.synchronize();

    expect(
      SDK.findFeeAccountNodeByOperator(
        await fetchFeeNodes(),
        fixture.operatorKeyHash,
      )?.feeAccount?.accrued_lovelace,
    ).toBe(0n);

    const reserveAfterClaim = await fetchReserve();
    expect(reserveAfterClaim).toHaveLength(1);
    expect(reserveAfterClaim[0]!.assets).toEqual({
      lovelace: remainingAdaAfterTx2,
      [nativeUnit]: NATIVE_TOKEN_QTY,
    });

    const operatorAdaAfterClaim = sumLovelace(
      await operatorLucid.utxosAt(lucidService.operatorMainAddress),
    );
    expect(operatorAdaAfterClaim - operatorAdaBeforeClaim).toBe(
      totalFees - claimFee,
    );

    const inspectAfterClaim = await runWithRuntime(inspectDeploymentProgram());
    expect(inspectAfterClaim.feeAccounts.accounts).toHaveLength(1);
    expect(inspectAfterClaim.feeAccounts.accounts[0]!.accruedLovelace).toBe(
      "0",
    );

    // 5. Real teardown Phase 3b closes the empty fee account via IntentJournalLive.
    const teardownResult = await runWithRuntime(
      runOperatorFeeAccountTeardownPhase({
        ownFeeAccount: inspectAfterClaim.feeAccounts.accounts[0],
        execute: true,
      }),
    );
    expect(teardownResult.status).toBe("executed");
    expect(teardownResult.txHashes).toHaveLength(1);
    await h.synchronize();

    const feeNodesAfterClose = await fetchFeeNodes();
    expect(feeNodesAfterClose).toHaveLength(1);
    expect(feeNodesAfterClose[0]!.datum.key).toBe("Empty");
    expect(feeNodesAfterClose[0]!.datum.next).toBe("Empty");

    const inspectAfterClose = await runWithRuntime(inspectDeploymentProgram());
    expect(inspectAfterClose.feeAccounts.accounts).toEqual([]);

    // 6. Final 1:1 solvency proof: withdraw remaining L2 UTxO -> reserve retains only withdrawal order's min-ADA offset & 0 tokens.
    const finalTarget = l2AfterTx2[0]!;
    const depositorAddrData = await Effect.runPromise(
      SDK.addressDataFromBech32(depositorAddress),
    );
    const withdrawalBody: SDK.WithdrawalBody = {
      l2_outref: {
        transactionId: finalTarget.txHash,
        outputIndex: BigInt(finalTarget.outputIndex),
      },
      l2_owner: depositorKeyHash,
      l2_value: assetsToValue({
        lovelace: remainingAdaAfterTx2,
        [nativeUnit]: NATIVE_TOKEN_QTY,
      }),
      l1_address: depositorAddrData,
      l1_datum: "NoDatum",
    };
    const withdrawalBodyCbor = Data.to(withdrawalBody, SDK.WithdrawalBody);
    const depositorKey = CML.PrivateKey.from_bech32(
      walletFromSeed(fixture.depositorAccount.seedPhrase, {
        network: "Preprod",
      }).paymentKey,
    );
    await ensureSeparateCollateralUtxo(depositorLucid);
    await advanceHistoryAdmissionClock(fixture, "withdrawal");
    await alignScheduler();
    const withdrawalBuilt = await Effect.runPromise(
      SDK.buildUnsignedWithdrawalTxWithMetadataProgram(
        depositorLucid,
        fixture.contracts,
        {
          bodyCbor: withdrawalBodyCbor,
          signature: SDK.signWithdrawalBodyCbor(
            depositorKey,
            withdrawalBodyCbor,
          ),
          refundAddress: depositorAddrData,
          refundDatum: "NoDatum",
          referenceScripts: fixture.referenceScripts.withdrawal,
        },
      ),
    );
    expect(
      await depositorLucid.awaitTx(
        await (await withdrawalBuilt.tx.sign.withWallet().complete()).submit(),
      ),
    ).toBe(true);
    await h.synchronize();

    const withdrawals = await Effect.runPromise(
      SDK.fetchWithdrawalUTxOsProgram(
        operatorLucid,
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

    await commitLandAndMerge(context);
    await ensureSeparateCollateralUtxo(operatorLucid);
    await h.command(
      withoutFollowerJournal(
        settleWithdrawalProgram({
          eventId: withdrawal.idCbor.toString("hex"),
        }),
      ),
    );
    const reserveAfterFinalWithdrawal = await fetchReserve();
    expect(reserveAfterFinalWithdrawal).toHaveLength(1);
    expect(reserveAfterFinalWithdrawal[0]!.assets).toEqual(
      withdrawal.originalAssets,
    );
    const depositorTokensAfterWithdrawal = (
      await depositorLucid.utxosAt(depositorAddress)
    ).reduce((sum, u) => sum + (u.assets[nativeUnit] ?? 0n), 0n);
    expect(depositorTokensAfterWithdrawal).toBe(NATIVE_TOKEN_QTY);
  } finally {
    await h.close();
  }
}, 900_000);
