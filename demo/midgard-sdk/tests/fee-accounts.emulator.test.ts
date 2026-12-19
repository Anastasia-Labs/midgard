import {
  Emulator,
  fromText,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  buildClaimL2FeesTxProgram,
  buildCloseEmptyFeeAccountTxProgram,
  buildMergeToConfirmedStateTxProgram,
  buildMmrAppendWitness,
  computeMmrRoot,
  CORRECTION_LOCK_ASSET_NAME,
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  fetchFeeAccountNodesProgram,
  findFeeAccountNodeByOperator,
  findFeeAccountRemoveAnchor,
  GENESIS_HEADER_HASH,
  getConfirmedStateFromStateQueueDatum,
  hashBlockHeader,
  type Header as HeaderType,
  MATURITY_DURATION_MS,
  type MidgardValidators,
  resolveMergeFeeCreditPlan,
  selectReserveInputsForL2FeeClaim,
  STATE_QUEUE_ROOT_ASSET_NAME,
  utxoToStateQueueUTxO,
} from "../src/index.js";
import {
  buildTestContracts,
  buildTransactionsRoot,
  commitBlockSlot,
  emulatorL1SlotConfig,
  TWO_TRANSACTION_HEADER_COMMITMENTS,
} from "./state-queue.build-test-contracts.js";
import {
  alwaysSucceedsBlueprintPath,
  EMULATOR_PROTOCOL_PARAMETERS,
  readBlueprint,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";
import { submitCommitHeaderTx } from "./state-queue.submit-commit-header-tx.js";
import { submitSetupTx } from "./state-queue.submit-setup-tx.js";

describe("fee_accounts Plutus V3 emulator lifecycle", () => {
  it("runs Init -> CreateAndCredit -> CreditFees -> ClaimL2Fees (preserving native tokens) -> CloseEmptyAccount", async () => {
    const realBlueprint = readBlueprint(realBlueprintPath);
    const alwaysBlueprint = readBlueprint(alwaysSucceedsBlueprintPath);
    const funder = generateEmulatorAccount({ lovelace: 200_000_000_000n });
    const emulator = new Emulator([funder], EMULATOR_PROTOCOL_PARAMETERS);
    const lucid = await Lucid(emulator, "Custom");
    lucid.selectWallet.fromSeed(funder.seedPhrase);

    const funderAddress = await lucid.wallet().address();
    const paymentCredential =
      getAddressDetails(funderAddress).paymentCredential;
    if (paymentCredential === undefined || paymentCredential.type !== "Key") {
      throw new Error("Expected emulator wallet payment key hash");
    }
    const operator = paymentCredential.hash;
    const contracts = await buildTestContracts(
      realBlueprint,
      alwaysBlueprint,
      emulatorL1SlotConfig(lucid),
      operator,
    );

    emulator.awaitSlot(1);
    const initValidFrom = BigInt(emulator.now());
    const initValidTo = initValidFrom + 120_000n;
    const genesisTime = initValidTo - 1n;
    const nonceUtxo = (await lucid.wallet().getUtxos())[0];
    if (nonceUtxo === undefined) {
      throw new Error("Expected setup nonce UTxO");
    }

    const setup = await submitSetupTx({
      lucid,
      contracts,
      nonceUtxo,
      operator,
      schedulerStartTime: genesisTime,
      stateQueueGenesisTime: genesisTime,
      initValidFrom,
      initValidTo,
      fraudulentHeaderHash: GENESIS_HEADER_HASH,
    });

    // Fund L1 reserve_addr with a clean UTxO holding 50 ADA + 100 native
    // tokens so ClaimL2Fees must preserve 100% of native tokens on change.
    const nativeTokenUnit = toUnit(
      contracts.fraudProof.policyId,
      fromText("MIDGARD_TEST_TOKEN"),
    );
    const fundReserveTx = await lucid
      .newTx()
      .mintAssets({ [nativeTokenUnit]: 100n }, "d87980")
      .attach.MintingPolicy(contracts.fraudProof.mintingScript)
      .pay.ToAddress(contracts.reserve.spendingScriptAddress, {
        lovelace: 50_000_000n,
        [nativeTokenUnit]: 100n,
      })
      .complete({ localUPLCEval: true });
    await lucid.awaitTx(
      await (await fundReserveTx.sign.withWallet().complete()).submit(),
    );

    const mergeContracts = {
      ...contracts,
      stateQueue: {
        ...contracts.stateQueue,
        yields: {
          commit: {
            withdrawalScript: contracts.commitYield.spendingScript,
            withdrawalScriptCBOR: contracts.commitYield.spendingScriptCBOR,
            withdrawalScriptHash: contracts.commitYield.spendingScriptHash,
          },
          merge: {
            withdrawalScript: contracts.mergeYield.spendingScript,
            withdrawalScriptCBOR: contracts.mergeYield.spendingScriptCBOR,
            withdrawalScriptHash: contracts.mergeYield.spendingScriptHash,
          },
          fraudRemoval: {
            withdrawalScript: contracts.fraudRemovalYield.spendingScript,
            withdrawalScriptCBOR:
              contracts.fraudRemovalYield.spendingScriptCBOR,
            withdrawalScriptHash:
              contracts.fraudRemovalYield.spendingScriptHash,
          },
          unavailableTimeout: {
            withdrawalScript: contracts.mergeYield.spendingScript,
            withdrawalScriptCBOR: contracts.mergeYield.spendingScriptCBOR,
            withdrawalScriptHash: contracts.mergeYield.spendingScriptHash,
          },
        },
      },
    } as unknown as MidgardValidators;
    const stateQueueFetchConfig = {
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    };
    const feeAccountsFetchConfig = {
      feeAccountsAddress: contracts.feeAccounts.spendingScriptAddress,
      feeAccountsPolicyId: contracts.feeAccounts.policyId,
    };
    const rootUnit = toUnit(
      contracts.stateQueue.policyId,
      STATE_QUEUE_ROOT_ASSET_NAME,
    );
    const fetchRoot = async () => {
      const [utxo] = await lucid.utxosAtWithUnit(
        contracts.stateQueue.spendingScriptAddress,
        rootUnit,
      );
      if (utxo === undefined) throw new Error("Missing state_queue root");
      return Effect.runPromise(
        utxoToStateQueueUTxO(utxo, contracts.stateQueue.policyId),
      );
    };

    // --- Block 1: 15 ADA totalFees -> lazy CreateAndCredit ---
    const transactionsRoot = await buildTransactionsRoot();
    const header1EndTime = genesisTime + 1_000n;
    const header1: HeaderType = {
      prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
      utxosRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
      ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
      ...TWO_TRANSACTION_HEADER_COMMITMENTS,
      transactionsRoot,
      depositsRoot: EMPTY_MERKLE_TREE_ROOT,
      startTime: genesisTime,
      endTime: header1EndTime,
      blockSlot: commitBlockSlot(lucid, header1EndTime),
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      totalFees: 15_000_000n,
      prevHeaderHash: GENESIS_HEADER_HASH,
      operatorVkey: operator,
      protocolVersion: 1n,
    };
    const header1Hash = await Effect.runPromise(hashBlockHeader(header1));
    const root0 = await fetchRoot();
    const commit1 = await submitCommitHeaderTx({
      emulator,
      lucid,
      contracts,
      anchor: root0,
      header: header1,
      scheduler: setup.scheduler,
      correctionLock: setup.correctionLock,
      commitYield: setup.commitYield,
      activeOperatorRefInput: setup.activeOperatorRefInput,
    });

    // --- Block 2 (same active shift, 12 ADA fees and a withdrawal) ---
    const header2StartTime = header1EndTime;
    const header2EndTime = header1EndTime + 2_000n;
    const header2: HeaderType = {
      ...header1,
      startTime: header2StartTime,
      endTime: header2EndTime,
      blockSlot: commitBlockSlot(lucid, header2EndTime),
      totalFees: 12_000_000n,
      withdrawalsRoot: "12".repeat(32),
      withdrawalCount: 1n,
      totalEventCount: 3n,
      transitionStepCount: 3n,
      prevHeaderHash: header1Hash,
    };
    const commit2 = await submitCommitHeaderTx({
      emulator,
      lucid,
      contracts,
      anchor: commit1.block,
      header: header2,
      scheduler: setup.scheduler,
      correctionLock: setup.correctionLock,
      commitYield: setup.commitYield,
      activeOperatorRefInput: setup.activeOperatorRefInput,
    });

    const header3EndTime = header2EndTime + 2_000n;
    const header3: HeaderType = {
      ...header2,
      prevHeaderHash: await Effect.runPromise(hashBlockHeader(header2)),
      startTime: header2EndTime,
      endTime: header3EndTime,
      blockSlot: commitBlockSlot(lucid, header3EndTime),
      totalFees: 8_000_000n,
      withdrawalsRoot: "34".repeat(32),
    };
    const commit3 = await submitCommitHeaderTx({
      emulator,
      lucid,
      contracts,
      anchor: commit2.block,
      header: header3,
      scheduler: setup.scheduler,
      correctionLock: setup.correctionLock,
      commitYield: setup.commitYield,
      activeOperatorRefInput: setup.activeOperatorRefInput,
    });
    const targetMs = Number(header3EndTime + MATURITY_DURATION_MS) + 10_000;
    const deltaSlots = Math.max(
      1,
      Math.ceil((targetMs - emulator.now()) / 1_000),
    );
    emulator.awaitSlot(deltaSlots);

    // Re-fetch live Block 1 UTxO (its link was updated when Block 2 committed).
    const stateQueueAfterCommits = await lucid.utxosAt(
      contracts.stateQueue.spendingScriptAddress,
    );
    const liveBlock1Utxo = stateQueueAfterCommits.find(
      (u) =>
        (u.assets[
          toUnit(contracts.stateQueue.policyId, commit1.block.assetName)
        ] ?? 0n) === 1n,
    );
    if (liveBlock1Utxo === undefined) {
      throw new Error("Missing live Block 1 UTxO after Block 2 commit");
    }
    const liveBlock1 = await Effect.runPromise(
      utxoToStateQueueUTxO(liveBlock1Utxo, contracts.stateQueue.policyId),
    );

    // --- Merge Block 1: lazy CreateAndCredit (0 -> 15 ADA) ---
    const feeNodesBeforeMerge1 = await Effect.runPromise(
      fetchFeeAccountNodesProgram(lucid, feeAccountsFetchConfig),
    );
    const plan1 = await Effect.runPromise(
      resolveMergeFeeCreditPlan(feeNodesBeforeMerge1, operator),
    );
    expect(plan1.kind).toBe("create-and-credit");

    const merge1 = await Effect.runPromise(
      buildMergeToConfirmedStateTxProgram({
        lucid,
        fetchConfig: stateQueueFetchConfig,
        contracts: mergeContracts,
        confirmedUTxO: await fetchRoot(),
        blocks: [liveBlock1],
        validFrom: emulator.now(),
        correctionLockRefInput: {
          utxo: setup.correctionLock,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        stateQueueMergeYieldRefInput: setup.mergeYield,
        feeCredits: new Map([[operator, plan1]]),
        producerSigners: [operator],
      }),
    );
    await lucid.awaitTx(
      await (await merge1.tx.sign.withWallet().complete()).submit(),
    );

    const feeNodesAfterMerge1 = await Effect.runPromise(
      fetchFeeAccountNodesProgram(lucid, feeAccountsFetchConfig),
    );
    const accountAfterMerge1 = findFeeAccountNodeByOperator(
      feeNodesAfterMerge1,
      operator,
    );
    expect(accountAfterMerge1?.feeAccount?.accrued_lovelace).toBe(15_000_000n);

    // Both fees enter one account update. Both events enter the same MMR.
    const liveBlock2 = await Effect.runPromise(
      utxoToStateQueueUTxO(
        stateQueueAfterCommits.find(
          (u) =>
            u.assets[
              toUnit(contracts.stateQueue.policyId, commit2.block.assetName)
            ] === 1n,
        )!,
        contracts.stateQueue.policyId,
      ),
    );
    const plan2 = await Effect.runPromise(
      resolveMergeFeeCreditPlan(feeNodesAfterMerge1, operator),
    );
    expect(plan2.kind).toBe("credit-existing");

    const merge2 = await Effect.runPromise(
      buildMergeToConfirmedStateTxProgram({
        lucid,
        fetchConfig: stateQueueFetchConfig,
        contracts: mergeContracts,
        confirmedUTxO: await fetchRoot(),
        blocks: [liveBlock2, commit3.block],
        mmrAppendWitness: buildMmrAppendWitness([]),
        validFrom: emulator.now(),
        correctionLockRefInput: {
          utxo: setup.correctionLock,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        stateQueueMergeYieldRefInput: setup.mergeYield,
        feeCredits: new Map([[operator, plan2]]),
        producerSigners: [operator],
      }),
    );
    await lucid.awaitTx(
      await (await merge2.tx.sign.withWallet().complete()).submit(),
    );

    const { data: confirmed } = await Effect.runPromise(
      getConfirmedStateFromStateQueueDatum((await fetchRoot()).datum),
    );
    expect(confirmed.eventBlocksCount).toBe(2n);
    expect(confirmed.mmrRoot).toBe(computeMmrRoot([header2, header3]));
    expect(confirmed.prevHeaderHash).toBe(header3.prevHeaderHash);
    const feeNodesAfterMerge2 = await Effect.runPromise(
      fetchFeeAccountNodesProgram(lucid, feeAccountsFetchConfig),
    );
    const accountAfterMerge2 = findFeeAccountNodeByOperator(
      feeNodesAfterMerge2,
      operator,
    );
    expect(accountAfterMerge2?.feeAccount?.accrued_lovelace).toBe(35_000_000n);

    // --- ClaimL2Fees: sweep 35 ADA -> 0, preserve 100 native tokens ---
    const reserveUtxos = await lucid.utxosAt(
      contracts.reserve.spendingScriptAddress,
    );
    const reserveInputs = selectReserveInputsForL2FeeClaim(
      reserveUtxos,
      contracts.reserve.spendingScriptAddress,
      35_000_000n,
    );
    expect(reserveInputs).not.toBeNull();
    const claimBuilt = await Effect.runPromise(
      buildClaimL2FeesTxProgram({
        lucid,
        contracts: mergeContracts,
        operatorKeyHash: operator,
        feeAccountNode: accountAfterMerge2!,
        reserveInputs: reserveInputs!,
        hubOracleRefInput: setup.hubOracle,
      }),
    );
    expect(claimBuilt.claimedAmount).toBe(35_000_000n);
    await lucid.awaitTx(
      await (await claimBuilt.tx.sign.withWallet().complete()).submit(),
    );

    const feeNodesAfterClaim = await Effect.runPromise(
      fetchFeeAccountNodesProgram(lucid, feeAccountsFetchConfig),
    );
    const accountAfterClaim = findFeeAccountNodeByOperator(
      feeNodesAfterClaim,
      operator,
    );
    expect(accountAfterClaim?.feeAccount?.accrued_lovelace).toBe(0n);

    const reserveAfterClaim = await lucid.utxosAt(
      contracts.reserve.spendingScriptAddress,
    );
    expect(reserveAfterClaim).toHaveLength(1);
    expect(reserveAfterClaim[0]!.assets.lovelace).toBe(15_000_000n);
    expect(reserveAfterClaim[0]!.assets[nativeTokenUnit]).toBe(100n);

    // --- CloseEmptyAccount: burn node NFT, relink root to Empty ---
    const removeAnchor = findFeeAccountRemoveAnchor(
      feeNodesAfterClaim,
      operator,
    );
    expect(removeAnchor).toBeDefined();
    const closeTx = await Effect.runPromise(
      buildCloseEmptyFeeAccountTxProgram({
        lucid,
        contracts: mergeContracts,
        operatorKeyHash: operator,
        anchorNode: removeAnchor!,
        feeAccountNode: accountAfterClaim!,
      }),
    );
    await lucid.awaitTx(
      await (await closeTx.sign.withWallet().complete()).submit(),
    );

    const feeNodesAfterClose = await Effect.runPromise(
      fetchFeeAccountNodesProgram(lucid, feeAccountsFetchConfig),
    );
    expect(
      findFeeAccountNodeByOperator(feeNodesAfterClose, operator),
    ).toBeUndefined();
    expect(feeNodesAfterClose).toHaveLength(1);
    expect(feeNodesAfterClose[0]!.datum.key).toBe("Empty");
    expect(feeNodesAfterClose[0]!.datum.next).toBe("Empty");
  }, 180_000);
});
