import {
  type BuildTxWithRedeemer,
  Data,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  buildMergeToConfirmedStateTxProgram,
  CORRECTION_LOCK_ASSET_NAME,
  DaAvailabilityMintRedeemer,
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  encodeLinkedListNodeView,
  fetchSortedStateQueueUTxOsProgram,
  GENESIS_HEADER_HASH,
  getConfirmedStateFromStateQueueDatum,
  getStateQueueNodeFromStateQueueDatum,
  hashBlockHeader,
  type Header as HeaderType,
  incompleteRemoveFraudulentBlocksLinkTxProgram,
  MATURITY_DURATION_MS,
  type MidgardValidators,
  PRODUCER_MERGE_PRIORITY_DURATION_MS,
  requireInputIndex,
  requireMintRedeemerIndex,
  requireUniqueOutputIndex,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
  STATE_QUEUE_ROOT_ASSET_NAME,
  StateQueueNode,
  StateQueueSpendRedeemer,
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
import {
  buildCompletedCommitHeaderTx,
  submitCommitHeaderTx,
} from "./state-queue.submit-commit-header-tx.js";
import { submitSetupTx } from "./state-queue.submit-setup-tx.js";

const makeHeader = (
  lucid: Awaited<ReturnType<typeof Lucid>>,
  operator: string,
  transactionsRoot: string,
  prevHeaderHash: string,
  startTime: bigint,
  endTime: bigint,
): HeaderType => ({
  prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: EMPTY_MERKLE_TREE_ROOT,
  withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
  ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
  ...TWO_TRANSACTION_HEADER_COMMITMENTS,
  transactionsRoot,
  depositsRoot: EMPTY_MERKLE_TREE_ROOT,
  startTime,
  endTime,
  blockSlot: commitBlockSlot(lucid, endTime),
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  prevHeaderHash,
  operatorVkey: operator,
  protocolVersion: 1n,
});

const openHarness = async () => {
  const operatorAccount = generateEmulatorAccount({
    lovelace: 80_000_000_000n,
  });
  const mergeAccount = generateEmulatorAccount({ lovelace: 40_000_000_000n });
  const emulator = new Emulator(
    [operatorAccount, mergeAccount],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  const lucidOp = await Lucid(emulator, "Custom");
  lucidOp.selectWallet.fromSeed(operatorAccount.seedPhrase);
  const lucidMerge = await Lucid(emulator, "Custom");
  lucidMerge.selectWallet.fromSeed(mergeAccount.seedPhrase);

  const paymentCredential = getAddressDetails(
    await lucidOp.wallet().address(),
  ).paymentCredential;
  if (paymentCredential === undefined || paymentCredential.type !== "Key") {
    throw new Error("Expected operator wallet to expose a payment key hash");
  }
  const operator = paymentCredential.hash;
  const contracts = await buildTestContracts(
    readBlueprint(realBlueprintPath),
    readBlueprint(alwaysSucceedsBlueprintPath),
    emulatorL1SlotConfig(lucidOp),
    operator,
  );
  emulator.awaitSlot(1);
  const initValidFrom = BigInt(emulator.now());
  const initValidTo = initValidFrom + 120_000n;
  const genesisTime = initValidTo - 1n;
  const transactionsRoot = await buildTransactionsRoot();
  const h1 = makeHeader(
    lucidOp,
    operator,
    transactionsRoot,
    GENESIS_HEADER_HASH,
    genesisTime,
    genesisTime + 1_000n,
  );
  const h1Hash = await Effect.runPromise(hashBlockHeader(h1));
  const setup = await submitSetupTx({
    lucid: lucidOp,
    contracts,
    nonceUtxo: (await lucidOp.wallet().getUtxos())[0]!,
    operator,
    schedulerStartTime: genesisTime,
    stateQueueGenesisTime: genesisTime,
    initValidFrom,
    initValidTo,
    fraudulentHeaderHash: h1Hash,
  });
  const root = await Effect.runPromise(
    utxoToStateQueueUTxO(setup.stateQueueRoot, contracts.stateQueue.policyId),
  );
  const fetchConfig = {
    stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
    stateQueuePolicyId: contracts.stateQueue.policyId,
  };
  const base = {
    emulator,
    lucid: lucidOp,
    contracts,
    operator,
    scheduler: setup.scheduler,
    hubOracle: setup.hubOracle,
    correctionLock: setup.correctionLock,
    commitYield: setup.commitYield,
  };
  const fetchNode = async (
    lucid: Awaited<ReturnType<typeof Lucid>>,
    assetName: string,
  ) => {
    const [utxo] = await lucid.utxosAtWithUnit(
      fetchConfig.stateQueueAddress,
      toUnit(fetchConfig.stateQueuePolicyId, assetName),
    );
    return Effect.runPromise(
      utxoToStateQueueUTxO(utxo!, fetchConfig.stateQueuePolicyId),
    );
  };
  return {
    emulator,
    lucidOp,
    lucidMerge,
    operator,
    contracts,
    fetchConfig,
    setup,
    root,
    base,
    fetchNode,
    transactionsRoot,
    h1,
    h1Hash,
  };
};

describe("state-queue real UPLC concurrency and correction-lock gating", () => {
  it("lands CommitBlockHeader (tail) and MergeToConfirmedStateV1 (root+head) in the same block with zero contention", async () => {
    const h = await openHarness();
    const { base } = h;
    const c1 = await submitCommitHeaderTx({
      ...base,
      anchor: h.root,
      header: h.h1,
      activeOperatorInput: h.setup.activeOperatorInput,
    });
    const h2 = makeHeader(
      h.lucidOp,
      h.operator,
      h.transactionsRoot,
      h.h1Hash,
      h.h1.endTime,
      h.h1.endTime + 1_000n,
    );
    const h2Hash = await Effect.runPromise(hashBlockHeader(h2));
    const c2 = await submitCommitHeaderTx({
      ...base,
      anchor: c1.block,
      header: h2,
      activeOperatorInput: c1.activeOperatorInput,
    });

    // Advance past B1's block maturity (still inside the producer-priority window).
    const slotsToMaturity =
      Number(
        (h.h1.endTime + MATURITY_DURATION_MS - BigInt(h.emulator.now())) /
          1_000n,
      ) + 10;
    h.emulator.awaitSlot(slotsToMaturity);

    const confirmedUTxO = await h.fetchNode(
      h.lucidMerge,
      STATE_QUEUE_ROOT_ASSET_NAME,
    );
    const firstBlockUTxO = await h.fetchNode(
      h.lucidMerge,
      STATE_QUEUE_NODE_ASSET_NAME_PREFIX + h.h1Hash,
    );

    const mergeContracts = {
      stateQueue: {
        ...h.contracts.stateQueue,
        yields: {
          merge: {
            withdrawalScript: h.contracts.mergeYield.spendingScript,
          },
        },
      },
    } as unknown as MidgardValidators;
    const idleLock = {
      utxo: h.setup.correctionLock,
      datum: "Idle" as const,
      assetName: CORRECTION_LOCK_ASSET_NAME,
    };

    // During the producer-priority window, a non-producer wallet is refused by real UPLC.
    await expect(
      Effect.runPromise(
        buildMergeToConfirmedStateTxProgram({
          lucid: h.lucidMerge,
          fetchConfig: h.fetchConfig,
          contracts: mergeContracts,
          confirmedUTxO,
          firstBlockUTxO,
          validFrom: h.lucidMerge.slotToUnixTime(
            h.lucidMerge.currentSlot() + 1,
          ),
          correctionLockRefInput: idleLock,
          stateQueueMergeYieldRefInput: h.setup.mergeYield,
        }),
      ),
    ).rejects.toThrow(/E_MERGE_UPLC_EVAL_FAILED/);

    // Advance past the 5-minute producer-priority window (still inside the 30-minute shift).
    h.emulator.awaitSlot(Number(PRODUCER_MERGE_PRIORITY_DURATION_MS / 1_000n));

    const h3 = makeHeader(
      h.lucidOp,
      h.operator,
      h.transactionsRoot,
      h2Hash,
      h2.endTime,
      BigInt(h.emulator.now()) + 120_000n - 1n,
    );
    const h3Hash = await Effect.runPromise(hashBlockHeader(h3));

    // Build BOTH CommitBlockHeader(B3 on tail B2) and MergeToConfirmedStateV1(B1 into root)
    // from the exact same chain tip with zero root/head overlap.
    const commitBuilt = await buildCompletedCommitHeaderTx({
      ...base,
      anchor: c2.block,
      header: h3,
      activeOperatorInput: c2.activeOperatorInput,
    });
    const mergeBuilt = await Effect.runPromise(
      buildMergeToConfirmedStateTxProgram({
        lucid: h.lucidMerge,
        fetchConfig: h.fetchConfig,
        contracts: mergeContracts,
        confirmedUTxO,
        firstBlockUTxO,
        validFrom: h.lucidMerge.slotToUnixTime(h.lucidMerge.currentSlot() + 1),
        correctionLockRefInput: idleLock,
        stateQueueMergeYieldRefInput: h.setup.mergeYield,
      }),
    );

    // Advance 1 slot so validityStartSlot is live, then submit BOTH transactions
    // BEFORE advancing a single block!
    h.emulator.awaitSlot(1);
    const commitSigned = await commitBuilt.tx.sign.withWallet().complete();
    const mergeSigned = await mergeBuilt.tx.sign.withWallet().complete();
    await commitSigned.submit();
    await mergeSigned.submit();
    h.emulator.awaitBlock(1);

    const queue = await Effect.runPromise(
      fetchSortedStateQueueUTxOsProgram(h.lucidOp, h.fetchConfig),
    );
    expect(queue).toHaveLength(3);
    const { data: confirmed } = await Effect.runPromise(
      getConfirmedStateFromStateQueueDatum(queue[0]!.datum),
    );
    expect(confirmed.headerHash).toBe(h.h1Hash);
    expect(queue[0]!.datum.next).toEqual({ Key: { key: h2Hash } });
    expect(queue[1]!.datum.key).toEqual({ Key: { key: h2Hash } });
    expect(queue[1]!.datum.next).toEqual({ Key: { key: h3Hash } });
    expect(queue[2]!.datum.key).toEqual({ Key: { key: h3Hash } });
    expect(queue[2]!.datum.next).toBe("Empty");
  });

  it("allows CommitBlockHeader behind a Challenged head and refuses it while correction_lock is Locked", async () => {
    const h = await openHarness();
    const { base } = h;
    const c1 = await submitCommitHeaderTx({
      ...base,
      anchor: h.root,
      header: h.h1,
      activeOperatorInput: h.setup.activeOperatorInput,
    });

    // Mark head B1 as Challenged via real state_queue.spend AvailabilityStatusUpdate.
    const node1 = await Effect.runPromise(
      getStateQueueNodeFromStateQueueDatum(c1.block.datum),
    );
    const challengedDatum = encodeLinkedListNodeView({
      key: c1.block.datum.key,
      next: c1.block.datum.next,
      data: Data.castTo(
        {
          ...node1,
          availability_challenge: {
            Challenged: { challenge_asset_name: "cc".repeat(32) },
          },
        },
        StateQueueNode,
      ) as typeof c1.block.datum.data,
    });
    const challengeUnit = toUnit(
      h.contracts.availabilityChallenge.policyId,
      "cc".repeat(32),
    );
    const openChallengeTx = await h.lucidOp
      .newTx()
      .collectFrom([c1.block.utxo], ((ctx) =>
        Data.to(
          {
            AvailabilityStatusUpdate: {
              state_queue_input_index: requireInputIndex(
                ctx,
                c1.block.utxo,
                "in",
              ),
              state_queue_output_index: requireUniqueOutputIndex(
                ctx.outputs,
                (o) =>
                  o.address === h.fetchConfig.stateQueueAddress &&
                  o.datum === challengedDatum,
                "out",
              ),
              availability_mint_redeemer_index: requireMintRedeemerIndex(
                ctx,
                h.contracts.availabilityChallenge.policyId,
                "avail",
              ),
            },
          },
          StateQueueSpendRedeemer,
        )) satisfies BuildTxWithRedeemer)
      .pay.ToContract(
        h.fetchConfig.stateQueueAddress,
        { kind: "inline", value: challengedDatum },
        c1.block.utxo.assets,
      )
      .mintAssets({ [challengeUnit]: 1n }, ((ctx) =>
        Data.to(
          {
            OpenChallenge: {
              yield_to_ref_input_index: 0n,
              hub_oracle_ref_input_index: 0n,
              record_output_index: 0n,
              challenger_input_index: 0n,
              state_queue_input_index: requireInputIndex(
                ctx,
                c1.block.utxo,
                "in",
              ),
              state_queue_output_index: requireUniqueOutputIndex(
                ctx.outputs,
                (o) =>
                  o.address === h.fetchConfig.stateQueueAddress &&
                  o.datum === challengedDatum,
                "out",
              ),
              first_tranche_output_index: 0n,
              terminal_accumulator_output_index: 0n,
              challenger: h.operator,
            },
          },
          DaAvailabilityMintRedeemer,
        )) satisfies BuildTxWithRedeemer)
      .attach.SpendingValidator(h.contracts.stateQueue.spendingScript)
      .attach.MintingPolicy(h.contracts.availabilityChallenge.mintingScript)
      .complete({ localUPLCEval: true });
    await h.lucidOp.awaitTx(
      await (await openChallengeTx.sign.withWallet().complete()).submit(),
    );

    const b1Asset = STATE_QUEUE_NODE_ASSET_NAME_PREFIX + h.h1Hash;
    const challengedB1 = await h.fetchNode(h.lucidOp, b1Asset);

    // Commit B2 directly behind Challenged head B1 -> succeeds on real UPLC!
    const h2 = makeHeader(
      h.lucidOp,
      h.operator,
      h.transactionsRoot,
      h.h1Hash,
      h.h1.endTime,
      h.h1.endTime + 1_000n,
    );
    const h2Hash = await Effect.runPromise(hashBlockHeader(h2));
    const c2 = await submitCommitHeaderTx({
      ...base,
      anchor: challengedB1,
      header: h2,
      activeOperatorInput: c1.activeOperatorInput,
    });
    expect(c2.block.datum.key).toEqual({ Key: { key: h2Hash } });

    // Lock correction_lock by pruning B2 from fraud-proved B1.
    const removeTx = incompleteRemoveFraudulentBlocksLinkTxProgram(
      h.lucidOp,
      h.fetchConfig,
      {
        fraudulentBlockUTxO: await h.fetchNode(h.lucidOp, b1Asset),
        removedBlockUTxO: c2.block,
        fraudulentOperator: h.operator,
        fraudulentBlocksHeaderHash: h.h1Hash,
        fraudProofRefInput: h.setup.fraudProof,
        fraudProofPolicyId: h.contracts.fraudProof.policyId,
        hubOracleRefInput: h.setup.hubOracle,
        correctionLockInput: {
          utxo: h.setup.correctionLock,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        correctionLockSpendingScript: h.contracts.correctionLock.spendingScript,
        slashing: {
          kind: "operatorAlreadySlashed",
          activeOperatorsElementRefInput: h.setup.activeOperatorsRoot,
          retiredOperatorsElementRefInput: h.setup.retiredOperatorsRoot,
        },
        stateQueueSpendingScript: h.contracts.stateQueue.spendingScript,
        stateQueueMintingScript: h.contracts.stateQueue.mintingScript,
        yieldWitness: {
          referenceInput: h.setup.fraudRemovalYield,
          script: h.contracts.fraudRemovalYield.spendingScript,
        },
      },
    );
    await h.lucidOp.awaitTx(
      await (
        await (await removeTx.complete({ localUPLCEval: true })).sign
          .withWallet()
          .complete()
      ).submit(),
    );

    const [lockedCorrectionUtxo] = await h.lucidOp.utxosAtWithUnit(
      h.contracts.correctionLock.spendingScriptAddress,
      toUnit(h.contracts.hubOracle.policyId, CORRECTION_LOCK_ASSET_NAME),
    );
    // Real UPLC MUST refuse CommitBlockHeader while correction_lock is Locked!
    await expect(
      buildCompletedCommitHeaderTx({
        ...base,
        anchor: await h.fetchNode(h.lucidOp, b1Asset),
        header: makeHeader(
          h.lucidOp,
          h.operator,
          h.transactionsRoot,
          h.h1Hash,
          h.h1.endTime,
          BigInt(h.emulator.now()) + 120_000n - 1n,
        ),
        correctionLock: lockedCorrectionUtxo!,
        activeOperatorInput: c2.activeOperatorInput,
      }),
    ).rejects.toThrow(/failed script execution/u);
  });
});
