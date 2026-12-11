import { h32 } from "@al-ft/midgard-test-support/hex";
import {
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  GENESIS_HEADER_HASH,
  getHeaderFromStateQueueDatum,
  hashBlockHeader,
  type Header as HeaderType,
  utxoToStateQueueUTxO,
} from "../src/index.js";
import {
  buildTestContracts,
  buildTransactionsRoot,
  commitBlockSlot,
  emulatorL1SlotConfig,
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

describe("state-queue V1 150k L2 transaction capacity boundary (Plutus V3 emulator)", () => {
  it("accepts l2_transaction_count = 150_000 and 180_000 combined events, and rejects 150_001 on-chain", async () => {
    const realBlueprint = readBlueprint(realBlueprintPath);
    const alwaysBlueprint = readBlueprint(alwaysSucceedsBlueprintPath);
    const funder = generateEmulatorAccount({ lovelace: 60_000_000_000n });
    const emulator = new Emulator([funder], EMULATOR_PROTOCOL_PARAMETERS);
    const lucid = await Lucid(emulator, "Custom");
    lucid.selectWallet.fromSeed(funder.seedPhrase);

    const funderAddress = await lucid.wallet().address();
    const paymentCredential =
      getAddressDetails(funderAddress).paymentCredential;
    if (paymentCredential === undefined || paymentCredential.type !== "Key") {
      throw new Error("Expected emulator wallet to expose a payment key hash");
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
    const transactionsRoot = await buildTransactionsRoot();

    const maxL2Header: HeaderType = {
      prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
      utxosRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
      ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
      transactionsRoot,
      depositsRoot: EMPTY_MERKLE_TREE_ROOT,
      transitionTraceRoot: h32(0x55),
      eventToStepRoot: h32(0x66),
      validationTracesRoot: EMPTY_MERKLE_TREE_ROOT,
      l2TransactionCount: 150_000n,
      totalEventCount: 150_000n,
      transitionStepCount: 150_000n,
      validationTraceCount: 0n,
      startTime: genesisTime,
      endTime: genesisTime + 1_000n,
      blockSlot: commitBlockSlot(lucid, genesisTime + 1_000n),
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      totalFees: 0n,
      prevHeaderHash: GENESIS_HEADER_HASH,
      operatorVkey: operator,
      protocolVersion: 1n,
    };
    const maxL2HeaderHash = await Effect.runPromise(
      hashBlockHeader(maxL2Header),
    );
    const nonceUtxo = (await lucid.wallet().getUtxos())[0];
    if (nonceUtxo === undefined) {
      throw new Error("Expected wallet to expose a setup nonce UTxO");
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
      fraudulentHeaderHash: maxL2HeaderHash,
    });
    const stateQueueRoot = await Effect.runPromise(
      utxoToStateQueueUTxO(setup.stateQueueRoot, contracts.stateQueue.policyId),
    );

    const firstCommit = await submitCommitHeaderTx({
      emulator,
      lucid,
      contracts,
      anchor: stateQueueRoot,
      header: maxL2Header,
      scheduler: setup.scheduler,
      correctionLock: setup.correctionLock,
      commitYield: setup.commitYield,
      activeOperatorRefInput: setup.activeOperatorRefInput,
    });
    const committedFirstHeader = await Effect.runPromise(
      getHeaderFromStateQueueDatum(firstCommit.block.datum),
    );
    expect(committedFirstHeader.l2TransactionCount).toBe(150_000n);
    expect(committedFirstHeader.totalEventCount).toBe(150_000n);
    expect(committedFirstHeader.transitionStepCount).toBe(150_000n);

    // 150_001 L2 transactions must fail real Plutus V3 UPLC evaluation on-chain.
    const nextEndTime = maxL2Header.endTime + 1_000n;
    const overMaxL2Header: HeaderType = {
      ...maxL2Header,
      prevUtxosRoot: maxL2Header.utxosRoot,
      prevHeaderHash: maxL2HeaderHash,
      startTime: maxL2Header.endTime,
      endTime: nextEndTime,
      blockSlot: commitBlockSlot(lucid, nextEndTime),
      l2TransactionCount: 150_001n,
      totalEventCount: 150_001n,
      transitionStepCount: 150_001n,
    };
    await expect(
      buildCompletedCommitHeaderTx({
        lucid,
        contracts,
        anchor: firstCommit.block,
        header: overMaxL2Header,
        scheduler: setup.scheduler,
        correctionLock: setup.correctionLock,
        commitYield: setup.commitYield,
        activeOperatorRefInput: setup.activeOperatorRefInput,
      }),
    ).rejects.toThrow(/failed script execution/u);

    // Control on the exact same anchor and slot: combined maximum
    // (150_000 L2 + 10_000 withdrawal + 10_000 forced + 10_000 deposit = 180_000)
    // passes real Plutus V3 UPLC evaluation and lands cleanly.
    const maxCombinedHeader: HeaderType = {
      ...overMaxL2Header,
      withdrawalsRoot: h32(0x77),
      forcedTransactionsRoot: h32(0x88),
      depositsRoot: h32(0x99),
      withdrawalCount: 10_000n,
      forcedTransactionCount: 10_000n,
      l2TransactionCount: 150_000n,
      depositCount: 10_000n,
      totalEventCount: 180_000n,
      transitionStepCount: 180_000n,
    };
    const secondCommit = await submitCommitHeaderTx({
      emulator,
      lucid,
      contracts,
      anchor: firstCommit.block,
      header: maxCombinedHeader,
      scheduler: setup.scheduler,
      correctionLock: setup.correctionLock,
      commitYield: setup.commitYield,
      activeOperatorRefInput: setup.activeOperatorRefInput,
    });
    const committedSecondHeader = await Effect.runPromise(
      getHeaderFromStateQueueDatum(secondCommit.block.datum),
    );
    expect(committedSecondHeader.l2TransactionCount).toBe(150_000n);
    expect(committedSecondHeader.totalEventCount).toBe(180_000n);
    expect(committedSecondHeader.transitionStepCount).toBe(180_000n);
  });
});
