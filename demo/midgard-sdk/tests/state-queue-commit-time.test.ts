import { h32 } from "@al-ft/midgard-test-support/hex";
import {
  Data,
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  buildFittingCommitBlockHeaderTxProgram,
  type CommitBlockHeaderParams,
  CORRECTION_LOCK_ASSET_NAME,
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  encodeLinkedListNodeView,
  fetchSortedStateQueueUTxOsProgram,
  GENESIS_HEADER_HASH,
  hashBlockHeader,
  type Header as HeaderType,
  makeCelestiaDaCommitProof,
  MAX_COMMIT_BLOCKS,
  recoverDaAvailabilityCommitmentFromCommitTx,
  StateQueueNode,
  type StateQueueUTxO,
  utxoToStateQueueUTxO,
} from "../src/index.js";
import {
  buildTestContracts,
  buildTransactionsRoot,
  commitBlockSlot,
  emulatorL1SlotConfig,
  TWO_TRANSACTION_HEADER_COMMITMENTS,
} from "./state-queue.build-test-contracts.js";
import { makeCommittee } from "./state-queue.committee.js";
import {
  alwaysScript,
  alwaysSucceedsBlueprintPath,
  EMULATOR_PROTOCOL_PARAMETERS,
  makeAuthenticatedValidator,
  readBlueprint,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";
import { submitCommitHeaderTx } from "./state-queue.submit-commit-header-tx.js";
import { submitSetupTx } from "./state-queue.submit-setup-tx.js";
import {
  checkBudget,
  PV11_PROTOCOL_PARAMETERS,
} from "./support/protocol-parameters.js";

const COMMIT_REFUSED = /failed script execution Withdraw\[[01]\]/;

/**
 * A fresh queue (root only) behind the real state-queue validator and commit
 * yield, built with the emulator's slot mapping.
 */
const setupQueue = async (useCommittee = false) => {
  const funder = generateEmulatorAccount({ lovelace: 60_000_000_000n });
  const emulator = new Emulator([funder], EMULATOR_PROTOCOL_PARAMETERS);
  const lucid = await Lucid(emulator, "Custom");
  lucid.selectWallet.fromSeed(funder.seedPhrase);
  const paymentCredential = getAddressDetails(
    await lucid.wallet().address(),
  ).paymentCredential;
  if (paymentCredential?.type !== "Key")
    throw new Error("Expected emulator wallet to expose a payment key hash");
  const operator = paymentCredential.hash;
  const always = readBlueprint(alwaysSucceedsBlueprintPath);
  const hubScript = alwaysScript(always, "hub_oracle", "mint");
  const committee = useCommittee
    ? makeCommittee(makeAuthenticatedValidator(hubScript, hubScript))
    : undefined;
  const contracts = await buildTestContracts(
    readBlueprint(realBlueprintPath),
    always,
    emulatorL1SlotConfig(lucid),
    committee?.committeeVerifier ?? operator,
  );
  // Lucid omits validity_start when it maps to slot zero.
  emulator.awaitSlot(1);
  const initValidFrom = BigInt(emulator.now());
  const initValidTo = initValidFrom + 120_000n;
  const genesisTime = initValidTo - 1n;
  const nonceUtxo = (await lucid.wallet().getUtxos())[0];
  if (nonceUtxo === undefined)
    throw new Error("Expected wallet to expose a setup nonce UTxO");
  const setup = await submitSetupTx({
    lucid,
    contracts,
    nonceUtxo,
    operator,
    schedulerStartTime: genesisTime,
    stateQueueGenesisTime: genesisTime,
    initValidFrom,
    initValidTo,
    // No block here is removed for fraud; the setup only needs a token name.
    fraudulentHeaderHash: "fe".repeat(28),
  });
  const root = await Effect.runPromise(
    utxoToStateQueueUTxO(setup.stateQueueRoot, contracts.stateQueue.policyId),
  );
  const commitArgs = {
    emulator,
    lucid,
    contracts,
    scheduler: setup.scheduler,
    correctionLock: setup.correctionLock,
    commitYield: setup.commitYield,
  };
  return {
    lucid,
    operator,
    genesisTime,
    root,
    activeOperatorRefInput: setup.activeOperatorRefInput,
    commitArgs,
    committee: await committee?.seed(lucid),
  };
};

const nodeBlockTime = (block: StateQueueUTxO): bigint =>
  Data.castFrom(block.datum.data, StateQueueNode).block_time;

describe("state-queue commit binds the commit time (R1-R3)", () => {
  it.each([
    { scheme: "celestia", expected: 20, fees: true },
    { scheme: "committee", expected: 16, fees: false },
    { scheme: "committee", expected: 15, fees: true },
  ])(
    "fits $expected linked $scheme commitments at one slot within signed PV11 limits",
    async ({ scheme, expected, fees }) => {
      const {
        lucid,
        operator,
        genesisTime,
        root,
        activeOperatorRefInput,
        commitArgs,
        committee,
      } = await setupQueue(scheme === "committee");
      const { contracts, scheduler, correctionLock, commitYield } = commitArgs;
      const address = await lucid.wallet().address();
      let publisher = lucid.newTx();
      for (const script of [
        contracts.stateQueue.spendingScript,
        contracts.stateQueue.mintingScript,
        contracts.daVerifier.withdrawalScript,
      ]) {
        publisher = publisher.pay.ToAddressWithData(
          address,
          undefined,
          { lovelace: 100_000_000n },
          script,
        );
      }
      const publish = await publisher.complete({ localUPLCEval: true });
      const txHash = await (
        await publish.sign.withWallet().complete()
      ).submit();
      await lucid.awaitTx(txHash);
      const refs = await lucid.utxosByOutRef(
        [0, 1, 2].map((outputIndex) => ({ txHash, outputIndex })),
      );
      const at = (i: number) => refs.find((x) => x.outputIndex === i)!;
      commitArgs.emulator.getProtocolParameters = async () =>
        PV11_PROTOCOL_PARAMETERS;
      await lucid.switchProvider(commitArgs.emulator);
      const endTime = genesisTime + 60_000n;
      const transactionsRoot = await buildTransactionsRoot();
      const hashes: string[] = [];
      const blocks: CommitBlockHeaderParams["blocks"][number][] = [];
      for (let index = 0; index < MAX_COMMIT_BLOCKS; index++) {
        const header: HeaderType = {
          prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
          utxosRoot: EMPTY_MERKLE_TREE_ROOT,
          withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
          ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
          ...TWO_TRANSACTION_HEADER_COMMITMENTS,
          transactionsRoot,
          depositsRoot: EMPTY_MERKLE_TREE_ROOT,
          startTime: index === 0 ? genesisTime : endTime,
          endTime,
          blockSlot: commitBlockSlot(lucid, endTime),
          expectedNetworkId: 0n,
          minFeeA: 0n,
          minFeeB: 0n,
          totalFees: fees ? BigInt(index + 1) * 100_000n : 0n,
          prevHeaderHash: hashes.at(-1) ?? GENESIS_HEADER_HASH,
          operatorVkey: operator,
          protocolVersion: 1n,
        };
        const headerHash = await Effect.runPromise(hashBlockHeader(header));
        hashes.push(headerHash);
        const entry = committee?.commitment(headerHash);
        blocks.push({
          header,
          daCommitProof:
            committee && entry
              ? committee.proof(entry, await committee.signatures(entry))
              : makeCelestiaDaCommitProof({
                  verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
                  headerHash,
                  height: BigInt(index + 1),
                  shareCommitment: Buffer.alloc(32, index),
                }),
        });
      }
      const params: CommitBlockHeaderParams = {
        lucid,
        blocks,
        latestBlock: root,
        validFrom: Number(genesisTime + 1n),
        validTo: Number(endTime + 1n),
        contracts: {
          daVerifier: contracts.daVerifier,
          stateQueue: {
            ...contracts.stateQueue,
            yields: {
              commit: {
                withdrawalScript: contracts.commitYield.spendingScript,
                withdrawalScriptCBOR: contracts.commitYield.spendingScriptCBOR,
                withdrawalScriptHash: contracts.commitYield.spendingScriptHash,
              },
            },
          },
        },
        witness: {
          stateQueueSpendingScriptRef: at(0),
          stateQueueMintingScriptRef: at(1),
          daVerifierScriptRef: at(2),
          daVerifierExtraRefInputs: committee
            ? [committee.daParamsUtxo, committee.backedPoolUtxo]
            : [],
          operatorKeyHash: operator,
          schedulerRefInput: scheduler,
          correctionLockRefInput: {
            utxo: correctionLock,
            datum: "Idle",
            assetName: CORRECTION_LOCK_ASSET_NAME,
          },
          activeOperatorRefInput,
          stateQueueCommitYieldScriptRef: commitYield,
          operatorWalletInputs: await lucid.wallet().getUtxos(),
        },
      };
      const misplaced = blocks
        .slice(0, expected)
        .map((block, index) =>
          index === expected - 1
            ? { ...block, daCommitProof: blocks[expected - 2]!.daCommitProof }
            : block,
        );
      await expect(
        Effect.runPromise(
          buildFittingCommitBlockHeaderTxProgram({
            ...params,
            blocks: misplaced,
          }),
        ),
      ).rejects.toThrow(COMMIT_REFUSED);

      const {
        built: { tx, txSize, newHeaderHashes, newNodeDatumCbors },
        count,
      } = await Effect.runPromise(
        buildFittingCommitBlockHeaderTxProgram(params),
      );
      expect(count).toBe(expected);
      expect(newHeaderHashes).toEqual(hashes.slice(0, count));
      const signed = await tx.sign.withWallet().complete();
      expect(signed.toCBOR().length / 2).toBe(txSize + 106);
      checkBudget(signed);
      commitArgs.emulator.awaitSlot(
        lucid.unixTimeToSlot(params.validFrom) - lucid.currentSlot(),
      );
      const id = await signed.submit();
      await lucid.awaitTx(id);
      const queue = await Effect.runPromise(
        fetchSortedStateQueueUTxOsProgram(lucid, {
          stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: contracts.stateQueue.policyId,
        }),
      );
      expect(queue).toHaveLength(count + 1);
      if (committee) {
        const recovered = await recoverDaAvailabilityCommitmentFromCommitTx({
          commitTxHash: id,
          daVerifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
          fetchTransactionCbor: async () => signed.toCBOR(),
          expectedHeaderHash: hashes[count - 1]!,
          expectedCommitmentHash:
            blocks[count - 1]!.daCommitProof.daCommitment.toString("hex"),
        });
        expect(recovered.commitment).toEqual(
          committee.commitment(hashes[count - 1]!),
        );
      }
      for (const [index, block] of queue.slice(1).entries()) {
        expect(encodeLinkedListNodeView(block.datum)).toBe(
          newNodeDatumCbors[index],
        );
        expect(block.utxo.txHash).toBe(id);
        expect(block.utxo.outputIndex).toBe(index);
        expect(block.datum.key).toEqual({ Key: { key: hashes[index] } });
        expect(nodeBlockTime(block)).toBe(endTime);
      }
    },
    60_000,
  );

  it("refuses every mis-timed or event-free commit and lands an event-only catch-up block, then an L2 block", async () => {
    const { lucid, operator, genesisTime, root, activeOperatorRefInput, ...q } =
      await setupQueue();
    const transactionsRoot = await buildTransactionsRoot();
    // The commit's validity upper bound, slot-aligned; its inclusive bound is
    // the honest block_time.
    const validTo = genesisTime + 1n + 60_000n;
    const blockTime = validTo - 1n;
    // An event-only (catch-up) header whose covered interval ends a whole
    // minute before the commit.
    const catchUp: HeaderType = {
      prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
      utxosRoot: EMPTY_MERKLE_TREE_ROOT,
      withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
      transactionsRoot: EMPTY_MERKLE_TREE_ROOT,
      depositsRoot: h32(0x88),
      ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
      transitionTraceRoot: h32(0x55),
      eventToStepRoot: h32(0x66),
      depositCount: 1n,
      totalEventCount: 1n,
      transitionStepCount: 1n,
      startTime: genesisTime,
      endTime: genesisTime + 1_000n,
      blockSlot: commitBlockSlot(lucid, blockTime),
      expectedNetworkId: 0n,
      minFeeA: 0n,
      minFeeB: 0n,
      totalFees: 0n,
      prevHeaderHash: GENESIS_HEADER_HASH,
      operatorVkey: operator,
      protocolVersion: 1n,
    };
    const attempt = (
      header: HeaderType,
      overrides: {
        readonly validTo?: bigint;
        readonly blockTime?: bigint;
      } = {},
    ) =>
      submitCommitHeaderTx({
        ...q.commitArgs,
        anchor: root,
        activeOperatorRefInput,
        header,
        validTo,
        ...overrides,
      });

    // R1: block_time is the commit's inclusive upper bound, not one slot
    // earlier (backdated) or later. Each mutant keeps R2 and R3 true.
    for (const shiftedBlockTime of [blockTime - 1_000n, blockTime + 1_000n])
      await expect(
        attempt(
          { ...catchUp, blockSlot: commitBlockSlot(lucid, shiftedBlockTime) },
          { blockTime: shiftedBlockTime },
        ),
      ).rejects.toThrow(COMMIT_REFUSED);
    // R1: the covered interval ends no later than block_time.
    await expect(
      attempt({ ...catchUp, endTime: blockTime + 1n }),
    ).rejects.toThrow(COMMIT_REFUSED);
    // R2: a block carrying L2 transactions must end at its block_time.
    const l2EndingEarly: HeaderType = {
      ...catchUp,
      ...TWO_TRANSACTION_HEADER_COMMITMENTS,
      transactionsRoot,
      depositsRoot: EMPTY_MERKLE_TREE_ROOT,
      depositCount: 0n,
    };
    await expect(attempt(l2EndingEarly)).rejects.toThrow(COMMIT_REFUSED);
    // R3: block_slot is exactly the slot whose last millisecond is block_time.
    for (const blockSlot of [catchUp.blockSlot - 1n, catchUp.blockSlot + 1n])
      await expect(attempt({ ...catchUp, blockSlot })).rejects.toThrow(
        COMMIT_REFUSED,
      );

    // A committed block carries at least one event: the catch-up header with
    // its deposit removed is otherwise valid and on time, and is refused.
    await expect(
      attempt({
        ...catchUp,
        depositsRoot: EMPTY_MERKLE_TREE_ROOT,
        transitionTraceRoot: EMPTY_MERKLE_TREE_ROOT,
        eventToStepRoot: EMPTY_MERKLE_TREE_ROOT,
        depositCount: 0n,
        totalEventCount: 0n,
        transitionStepCount: 0n,
      }),
    ).rejects.toThrow(COMMIT_REFUSED);

    // The honest catch-up block lands: it covers (genesis, genesis + 1 s] and
    // records the commit time separately.
    const catchUpCommit = await attempt(catchUp);
    expect(nodeBlockTime(catchUpCommit.block)).toBe(blockTime);
    expect(catchUp.endTime).toBeLessThan(blockTime);

    // The next block carries L2 transactions and ends at its own block_time.
    const nextValidTo = validTo + 60_000n;
    const l2Block: HeaderType = {
      ...l2EndingEarly,
      startTime: catchUp.endTime,
      endTime: nextValidTo - 1n,
      blockSlot: commitBlockSlot(lucid, nextValidTo - 1n),
      prevHeaderHash: await Effect.runPromise(hashBlockHeader(catchUp)),
    };
    const l2Commit = await submitCommitHeaderTx({
      ...q.commitArgs,
      anchor: catchUpCommit.block,
      activeOperatorRefInput,
      header: l2Block,
      validTo: nextValidTo,
    });
    expect(nodeBlockTime(l2Commit.block)).toBe(nextValidTo - 1n);
  });
});
