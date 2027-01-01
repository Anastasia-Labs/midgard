import { Emulator, Lucid, toUnit, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  CORRECTION_LOCK_ASSET_NAME,
  fetchSortedStateQueueUTxOsProgram,
  hashBlockHeader,
  type Header as HeaderType,
  incompleteEmulatorCommitBlockHeaderTxProgram,
  makeCelestiaDaCommitProof,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
  type StateQueueUTxO,
  utxoToStateQueueUTxO,
} from "../src/index.js";
import { type StateQueueTestContracts } from "./state-queue.state-queue-operator-funding-inputs.js";

export type CommitHeaderTxArgs = {
  readonly emulator: Emulator;
  readonly lucid: Awaited<ReturnType<typeof Lucid>>;
  readonly contracts: StateQueueTestContracts;
  readonly anchor: StateQueueUTxO;
  readonly header: HeaderType;
  readonly scheduler: UTxO;
  readonly correctionLock: UTxO;
  readonly commitYield: UTxO;
  readonly activeOperatorRefInput: UTxO;
  /** The commit's validity upper bound; defaults to `header.endTime + 1`. */
  readonly validTo?: bigint;
  /** The node's `block_time`; the builder defaults it to `validTo - 1`. */
  readonly blockTime?: bigint;
};

export const buildCompletedCommitHeaderTx = async ({
  lucid,
  contracts,
  anchor,
  header,
  scheduler,
  correctionLock,
  commitYield,
  activeOperatorRefInput,
  validTo = header.endTime + 1n,
  blockTime,
}: Omit<CommitHeaderTxArgs, "emulator">) => {
  const orderedStateQueue = await Effect.runPromise(
    fetchSortedStateQueueUTxOsProgram(lucid, {
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    }),
  );
  const canonicalTail = orderedStateQueue.at(-1);
  if (
    canonicalTail === undefined ||
    canonicalTail.utxo.txHash !== anchor.utxo.txHash ||
    canonicalTail.utxo.outputIndex !== anchor.utxo.outputIndex
  ) {
    throw new Error("Commit helper received a stale state-queue tail");
  }
  const validityStartSlot = lucid.currentSlot() + 1;
  const headerHash = await Effect.runPromise(hashBlockHeader(header));
  const daCommitProof = makeCelestiaDaCommitProof({
    verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
    headerHash,
    height: BigInt(orderedStateQueue.length),
    shareCommitment: Buffer.alloc(32, orderedStateQueue.length),
  });
  const commitTx = await Effect.runPromise(
    incompleteEmulatorCommitBlockHeaderTxProgram(
      lucid,
      {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      },
      {
        anchorUTxO: anchor,
        newHeader: header,
        schedulerRefInput: scheduler,
        protocolParamsPolicyId: contracts.hubOracle.policyId,
        correctionLockRefInput: {
          utxo: correctionLock,
          datum: "Idle",
          assetName: CORRECTION_LOCK_ASSET_NAME,
        },
        activeOperatorRefInput,
        validFrom: BigInt(lucid.slotToUnixTime(validityStartSlot)),
        validTo,
        blockTime,
        stateQueueSpendingScript: contracts.stateQueue.spendingScript,
        stateQueueMintingScript: contracts.stateQueue.mintingScript,
        yieldWitness: {
          referenceInput: commitYield,
          script: contracts.commitYield.spendingScript,
        },
        daCommitProof,
        daVerifierScript: contracts.daVerifier.withdrawalScript,
      },
    ),
  );
  return {
    headerHash,
    tx: await commitTx.complete({ localUPLCEval: true }),
  };
};

export const submitCommitHeaderTx = async (
  args: CommitHeaderTxArgs,
): Promise<{
  readonly block: StateQueueUTxO;
}> => {
  const { emulator, lucid, contracts } = args;
  const { headerHash, tx: commitUnsigned } =
    await buildCompletedCommitHeaderTx(args);
  emulator.awaitSlot(1);
  const commitSigned = await commitUnsigned.sign.withWallet().complete();
  await lucid.awaitTx(await commitSigned.submit());

  const blockUnit = toUnit(
    contracts.stateQueue.policyId,
    STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
  );
  const [blockUtxo] = await lucid.utxosAtWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    blockUnit,
  );
  if (blockUtxo === undefined) {
    throw new Error("Commit transaction did not produce expected block UTxO");
  }
  return {
    block: await Effect.runPromise(
      utxoToStateQueueUTxO(blockUtxo, contracts.stateQueue.policyId),
    ),
  };
};
