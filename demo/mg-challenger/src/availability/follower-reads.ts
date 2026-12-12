import { FraudProofL1CheckpointChangedError } from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import {
  computeFraudProofRawL1PointId,
  type FraudProofRawL1Point,
  type FraudProofRawL1Transaction,
} from "@al-ft/midgard-fault-proofs/workflow/raw-l1-snapshot";
import type { FactStore } from "@al-ft/midgard-l1-follower";
import type { FollowerRawReads } from "@al-ft/midgard-replica/l1-follower";
import type { WatcherAuthenticatedStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { CML, coreToTxOutput, type UTxO } from "@lucid-evolution/lucid";

import { required } from "../l1-follower/fault-proof-l1-source.chain.js";

/**
 * The availability actor's L1 reads: the watcher follower's raw reads and
 * the store they read, for the canonical check that closes a capture.
 */
export type WatcherAvailabilityL1 = Readonly<{
  reads: FollowerRawReads;
  store: Pick<FactStore, "pointStatus">;
}>;

/** The raw point of an authenticated observation's native point. */
export const observationPoint = (
  observation: WatcherAuthenticatedStateQueueObservation,
): FraudProofRawL1Point => {
  const { blockHash, slot, blockNo } = observation.nativePoint;
  return {
    blockHash,
    slot,
    blockNo,
    pointId: computeFraudProofRawL1PointId({ blockHash, slot, blockNo }),
  };
};

/** Every read settles before the first failure is thrown. */
export const settleAll = async <T>(
  reads: readonly Promise<T>[],
): Promise<T[]> => {
  const settled = await Promise.allSettled(reads);
  const failed = settled.find(
    (result): result is PromiseRejectedResult => result.status === "rejected",
  );
  if (failed !== undefined) throw failed.reason;
  return settled.map((result) => (result as PromiseFulfilledResult<T>).value);
};

/**
 * Runs `read` against the follower at `point`, inside the scope when one is
 * given. Facts at a canonical point never change, so the reads agree with
 * each other exactly when the point is still canonical after the last one;
 * a point a rollback removed is `FraudProofL1CheckpointChangedError`.
 */
export const readAtPoint = async <T>(
  l1: WatcherAvailabilityL1,
  point: FraudProofRawL1Point,
  scope: SDKDa.DaAvailabilityReadScope | undefined,
  read: () => Promise<T>,
): Promise<T> => {
  scope?.assertCurrent();
  const result = await (scope === undefined ? read() : scope.read(read));
  const status = await l1.store.pointStatus({
    slot: Number(point.slot),
    hash: Buffer.from(point.blockHash, "hex"),
  });
  if (status.kind !== "canonical")
    throw new FraudProofL1CheckpointChangedError(
      `availability read point ${point.pointId} left the canonical chain: ${status.detail}`,
    );
  scope?.assertCurrent();
  return result;
};

/**
 * One stored transaction at its inclusion point, at least
 * `minimumConfirmationDepth` deep. Its bytes are what availability reads;
 * inputs the follower cannot resolve are left out of `resolvedInputs`.
 */
export const rawTransactionAt = async (
  reads: FollowerRawReads,
  txHash: string,
  inclusionPoint: FraudProofRawL1Point,
  minimumConfirmationDepth: number,
): Promise<FraudProofRawL1Transaction> => {
  const { transaction } = required(
    await reads.rawTransaction(txHash, inclusionPoint),
  );
  if (transaction.confirmationDepth < minimumConfirmationDepth)
    throw new Error(
      `L1 transaction ${txHash} is shallower than the required confirmation depth`,
    );
  return transaction;
};

/** The canonical history of one projected unit at `point`, as raw transactions. */
export const unitHistoryTransactions = async (
  reads: FollowerRawReads,
  unit: string,
  point: FraudProofRawL1Point,
  minimumConfirmationDepth: number,
): Promise<FraudProofRawL1Transaction[]> => {
  const history = required(await reads.unitHistoryAtPoint(unit, point));
  return await settleAll(
    history.transactions.map(({ txHash, inclusionPoint }) =>
      rawTransactionAt(reads, txHash, inclusionPoint, minimumConfirmationDepth),
    ),
  );
};

export const readAvailabilityAddress = async (
  reads: FollowerRawReads,
  observation: WatcherAuthenticatedStateQueueObservation,
  address: string,
): Promise<UTxO[]> => {
  const point = observationPoint(observation);
  const raw = required(await reads.addressUtxosAtPoint(address, point));
  return raw.map((output) => {
    const [txHash, index] = output.outRef.split("#");
    return {
      ...coreToTxOutput(CML.TransactionOutput.from_cbor_hex(output.outputCbor)),
      txHash: txHash!,
      outputIndex: Number(index),
    };
  });
};

export const readAvailabilitySnapshots = (
  reads: FollowerRawReads,
  deployment: SDKDa.DaAvailabilityDeployment,
  observation: WatcherAuthenticatedStateQueueObservation,
) => {
  const { contracts } = deployment;
  const address = (value: string) =>
    readAvailabilityAddress(reads, observation, value);
  const availability = address(
    contracts.availabilityChallenge.spendingScriptAddress,
  );
  // An empty detached scan on a quiet queue needs only the availability address.
  const load = async () => {
    const [availabilityUtxos, stateQueueUtxos, correctionLockUtxos, poolUtxos] =
      await settleAll([
        availability,
        address(contracts.stateQueue.spendingScriptAddress),
        address(contracts.correctionLock.spendingScriptAddress),
        address(contracts.daBondPool.spendingScriptAddress),
      ]);
    return {
      read: SDKDa.createDaAvailabilityChallengeSnapshotReader(deployment, {
        availabilityUtxos,
        stateQueueUtxos,
        correctionLockUtxos,
        poolUtxos,
      }),
      headers: new Map(
        observation.finalizedHeaders.map((header) => [
          header.headerHash,
          header,
        ]),
      ),
    };
  };
  let indexed: ReturnType<typeof load> | undefined;
  return { availability, load: () => (indexed ??= load()) };
};
