import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { fromHex } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  PendingBlockFinalizationsDB,
  StateQueueMutationLeasesDB,
} from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import type { LedgerDelta } from "../../mpf/ledger-delta.js";
import {
  type ContractDeploymentIdentityValue,
  type Database,
} from "../../services/index.js";
import {
  serializeStateQueueUTxO,
  type WorkerInput,
} from "../utils/commit-block-header.js";
import {
  fetchExpectedStateQueueTailLocal,
  getConfirmedStateFromStateQueueDatumLocal,
  getHeaderFromStateQueueDatumLocal,
  stateQueueBaseHeaderHash,
  stateQueueOutRef,
} from "./state-queue.js";

const baseRootsFromStateQueueTail = (
  latestBlock: SDKStateQueue.StateQueueUTxO,
  _consensusProfile: ContractDeploymentIdentityValue["consensusProfile"],
): Effect.Effect<
  PendingBlockFinalizationsDB.PendingBlockFinalizationMetadata["baseRoots"],
  SDK.DataCoercionError,
  never
> =>
  Effect.gen(function* () {
    if (latestBlock.datum.key === "Empty") {
      const { data: confirmedState } =
        yield* getConfirmedStateFromStateQueueDatumLocal(latestBlock.datum);
      return {
        utxosRoot: confirmedState.utxoRoot,
        forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
        withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      };
    }

    const header = yield* getHeaderFromStateQueueDatumLocal(latestBlock.datum);
    return {
      utxosRoot: header.utxosRoot,
      forcedTransactionsRoot: header.forcedTransactionsRoot,
      transactionsRoot: header.transactionsRoot,
      depositsRoot: header.depositsRoot,
      withdrawalsRoot: header.withdrawalsRoot,
    };
  });

/**
 * The ledger delta a journal records: the block's transition delta, once its
 * selected base is the base the state queue recorded. A block selected on
 * another base is never journaled.
 */
export const resolvePendingJournalLedgerState = ({
  recordedBaseUtxosRoot,
  selectedBaseUtxosRoot,
  transitionDelta,
}: {
  readonly recordedBaseUtxosRoot: string;
  readonly selectedBaseUtxosRoot: string;
  readonly transitionDelta: LedgerDelta;
}): Effect.Effect<
  {
    readonly ledgerDelta: LedgerDelta;
  },
  DatabaseError
> =>
  recordedBaseUtxosRoot === selectedBaseUtxosRoot
    ? Effect.succeed({ ledgerDelta: transitionDelta })
    : Effect.fail(
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message:
            "Refusing to journal ledger state whose selected MPF base differs from the recorded state-queue base",
          cause: `recorded_base_root=${recordedBaseUtxosRoot},selected_base_root=${selectedBaseUtxosRoot}`,
        }),
      );

export const buildPendingJournalMetadata = ({
  latestBlock,
  workerInput,
  blockEndTimeMs,
  expectedRoots,
  expectedCounts,
  consensusProfile,
  hubOraclePolicyId,
}: {
  readonly latestBlock: SDKStateQueue.StateQueueUTxO;
  readonly workerInput: WorkerInput;
  readonly blockEndTimeMs: number;
  readonly expectedRoots: PendingBlockFinalizationsDB.PendingBlockFinalizationMetadata["expectedRoots"];
  readonly expectedCounts: PendingBlockFinalizationsDB.PendingBlockFinalizationMetadata["expectedCounts"];
  readonly consensusProfile: ContractDeploymentIdentityValue["consensusProfile"];
  readonly hubOraclePolicyId: string;
}): Effect.Effect<
  PendingBlockFinalizationsDB.PendingBlockFinalizationMetadata,
  | SDK.CmlUnexpectedError
  | SDK.CborSerializationError
  | SDK.DataCoercionError
  | SDK.HashingError
  | DatabaseError,
  never
> =>
  Effect.gen(function* () {
    const stateQueueLeaseToken =
      yield* requireStateQueueLeaseToken(workerInput);
    const serializedBase = yield* serializeStateQueueUTxO(latestBlock);
    const baseHeaderHash = yield* stateQueueBaseHeaderHash(latestBlock);
    const baseTailOutRef = stateQueueOutRef(latestBlock);
    const baseRoots = yield* baseRootsFromStateQueueTail(
      latestBlock,
      consensusProfile,
    );
    return {
      hubOraclePolicyId,
      consensusProfileId: consensusProfile.profileId,
      stateQueueLeaseToken,
      baseSnapshotId:
        workerInput.data.baseSnapshotId ??
        `worker:${baseTailOutRef}:${workerInput.data.currentBlockStartTimeMs}:${blockEndTimeMs}`,
      baseTailOutRef,
      baseTailHeaderHash: Buffer.from(fromHex(baseHeaderHash)),
      baseTailDatumCbor: serializedBase.datum,
      baseRoots,
      blockStartTime: new Date(workerInput.data.currentBlockStartTimeMs),
      expectedRoots,
      expectedCounts,
    };
  });

const requireStateQueueLeaseToken = (
  workerInput: WorkerInput,
): Effect.Effect<string, DatabaseError> =>
  Effect.gen(function* () {
    const token = workerInput.data.stateQueueLeaseToken;
    if (token === undefined || token.length <= 0) {
      return yield* Effect.fail(
        new DatabaseError({
          table: StateQueueMutationLeasesDB.tableName,
          message:
            "Refusing to build or submit a block commitment without a state-queue mutation lease token",
          cause: `base_snapshot_id=${workerInput.data.baseSnapshotId ?? "missing"}`,
        }),
      );
    }
    return token;
  });

export const assertLiveTailCommitBase = (
  contracts: SDK.MidgardValidators,
  expectedTail: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<void, SDKStateQueue.StateQueueError, SqlClient.SqlClient> =>
  Effect.gen(function* () {
    const liveTail = yield* fetchExpectedStateQueueTailLocal(
      {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      },
      expectedTail,
    );
    const expectedOutRef = stateQueueOutRef(expectedTail);
    const liveOutRef = stateQueueOutRef(liveTail);
    if (expectedOutRef !== liveOutRef) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Commit base is stale; aborting block build before creating a pending journal",
          cause: `expected_tail=${expectedOutRef},live_tail=${liveOutRef}`,
        }),
      );
    }
  });

export const resolveLiveTailCommitBase = (
  contracts: SDK.MidgardValidators,
  expectedTail: SDKStateQueue.StateQueueUTxO,
  _consensusProfile: ContractDeploymentIdentityValue["consensusProfile"],
): Effect.Effect<
  SDKStateQueue.StateQueueUTxO,
  | SDK.LucidError
  | SDKStateQueue.StateQueueError
  | SDK.DataCoercionError
  | SDK.HashingError,
  SqlClient.SqlClient
> =>
  Effect.gen(function* () {
    const liveTail = yield* fetchExpectedStateQueueTailLocal(
      {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      },
      expectedTail,
    );
    const expectedOutRef = stateQueueOutRef(expectedTail);
    const liveOutRef = stateQueueOutRef(liveTail);
    if (expectedOutRef === liveOutRef) {
      return expectedTail;
    }

    const expectedHeaderHash = yield* stateQueueBaseHeaderHash(expectedTail);
    const liveHeaderHash = yield* stateQueueBaseHeaderHash(liveTail);
    if (expectedHeaderHash === liveHeaderHash) {
      yield* Effect.logWarning(
        `🔹 Commit base tail was replaced without advancing the logical header; rebuilding on live tail ${liveOutRef} instead of stale tail ${expectedOutRef}.`,
      );
      return liveTail;
    }

    return yield* Effect.fail(
      new SDKStateQueue.StateQueueError({
        message:
          "Commit base is stale; aborting block build before creating a pending journal",
        cause: `expected_tail=${expectedOutRef},live_tail=${liveOutRef},expected_header=${expectedHeaderHash},live_header=${liveHeaderHash}`,
      }),
    );
  });

export const revalidateStateQueueLease = (
  workerInput: WorkerInput,
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.gen(function* () {
    const token = yield* requireStateQueueLeaseToken(workerInput);
    yield* StateQueueMutationLeasesDB.revalidate(token);
  });
