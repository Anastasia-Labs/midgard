import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect, Either } from "effect";

import {
  depositDataToEntry,
  withdrawalDataToEntry,
} from "../database/user-event-entries.js";
import * as Ledger from "../database/utils/ledger.js";
import { NodeConfig } from "../services/config.make-config.js";
import { Database } from "../services/database.js";
import {
  landedStateQueueUTxOs,
  readConfirmedMmrLeaves,
} from "../services/landed-state-queue.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  depositPayloadOf,
  withdrawalPayloadOf,
} from "./state-reconciliation.check-ledger-cache.js";
import {
  type DepositPayload,
  type JournalSummary,
  type L1ConfirmedMmrLeaf,
  type L1EventOrder,
  type L1QueueHeader,
  type L1StateView,
  type WithdrawalPayload,
} from "./state-reconciliation.compares.js";
import {
  describeError,
  toHex,
} from "./state-reconciliation.walk-merged-chain.js";

const decodeQueueHeader = (node: SDKStateQueue.StateQueueUTxO) =>
  Effect.gen(function* () {
    const headerHash = (yield* SDKStateQueue.headerHashFromStateQueueUTxO(
      node,
    )).toLowerCase();
    const decoded = yield* Effect.either(
      Effect.gen(function* () {
        const stateQueueNode = yield* SDK.getStateQueueNodeFromStateQueueDatum(
          node.datum,
        );
        const header = stateQueueNode.header;
        const recomputed = yield* SDK.hashBlockHeader(header);
        return {
          header,
          blockTimeMs: Number(stateQueueNode.block_time),
          recomputed,
          daStatus: SDK.daAvailabilityChallengeStatusKind(
            stateQueueNode.availability_challenge,
          ),
        };
      }),
    );
    if (Either.isLeft(decoded)) {
      return {
        outRef: outRefLabel(node.utxo),
        headerHash,
        recomputedHeaderHash: null,
        prevHeaderHash: null,
        endTimeMs: null,
        blockTimeMs: null,
        roots: null,
        daStatus: null,
        decodeError: describeError(decoded.left),
      } satisfies L1QueueHeader;
    }
    const { header, blockTimeMs, recomputed, daStatus } = decoded.right;
    return {
      outRef: outRefLabel(node.utxo),
      headerHash,
      recomputedHeaderHash: recomputed,
      prevHeaderHash: header.prevHeaderHash,
      endTimeMs: Number(header.endTime),
      blockTimeMs,
      roots: {
        utxos: header.utxosRoot,
        deposits: header.depositsRoot,
        withdrawals: header.withdrawalsRoot,
        forcedTransactions: header.forcedTransactionsRoot,
        transactions: header.transactionsRoot,
      },
      daStatus,
      decodeError: null,
    } satisfies L1QueueHeader;
  });

/** One read of every L1 collection the checks compare. */
export const collectL1StateView: Effect.Effect<
  L1StateView,
  unknown,
  Lucid | MidgardContracts | NodeConfig | Database
> = Effect.gen(function* () {
  const { api: lucid } = yield* Lucid;
  const contracts = yield* MidgardContracts;
  const nodeConfig = yield* NodeConfig;
  // The queue as the node's follower landed it.
  const queue = yield* landedStateQueueUTxOs(
    contracts.stateQueue,
    "state reconciliation",
  );
  const rootNode = queue[0];
  if (rootNode === undefined || rootNode.datum.key !== "Empty") {
    return yield* Effect.fail(
      new Error("L1 state queue has no confirmed-state root node"),
    );
  }
  const confirmed = yield* SDKStateQueue.getConfirmedStateFromStateQueueDatum(
    rootNode.datum,
  );
  const unmerged = yield* Effect.forEach(queue.slice(1), decodeQueueHeader, {
    concurrency: 1,
  });
  const eventHistory = SDKUsers.requireEventHistoryContracts(contracts);
  const depositUtxos = yield* SDKUsers.fetchDepositUTxOsProgram(
    lucid,
    SDKUsers.eventHistoryDeploymentFromContracts(eventHistory.deposit),
  );
  const deposits = yield* Effect.forEach(depositUtxos, (utxo) =>
    Effect.either(depositDataToEntry(utxo, nodeConfig.NETWORK)).pipe(
      Effect.map(
        (result): L1EventOrder<DepositPayload> => ({
          outRef: outRefLabel(utxo.utxo),
          payload: Either.isRight(result)
            ? depositPayloadOf(result.right)
            : null,
          decodeError: Either.isLeft(result)
            ? describeError(result.left)
            : null,
        }),
      ),
    ),
  );
  const withdrawalUtxos = yield* SDKUsers.fetchWithdrawalUTxOsProgram(
    lucid,
    SDKUsers.eventHistoryDeploymentFromContracts(eventHistory.withdrawal),
  );
  const withdrawals = yield* Effect.forEach(withdrawalUtxos, (utxo) =>
    Effect.either(
      withdrawalDataToEntry({
        ...utxo,
        location: utxo.utxo,
        payloadCbor: utxo.history.payloadCbor,
      }),
    ).pipe(
      Effect.map(
        (result): L1EventOrder<WithdrawalPayload> => ({
          outRef: outRefLabel(utxo.utxo),
          payload: Either.isRight(result)
            ? withdrawalPayloadOf(result.right)
            : null,
          decodeError: Either.isLeft(result)
            ? describeError(result.left)
            : null,
        }),
      ),
    ),
  );
  const confirmedMmrLeaves: readonly L1ConfirmedMmrLeaf[] =
    (yield* readConfirmedMmrLeaves()).map((leaf) => ({
      leafIndex: leaf.leafIndex,
      headerHash: leaf.headerHash,
      withdrawalsRoot: leaf.withdrawalsRoot,
      forcedTransactionsRoot: leaf.forcedTransactionsRoot,
    }));
  return {
    confirmed: {
      outRef: outRefLabel(rootNode.utxo),
      headerHash: confirmed.data.headerHash,
      utxoRoot: confirmed.data.utxoRoot,
      endTimeMs: Number(confirmed.data.endTime),
      eventBlocksCount: Number(confirmed.data.eventBlocksCount),
      mmrRoot: confirmed.data.mmrRoot,
    },
    unmerged,
    deposits,
    withdrawals,
    confirmedMmrLeaves,
  };
});

/**
 * Identity of an L1 read: every UTxO position plus the confirmed header. Two
 * reads with equal fingerprints observed the same L1 state for the checks.
 */
export const l1Fingerprint = (view: L1StateView): string =>
  JSON.stringify([
    view.confirmed.outRef,
    view.confirmed.headerHash,
    view.confirmed.eventBlocksCount,
    view.confirmed.mmrRoot,
    view.unmerged.map((h) => h.outRef),
    view.deposits.map((d) => d.outRef).sort(),
    view.withdrawals.map((w) => w.outRef).sort(),
    view.confirmedMmrLeaves.length,
  ]);

export type JournalRow = {
  readonly header_hash: Buffer;
  readonly status: string;
  readonly base_tail_header_hash: Buffer;
  readonly base_utxos_root: string;
  readonly expected_utxos_root: string;
  readonly expected_deposits_root: string;
  readonly expected_withdrawals_root: string;
  readonly expected_forced_transactions_root: string;
  readonly expected_transactions_root: string;
  readonly prepared_tx_hash: Buffer | null;
  readonly intended_tx_hash: Buffer | string | null;
  readonly header_cbor: Buffer | null;
};

export const headerEndTimeMs = (cbor: Buffer | null): number | null => {
  if (cbor === null || cbor.length === 0) return null;
  try {
    const header = LucidData.from(toHex(cbor), SDK.Header) as SDK.Header;
    return Number(header.endTime);
  } catch {
    return null;
  }
};

export const entriesMap = (
  entries: readonly Ledger.Entry[],
): Map<string, string> =>
  new Map(
    entries.map((entry) => [
      toHex(entry[Ledger.Columns.OUTREF]),
      toHex(entry[Ledger.Columns.OUTPUT]),
    ]),
  );

export const chainFrom = (
  headerHash: string,
  confirmedRoot: string,
  journals: ReadonlyMap<string, JournalSummary>,
): string[] => {
  const chain: string[] = [];
  let current = journals.get(headerHash);
  while (current !== undefined && chain.length <= journals.size) {
    chain.push(current.headerHash);
    if (current.baseUtxosRoot === confirmedRoot) break;
    current = journals.get(current.baseTailHeaderHash);
  }
  return chain.reverse();
};
