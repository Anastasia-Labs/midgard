import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  CML,
  getAddressDetails,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  fetchReferenceScriptUtxosProgram,
  type ReferenceScriptTarget,
} from "../transactions/reference-scripts.js";
import { settlementCallError } from "./settlement-call.js";

export type SettlementReferenceBundle = Readonly<{
  deposit: SDKUsers.ReservePayoutReferenceScripts;
  withdrawal: SDKUsers.ReservePayoutReferenceScripts;
  reserve: SDKUsers.ReservePayoutReferenceScripts;
}>;

export type SettlementReferenceCache = {
  refs?: SettlementReferenceBundle;
};

export const fetchConfirmedRoot = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
): Effect.Effect<
  Readonly<{ utxo: UTxO; state: SDKCore.ConfirmedState; endTime: bigint }>,
  unknown
> =>
  SDKStateQueue.fetchConfirmedStateUTxOProgram(lucid, {
    stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
    stateQueuePolicyId: contracts.stateQueue.policyId,
  }).pipe(
    Effect.mapError((cause) =>
      settlementCallError("read state queue confirmed root", cause),
    ),
    Effect.map(({ utxo, state }) => ({
      utxo: utxo.utxo,
      state,
      endTime: state.endTime,
    })),
  );

export const readReadyLiveOrders = async <K extends "Deposit" | "Withdrawal">(
  lucid: LucidEvolution,
  history: SDKUsers.EventHistoryContracts,
  kind: K,
  confirmedEndTime: bigint,
  nowMs: bigint,
): Promise<
  readonly (K extends "Deposit"
    ? SDKUsers.DepositUTxO
    : SDKUsers.WithdrawalUTxO)[]
> => {
  const deployment = SDKUsers.eventHistoryDeploymentFromContracts(history);
  const nodeUtxos = await lucid.utxosAt(deployment.address);
  // Authenticate and validate the linked-list snapshot once, then filter
  // eligible anchors before opening payloads or fetching external retention.
  const nodes = SDKUsers.completeHistorySnapshot(
    SDKUsers.authenticateHistoryNodes(nodeUtxos, deployment),
  );
  const eligibleAnchors: SDKUsers.AuthenticatedHistoryNode[] = [];
  for (let i = 1; i < nodes.length; i += 1) {
    const pred = nodes[i - 1]!;
    const anchor = nodes[i]!;
    if (
      anchor.key === null ||
      anchor.node.payload === "RootContent" ||
      !("Order" in anchor.node.payload)
    ) {
      continue;
    }
    if (
      pred.node.protected_until > nowMs ||
      anchor.node.protected_until > nowMs
    ) {
      continue;
    }
    const facts = anchor.node.payload.Order.facts;
    if (facts.inclusion_time > confirmedEndTime) continue;
    eligibleAnchors.push(anchor);
  }
  if (eligibleAnchors.length === 0) return [];

  const needsRetention = eligibleAnchors.some(
    (anchor) =>
      anchor.node.payload !== "RootContent" &&
      "Order" in anchor.node.payload &&
      "External" in anchor.node.payload.Order.facts.location,
  );
  const retained = needsRetention
    ? await lucid.utxosAt(deployment.retentionAddress)
    : [];

  const openOrder = SDKUsers.historyOrderOpener(deployment, retained);
  const ready: (SDKUsers.DepositUTxO | SDKUsers.WithdrawalUTxO)[] = [];
  for (const anchor of eligibleAnchors) {
    const event = SDKUsers.historyEventFromPresence(
      openOrder(anchor),
      deployment,
    );
    if (event.kind === kind) ready.push(event);
  }
  return ready as unknown as readonly (K extends "Deposit"
    ? SDKUsers.DepositUTxO
    : SDKUsers.WithdrawalUTxO)[];
};

export const resolveCachedReferenceScripts = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
  referenceScriptsAddress: string,
  refCache: SettlementReferenceCache,
): Effect.Effect<SettlementReferenceBundle, unknown> =>
  Effect.gen(function* () {
    if (refCache.refs !== undefined) return refCache.refs;
    const history = SDKUsers.requireEventHistoryContracts(contracts);
    const targets: readonly ReferenceScriptTarget[] = [
      { name: "deposit spending", script: history.deposit.list.spendingScript },
      {
        name: "deposit history retirement",
        script: history.deposit.retirement.withdrawalScript,
      },
      {
        name: "withdrawal spending",
        script: history.withdrawal.list.spendingScript,
      },
      {
        name: "withdrawal history retirement",
        script: history.withdrawal.retirement.withdrawalScript,
      },
      { name: "reserve spending", script: contracts.reserve.spendingScript },
      { name: "reserve observer", script: contracts.reserve.withdrawalScript },
    ];
    const resolved = yield* fetchReferenceScriptUtxosProgram(
      lucid,
      referenceScriptsAddress,
      targets,
      contracts.referenceScriptAuth,
    );
    const byName = (name: string) =>
      resolved.find((entry) => entry.name === name)?.utxo;
    const bundle: SettlementReferenceBundle = {
      deposit: {
        depositSpending: byName("deposit spending"),
        historyRetirement: byName("deposit history retirement"),
      },
      withdrawal: {
        withdrawalSpending: byName("withdrawal spending"),
        historyRetirement: byName("withdrawal history retirement"),
        reserveSpending: byName("reserve spending"),
        reserveObserver: byName("reserve observer"),
      },
      reserve: {
        reserveSpending: byName("reserve spending"),
        reserveObserver: byName("reserve observer"),
      },
    };
    refCache.refs = bundle;
    return bundle;
  });

const txHasPaymentKeyWitness = (
  witnessSetCbor: string,
  paymentKeyHash: string,
): boolean => {
  if (witnessSetCbor === "") return false;
  let witnessSet: CML.TransactionWitnessSet | undefined;
  let vkeys: CML.VkeywitnessList | undefined;
  try {
    witnessSet = CML.TransactionWitnessSet.from_cbor_hex(witnessSetCbor);
    vkeys = witnessSet.vkeywitnesses();
    if (vkeys === undefined) return false;
    for (let i = 0; i < vkeys.len(); i += 1) {
      const witness = vkeys.get(i);
      const vkey = witness.vkey();
      const hash = vkey.hash();
      const match = hash.to_hex().toLowerCase() === paymentKeyHash;
      hash.free();
      vkey.free();
      witness.free();
      if (match) return true;
    }
    return false;
  } catch {
    return false;
  } finally {
    vkeys?.free();
    witnessSet?.free();
  }
};

/**
 * Counts mempool transactions signed by this settlement wallet's payment key.
 * Relying on the wallet's verified VKey witness (checked by `cardano-node` on
 * mempool admission) makes the count immune to third-party dust payments sent
 * directly to `walletAddress` while accurately counting chained own txs even
 * under a mempool-overlaid UTxO view.
 */
export const countOwnInFlightSettlementTxs = (
  pendingTxs: readonly PendingTransaction[],
  walletAddress: string,
): number => {
  const cred = getAddressDetails(walletAddress).paymentCredential;
  if (cred === undefined || cred.type !== "Key") return 0;
  const paymentKeyHash = cred.hash.toLowerCase();
  let count = 0;
  for (const tx of pendingTxs) {
    if (txHasPaymentKeyWitness(tx.witnessSetCbor, paymentKeyHash)) {
      count += 1;
    }
  }
  return count;
};
