import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  fetchReferenceScriptUtxosProgram,
  type ReferenceScriptTarget,
} from "../transactions/reference-scripts.js";
import { settlementCall } from "./settlement-call.js";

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
): Effect.Effect<Readonly<{ utxo: UTxO; endTime: bigint }>, unknown> =>
  Effect.gen(function* () {
    const rootUnit =
      contracts.stateQueue.policyId + SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME;
    const candidates = yield* settlementCall(
      "read state queue confirmed root",
      () =>
        lucid.utxosAtWithUnit(
          contracts.stateQueue.spendingScriptAddress,
          rootUnit,
        ),
    );
    const matches = candidates.filter((u) => (u.assets[rootUnit] ?? 0n) === 1n);
    if (matches.length !== 1) {
      return yield* Effect.fail(
        new Error(
          `Expected 1 confirmed state queue root UTxO, found ${matches.length}`,
        ),
      );
    }
    const utxo = matches[0]!;
    const node = yield* SDKCore.getLinkedListNodeViewFromUTxO(utxo);
    const confirmed =
      yield* SDKStateQueue.getConfirmedStateFromStateQueueDatum(node);
    return { utxo, endTime: confirmed.data.endTime };
  });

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

  const ready: (SDKUsers.DepositUTxO | SDKUsers.WithdrawalUTxO)[] = [];
  for (const anchor of eligibleAnchors) {
    const presence = SDKUsers.openHistoryOrder(anchor, deployment, retained);
    const event = SDKUsers.historyEventFromPresence(presence, deployment);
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
