import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import {
  Constr,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { getLinkedListNodeViewFromUTxO } from "../linked-list.js";
import { HISTORY_RETIREMENT_VALIDITY_RANGE_MS } from "../reserve-payout.address-data-to-bech32.js";
import {
  getConfirmedStateFromStateQueueDatum,
  STATE_QUEUE_ROOT_ASSET_NAME,
} from "../state-queue.js";
import {
  EVENT_HISTORY_MAX_PROTECTION_TIME,
  type EventHistoryNode,
} from "../user-events/history.js";
import {
  type EventHistoryContracts,
  eventHistoryDeploymentFromContracts,
  requireEventHistoryContracts,
} from "../user-events/history-deployment.js";
import { historyEventFromPresence } from "../user-events/history-events.js";
import {
  authenticateHistoryNodes,
  completeHistorySnapshot,
  openHistoryOrder,
} from "../user-events/history-query.js";
import { assetsEqual } from "./assets.js";
import { HistoryRetirementProtectedError } from "./errors.js";
import * as SDK from "./primitives.js";

export type PreparedRemovalItem<TRequest> = {
  readonly request: TRequest;
  readonly event: SDK.DepositUTxO | SDK.WithdrawalUTxO;
  readonly settlement: UTxO;
  readonly retainedRef: UTxO | undefined;
};

export type PreparedRemovalSegment<TRequest> = {
  readonly predecessor: {
    readonly utxo: UTxO;
    readonly node: EventHistoryNode;
  };
  readonly continuedCbor: string;
  readonly items: readonly PreparedRemovalItem<TRequest>[];
};

export type PreparedRetirementBatch<TRequest> = {
  readonly history: EventHistoryContracts;
  readonly confirmed: UTxO;
  readonly segments: readonly PreparedRemovalSegment<TRequest>[];
  readonly orderedItems: readonly PreparedRemovalItem<TRequest>[];
  readonly uniqueSettlementRefs: readonly UTxO[];
  readonly uniqueExternalRefs: readonly UTxO[];
  readonly validFrom: number;
  readonly validTo: number;
};

/**
 * Resolves live authenticated history nodes, groups requested orders into
 * minimal maximal-contiguous-run `RemovalSegment`s, validates confirmation &
 * protection windows, and prepares updated predecessor inline datums.
 */
export const prepareHistoryRetirementBatch = async <
  TRequest extends {
    readonly settlementRefInput: UTxO;
  },
>(
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  kind: "Deposit" | "Withdrawal",
  requests: readonly TRequest[],
  getEvent: (req: TRequest) => SDK.DepositUTxO | SDK.WithdrawalUTxO,
  options: {
    readonly confirmedRefInput?: UTxO;
    readonly nowMs?: number;
  },
): Promise<PreparedRetirementBatch<TRequest>> => {
  if (requests.length === 0) {
    throw new Error(`At least one ${kind} order is required for retirement`);
  }
  const pair = requireEventHistoryContracts(contracts);
  const history = kind === "Deposit" ? pair.deposit : pair.withdrawal;
  const configured =
    kind === "Deposit" ? contracts.deposit : contracts.withdrawal;
  if (
    history.recipe.kind !== kind ||
    history.recipe.hubPolicyId !== contracts.hubOracle.policyId ||
    history.list.policyId !== configured.policyId ||
    history.list.spendingScriptAddress !== configured.spendingScriptAddress
  ) {
    throw new Error("History recipe differs from configured deployment");
  }

  const deployment = eventHistoryDeploymentFromContracts(history);
  const nodeUtxos = await lucid.utxosAt(deployment.address);
  const nodes = completeHistorySnapshot(
    authenticateHistoryNodes(nodeUtxos, deployment),
  );
  const anchorByKey = new Map(
    nodes
      .filter(
        (entry) =>
          entry.key !== null &&
          entry.node.payload !== "RootContent" &&
          "Order" in entry.node.payload,
      )
      .map((entry) => [entry.key!, entry]),
  );

  // Only fetch retention UTxOs if at least one requested order uses External carriage.
  const needsRetention = requests.some((request) => {
    const anchor = anchorByKey.get(getEvent(request).assetName);
    return (
      anchor !== undefined &&
      anchor.node.payload !== "RootContent" &&
      "Order" in anchor.node.payload &&
      "External" in anchor.node.payload.Order.facts.location
    );
  });
  const retained = needsRetention
    ? await lucid.utxosAt(deployment.retentionAddress)
    : [];

  const confirmedUnit =
    contracts.stateQueue.policyId + STATE_QUEUE_ROOT_ASSET_NAME;
  const confirmedCandidates =
    options.confirmedRefInput === undefined
      ? await lucid.utxosAtWithUnit(
          contracts.stateQueue.spendingScriptAddress,
          confirmedUnit,
        )
      : await lucid.utxosByOutRef([options.confirmedRefInput]);
  if (
    confirmedCandidates.length !== 1 ||
    confirmedCandidates[0]!.assets[confirmedUnit] !== 1n ||
    confirmedCandidates[0]!.address !==
      contracts.stateQueue.spendingScriptAddress ||
    confirmedCandidates[0]!.datum == null
  ) {
    throw new Error("Missing authenticated confirmed-state reference");
  }
  const confirmedNode = await Effect.runPromise(
    getLinkedListNodeViewFromUTxO(confirmedCandidates[0]!),
  );
  const confirmedState = await Effect.runPromise(
    getConfirmedStateFromStateQueueDatum(confirmedNode),
  );

  // Batch-fetch all unique settlement references in one RPC and authenticate each once.
  const uniqueSettlementRequests = new Map<string, UTxO>();
  for (const request of requests) {
    const refKey = outRefLabel(request.settlementRefInput);
    if (!uniqueSettlementRequests.has(refKey)) {
      uniqueSettlementRequests.set(refKey, request.settlementRefInput);
    }
  }
  const fetchedSettlements = await lucid.utxosByOutRef([
    ...uniqueSettlementRequests.values(),
  ]);
  const settlementByKey = new Map<string, UTxO>();
  for (const found of fetchedSettlements) {
    const refKey = outRefLabel(found);
    if (!uniqueSettlementRequests.has(refKey)) continue;
    if (
      found.datum == null ||
      found.address !== contracts.settlement.spendingScriptAddress ||
      Object.entries(found.assets).filter(
        ([unit, quantity]) =>
          unit.startsWith(contracts.settlement.policyId) && quantity === 1n,
      ).length !== 1
    ) {
      throw new Error("Missing current authenticated settlement reference");
    }
    Data.from(found.datum, SDK.SettlementDatum);
    settlementByKey.set(refKey, found);
  }
  if (settlementByKey.size !== uniqueSettlementRequests.size) {
    throw new Error("Missing current authenticated settlement reference");
  }

  const resolvedByKey = new Map<
    string,
    {
      readonly item: PreparedRemovalItem<TRequest>;
      readonly protectedUntil: bigint;
      readonly next: string | null;
    }
  >();

  for (const request of requests) {
    const requested = getEvent(request);
    if (requested.kind !== kind) {
      throw new Error(`Expected ${kind} order, received ${requested.kind}`);
    }
    if (resolvedByKey.has(requested.assetName)) {
      throw new Error(
        `Duplicate order key in retirement batch: ${requested.assetName}`,
      );
    }
    const anchor = anchorByKey.get(requested.assetName);
    if (anchor === undefined) {
      throw new Error("Event is no longer an authenticated live Order");
    }
    const presence = openHistoryOrder(anchor, deployment, retained);
    const event = historyEventFromPresence(presence, deployment);
    if (
      event.kind !== requested.kind ||
      aikenSerialisedPlutusDataCborPreservingMapOrder(
        plutusConstrFieldCbor(event.utxo.datum!, [3, 0]),
      ) !==
        aikenSerialisedPlutusDataCborPreservingMapOrder(
          plutusConstrFieldCbor(requested.utxo.datum!, [3, 0]),
        ) ||
      event.history.payloadCbor !== requested.history.payloadCbor ||
      !assetsEqual(event.originalAssets, requested.originalAssets)
    ) {
      throw new Error(
        "Authenticated event immutable facts or original Value changed",
      );
    }
    if (
      event.facts.inclusion_time <= 0n ||
      event.facts.inclusion_time > confirmedState.data.endTime
    ) {
      throw new Error("Event eligibility interval is not confirmed");
    }

    const settlement = settlementByKey.get(
      outRefLabel(request.settlementRefInput),
    )!;

    resolvedByKey.set(requested.assetName, {
      item: {
        request,
        event,
        settlement,
        retainedRef: presence.retainedDataUtxo,
      },
      protectedUntil: presence.anchor.node.protected_until,
      next: presence.anchor.node.next,
    });
  }

  // `completeHistorySnapshot` already verified full sorted list connectivity
  // (`nodes[i - 1].node.next === nodes[i].key`), so each node's predecessor is
  // simply `nodes[i - 1]`.
  const predecessorByNext = new Map<
    string,
    { readonly utxo: UTxO; readonly node: EventHistoryNode }
  >();
  for (let i = 1; i < nodes.length; i += 1) {
    predecessorByNext.set(nodes[i]!.key!, nodes[i - 1]!);
  }

  // Group into maximal contiguous runs: a key starts a new segment iff its
  // immediate predecessor is NOT itself being removed in this batch.
  const selectedKeys = new Set(resolvedByKey.keys());
  const rawSegments: {
    readonly predecessor: {
      readonly utxo: UTxO;
      readonly node: EventHistoryNode;
    };
    readonly keys: readonly string[];
    readonly finalNext: string | null;
  }[] = [];

  for (const key of selectedKeys) {
    const pred = predecessorByNext.get(key);
    if (pred === undefined) {
      throw new Error("Event has no current predecessor");
    }
    const predKey =
      pred.node.position === "Root" ? null : pred.node.position.Key[0];
    if (predKey !== null && selectedKeys.has(predKey)) {
      continue; // Part of a run started by an earlier key.
    }
    const runKeys: string[] = [];
    let cursor: string | null = key;
    while (cursor !== null && selectedKeys.has(cursor)) {
      runKeys.push(cursor);
      cursor = resolvedByKey.get(cursor)!.next;
    }
    rawSegments.push({
      predecessor: pred,
      keys: runKeys,
      finalNext: cursor,
    });
  }

  const coveredCount = rawSegments.reduce(
    (sum, seg) => sum + seg.keys.length,
    0,
  );
  if (coveredCount !== selectedKeys.size) {
    throw new Error("Selected history orders contain a cycle or missing link");
  }

  const now = options.nowMs ?? Date.now();
  if (!Number.isSafeInteger(now)) {
    throw new Error("Retirement clock must be a safe integer timestamp");
  }

  let protocolLower = 0n;
  for (const seg of rawSegments) {
    if (seg.predecessor.node.protected_until > protocolLower) {
      protocolLower = seg.predecessor.node.protected_until;
    }
    for (const key of seg.keys) {
      const pu = resolvedByKey.get(key)!.protectedUntil;
      if (pu > protocolLower) protocolLower = pu;
    }
  }
  if (protocolLower > BigInt(now)) {
    throw new HistoryRetirementProtectedError(
      protocolLower,
      now,
      history.recipe.protectionDurationMs,
    );
  }

  const desiredLower = Number(
    protocolLower > BigInt(now - 60_000) ? protocolLower : BigInt(now - 60_000),
  );
  // Round upward so slot conversion never backdates below protection.
  let lowerSlot = lucid.unixTimeToSlot(desiredLower);
  if (lucid.slotToUnixTime(lowerSlot) < desiredLower) lowerSlot++;
  const validFrom = lucid.slotToUnixTime(lowerSlot);
  const validTo = validFrom + HISTORY_RETIREMENT_VALIDITY_RANGE_MS;
  const upper =
    BigInt(lucid.slotToUnixTime(lucid.unixTimeToSlot(validTo))) - 1n;
  if (
    upper + history.recipe.protectionDurationMs >
    EVENT_HISTORY_MAX_PROTECTION_TIME
  ) {
    throw new Error("History protection exceeds funded encoding width");
  }

  const segments: PreparedRemovalSegment<TRequest>[] = [];
  const orderedItems: PreparedRemovalItem<TRequest>[] = [];
  const externalByKey = new Map<string, UTxO>();

  for (const seg of rawSegments) {
    const continuedCbor = replacePlutusConstrFieldCbor(
      replacePlutusConstrFieldCbor(
        seg.predecessor.utxo.datum!,
        [1],
        Data.to(
          seg.finalNext === null
            ? new Constr(1, [])
            : new Constr(0, [seg.finalNext]),
        ),
      ),
      [2],
      Data.to(upper + history.recipe.protectionDurationMs),
    );
    const items = seg.keys.map((key) => {
      const item = resolvedByKey.get(key)!.item;
      if (item.retainedRef !== undefined) {
        externalByKey.set(outRefLabel(item.retainedRef), item.retainedRef);
      }
      orderedItems.push(item);
      return item;
    });
    segments.push({
      predecessor: seg.predecessor,
      continuedCbor,
      items,
    });
  }

  return {
    history,
    confirmed: confirmedCandidates[0]!,
    segments,
    orderedItems,
    uniqueSettlementRefs: [...settlementByKey.values()],
    uniqueExternalRefs: [...externalByKey.values()],
    validFrom,
    validTo,
  };
};
