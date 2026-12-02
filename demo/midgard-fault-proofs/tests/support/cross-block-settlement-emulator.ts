import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  type Emulator,
  type LucidEvolution,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect, Either } from "effect";

import type { ReferenceScriptPublishingContracts } from "./emulator/reference-script-publisher.js";
import {
  publishPlainReferenceScriptUtxo,
  publishStateQueueYieldReferenceScript,
} from "./emulator/reference-scripts.js";

/** The deployment pieces settlement reads: real state-queue, merge yield and
 * settlement scripts over the scaffold DA policy. */
export type QueueSettlementSubject = {
  readonly contracts: ReferenceScriptPublishingContracts;
  readonly funderLucid: LucidEvolution;
  readonly emulator: Emulator;
};

const queueFetchConfig = (h: QueueSettlementSubject) => ({
  stateQueueAddress: h.contracts.stateQueue.spendingScriptAddress,
  stateQueuePolicyId: h.contracts.stateQueue.policyId,
});

/** Pre-commit DA blocks already carry their `da_commitment` at commit time
 * and permit merging without any post-commit DA attachment transaction. */
export const publishOldestQueueHeaderDa = async (
  _h: QueueSettlementSubject,
): Promise<void> => {
  // No-op under pre-commit DA: committed nodes already satisfy merge DA checks.
};

/** Build (not submit) the merge of the oldest queued header once it is
 * mature. `presentedNode` replaces only the off-chain view the builder
 * inspects; the spent UTxO, and so what the validators see, stays the real
 * one. */
export const buildOldestQueueHeaderMerge = async (
  h: QueueSettlementSubject,
  {
    presentedNode,
  }: {
    readonly presentedNode?: (node: SDK.StateQueueNode) => SDK.StateQueueNode;
  } = {},
) => {
  const config = queueFetchConfig(h);
  const mergeRef = (
    await publishStateQueueYieldReferenceScript({
      lucid: h.funderLucid,
      contracts: h.contracts,
      arm: "merge",
    })
  ).utxo;
  const mintRef = (
    await publishPlainReferenceScriptUtxo({
      lucid: h.funderLucid,
      script: h.contracts.settlement.mintingScript,
      label: "real settlement mint",
    })
  ).utxo;
  const stateMintRef = (
    await publishPlainReferenceScriptUtxo({
      lucid: h.funderLucid,
      script: h.contracts.stateQueue.mintingScript,
      label: "real state mint",
    })
  ).utxo;
  const stateSpendRef = (
    await publishPlainReferenceScriptUtxo({
      lucid: h.funderLucid,
      script: h.contracts.stateQueue.spendingScript,
      label: "real state spend",
    })
  ).utxo;
  const hub = (
    await h.funderLucid.utxosAtWithUnit(
      h.contracts.hubOracle.spendingScriptAddress,
      toUnit(h.contracts.hubOracle.policyId, SDK.HUB_ORACLE_ASSET_NAME),
    )
  )[0]!;
  const correction = await Effect.runPromise(
    SDK.fetchCorrectionLockUTxOProgram(h.funderLucid, {
      correctionLockAddress: h.contracts.correctionLock.spendingScriptAddress,
      hubOraclePolicyId: h.contracts.hubOracle.policyId,
    }),
  );
  h.emulator.awaitSlot(604_900);
  const pair = await Effect.runPromise(
    SDKStateQueue.fetchConfirmedStateAndItsLinkProgram(h.funderLucid, config),
  );
  const firstBlockUTxO =
    presentedNode === undefined
      ? pair.link
      : {
          ...pair.link,
          datum: {
            ...pair.link.datum,
            data: SDK.castStateQueueNodeToData(
              presentedNode(
                Effect.runSync(
                  SDK.getStateQueueNodeFromStateQueueDatum(pair.link.datum),
                ),
              ),
            ) as SDK.LinkedListNodeView["data"],
          },
        };
  const merged = await Effect.runPromise(
    Effect.either(
      SDKStateQueue.buildMergeToConfirmedStateTxProgram({
        lucid: h.funderLucid,
        fetchConfig: config,
        contracts: h.contracts,
        confirmedUTxO: pair.confirmed,
        firstBlockUTxO,
        validFrom: h.emulator.now() - 1000,
        hubOracleRefInput: hub,
        correctionLockRefInput: correction,
        stateQueueMergeYieldRefInput: mergeRef,
        referenceScripts: {
          settlementMinting: mintRef,
          stateQueueMinting: stateMintRef,
          stateQueueSpending: stateSpendRef,
        },
      }),
    ),
  );
  // Surface the evaluator's own report, which the builder keeps in `cause`.
  if (Either.isLeft(merged))
    throw new Error(
      `${merged.left.message}: ${JSON.stringify(merged.left.cause)}`,
    );
  return merged.right;
};

export const settleOldestCrossBlockHeader = async (
  h: QueueSettlementSubject,
) => {
  await publishOldestQueueHeaderDa(h);
  const merged = await buildOldestQueueHeaderMerge(h);
  await h.funderLucid.awaitTx(
    await (await merged.tx.sign.withWallet().complete()).submit(),
  );
  return merged;
};
