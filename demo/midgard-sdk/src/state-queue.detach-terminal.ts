import {
  type BuildTxWithRedeemer,
  Data,
  getAddressDetails,
  type UTxO,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";

import { encodeDaAvailabilityTerminalAccumulatorDatum } from "./availability-challenge.build-da-availability-challenge-datum-plan.js";
import {
  DaAvailabilitySpendRedeemer,
  daAvailabilityTerminalAccumulatorAssetName,
  DaAvailabilityTerminalAccumulatorDatum,
} from "./availability-challenge.da-availability-mint-redeemer-schema.js";
import { HUB_ORACLE_ASSET_NAME } from "./hub-oracle.js";
import { StateQueueNode } from "./ledger-state.js";
import { STATE_QUEUE_NODE_ASSET_NAME_PREFIX } from "./linked-list.js";
import type { StateQueueUTxO } from "./state-queue.state-queue-redeemer-schema.js";
import {
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

/** The terminal NFT of the removed node's own open challenge, if any. */
export const removedDaAvailabilityTerminalUnit = (
  removed: StateQueueUTxO,
  availabilityChallengePolicyId?: string,
): string | undefined => {
  const status = Data.castFrom(
    removed.datum.data,
    StateQueueNode,
  ).availability_challenge;
  if (status === null || !("Challenged" in status)) return undefined;
  if (!availabilityChallengePolicyId)
    throw new Error(
      "Missing availability challenge policy for a challenged queue removal",
    );
  return (
    availabilityChallengePolicyId +
    daAvailabilityTerminalAccumulatorAssetName(
      status.Challenged.challenge_asset_name,
    )
  );
};

/**
 * Both fraud correction and an ancestor timeout can burn a challenged node.
 * Keep the record and terminal NFT alive for settlement. The spend points to
 * the Hub reference and the one unchanged-value terminal continuation.
 */
export const detachTerminal = (
  removed: StateQueueUTxO,
  hub: UTxO,
  terminal?: UTxO,
  spendingRef?: UTxO,
) => {
  const policy = spendingRef?.scriptRef
    ? validatorToScriptHash(spendingRef.scriptRef)
    : undefined;
  const unit = removedDaAvailabilityTerminalUnit(removed, policy);
  if (unit === undefined) {
    if (terminal)
      throw new Error(
        "Cannot detach a terminal from an unchallenged queue node",
      );
    return undefined;
  }
  if (!terminal?.datum)
    throw new Error("Missing terminal for challenged queue removal");
  const credential = getAddressDetails(terminal.address).paymentCredential;
  const value = Data.from(
    terminal.datum,
    DaAvailabilityTerminalAccumulatorDatum,
  );
  if (
    !policy ||
    credential?.type !== "Script" ||
    credential.hash !== policy ||
    terminal.scriptRef != null ||
    terminal.datumHash != null ||
    terminal.assets[unit] !== 1n ||
    Object.keys(terminal.assets).length !== 2 ||
    terminal.assets.lovelace !== value.remaining_challenger_lovelace ||
    hub.assets[value.deployment_identity + HUB_ORACLE_ASSET_NAME] !== 1n ||
    removed.assetName !==
      STATE_QUEUE_NODE_ASSET_NAME_PREFIX + value.header_hash ||
    unit !==
      policy +
        daAvailabilityTerminalAccumulatorAssetName(
          value.challenge_asset_name,
        ) ||
    value.detached
  )
    throw new Error(
      "Terminal does not match the open challenge of the removed queue node",
    );
  const datum = encodeDaAvailabilityTerminalAccumulatorDatum({
    ...value,
    detached: true,
  });
  const redeemer: BuildTxWithRedeemer = (ctx) => {
    requireOwnSpendPurpose(ctx, terminal, "availability terminal");
    return Data.to(
      {
        DetachTerminal: {
          hub_oracle_ref_input_index: requireReferenceInputIndex(
            ctx,
            hub,
            "hub",
          ),
          terminal_output_index: requireUniqueOutputIndex(
            ctx.outputs,
            (o) =>
              o.assets[unit] === 1n &&
              o.assets.lovelace === terminal.assets.lovelace &&
              Object.keys(o.assets).length === 2 &&
              o.address === terminal.address &&
              outputDatumCborMatches(o, datum),
            "detached terminal",
          ),
        },
      },
      DaAvailabilitySpendRedeemer,
    );
  };
  return {
    input: terminal,
    redeemer,
    output: { address: terminal.address, assets: terminal.assets, datum },
  };
};
