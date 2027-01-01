import { Value } from "@al-ft/midgard-sdk/core";
import { valueToAssets } from "@al-ft/midgard-sdk/users";
import { Data } from "@lucid-evolution/lucid";

/**
 * A user event as the watcher's validation replay binds it: the deposit,
 * withdrawal or forced order an operator committed, read from the L1
 * follower's facts at a state-queue header's cutoff.
 */

export type WatcherUserEventKind = "deposit" | "withdrawal" | "forced_order";

export type WatcherUserEventNetwork =
  | "Mainnet"
  | "Preprod"
  | "Preview"
  | "Custom";

/** Where the event's originating output was admitted on L1. */
export type WatcherUserEventAdmission = Readonly<{
  blockHash: string;
  slot: string;
  blockNo: string;
  transactionHash: string;
  transactionIndex: string;
  outputIndex: string;
}>;

export type WatcherUserEvent = Readonly<{
  kind: WatcherUserEventKind;
  /** The event id: `OutputReference` CBOR (hex). */
  eventId: string;
  /** The event id as `txHash#index`. */
  nonceOutRef: string;
  /** The minting policy of the event's token: the list policy, or the tx-order policy. */
  policyId: string;
  /** The event token's asset name: the list key, or the tx-order nonce name. */
  assetNameHex: string;
  inclusionTime: string;
  /** The event (`DepositEvent`, `WithdrawalEvent` or `TxOrderEvent`), aiken-serialised CBOR. */
  eventCborHex: string;
  /** A deposit's original L1 assets (`Value` CBOR); null for the other kinds. */
  originalAssetsCborHex: string | null;
  admission: WatcherUserEventAdmission;
}>;

/** A deposit's original L1 assets, as the follower's event projection recorded them. */
export const watcherOriginalDepositAssets = (
  event: Pick<WatcherUserEvent, "kind" | "originalAssetsCborHex">,
) => {
  if (event.kind !== "deposit" || event.originalAssetsCborHex === null)
    throw new Error("Original deposit funds require a deposit event");
  return valueToAssets(Data.from(event.originalAssetsCborHex, Value));
};
