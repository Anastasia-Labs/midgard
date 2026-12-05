import type * as SDK from "@al-ft/midgard-sdk/core";
import {
  type Network,
  paymentCredentialOf,
  type TxSignBuilder,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type NoInlineSubmitDefer,
  TxSignError,
  TxSubmitError,
} from "../../transactions/utils.await-required-output-visibility.js";
import type { CommitTimingDueWork } from "../utils/scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";

/** Whether a no-inline defer left anything to resubmit. */
export const commitSubmitDeferMessage = (defer: NoInlineSubmitDefer) =>
  `Commit block submit deferred in no-inline mode (${defer.kind}, current slot ${defer.currentSlot.toString()}, target slot ${defer.targetSlot.toString()}, due slot ${defer.dueSlot.toString()}): ${
    defer.kind === "pre_submit_validity"
      ? "before its signed intent was persisted; nothing was sent"
      : "the provider refused its persisted signed intent as not yet valid; the signed intent is retained for rebroadcast of its exact bytes"
  }`;

/** The commit's deferred submit as an error that carries the due slot. */
export const commitSubmitDeferError = (
  defer: NoInlineSubmitDefer,
  headerHash: string,
) =>
  new TxSubmitError({
    message: commitSubmitDeferMessage(defer),
    txHash: headerHash,
    dueSlot: defer.dueSlot,
    cause: defer,
  });

export type BuiltCommitTx = {
  readonly preparedTxHash: string;
  readonly newHeaderHash: string;
  readonly newHeader: SDK.Header;
  readonly newHeaderCbor: Buffer;
  readonly daCommitProof: SDK.DaCommitProof;
  readonly daPayloadCbor?: Buffer;
  /** The header's covered window end. */
  readonly blockEndTimeMs: number;
  /** The node's `block_time`: the commit's inclusive validity upper bound. */
  readonly blockTimeMs: number;
  readonly txValidFromMs: number;
  readonly txValidToMs: number;
  readonly signAndSubmitProgram: Effect.Effect<
    string,
    TxSignError | TxSubmitError
  >;
  readonly txSize: number;
};

export type CommitBuildResult = BuiltCommitTx | CommitTimingDueWork;

export type PrepareDaCommitProofFn<E = never, R = never> = (input: {
  readonly headerHash: string;
  readonly header: SDK.Header;
  readonly blockEndTimeMs: number;
  readonly blockTimeMs: number;
}) => Effect.Effect<
  {
    readonly daCommitProof: SDK.DaCommitProof;
    readonly daPayloadCbor?: Buffer;
  },
  E,
  R
>;

/** Co-signs `txBuilder` with `celestiaAuthoritySeedPhrase` for any extra required signers distinct from `operatorKeyHash`. */
export const coSignCommitExtraSigners = ({
  txBuilder,
  extraRequiredSigners,
  operatorKeyHash,
  network,
  celestiaAuthoritySeedPhrase,
}: {
  readonly txBuilder: TxSignBuilder;
  readonly extraRequiredSigners?: readonly string[];
  readonly operatorKeyHash: string;
  readonly network: Network;
  readonly celestiaAuthoritySeedPhrase?: string;
}): Effect.Effect<void, TxSignError> => {
  const extraSigners = (extraRequiredSigners ?? []).filter(
    (keyHash) => keyHash !== operatorKeyHash,
  );
  if (extraSigners.length === 0) return Effect.void;
  return Effect.try({
    try: () => {
      const seed = (celestiaAuthoritySeedPhrase ?? "").trim();
      if (seed.length === 0) {
        throw new Error(
          `Commit requires celestia_authority signature(s) [${extraSigners.join(", ")}] distinct from operator ${operatorKeyHash}; set MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE`,
        );
      }
      const wallet = walletFromSeed(seed, { network });
      const hash = paymentCredentialOf(wallet.address).hash.toLowerCase();
      for (const required of extraSigners) {
        if (required !== hash) {
          throw new Error(
            `MIDGARD_CELESTIA_AUTHORITY_SEED_PHRASE derives ${hash}, not required celestia_authority ${required}`,
          );
        }
      }
      txBuilder.sign.withPrivateKey(wallet.paymentKey);
    },
    catch: (cause) =>
      new TxSignError({
        message: `Failed to co-sign commit tx with celestia_authority: ${String(cause)}`,
        cause,
        txHash: txBuilder.toHash(),
      }),
  });
};
