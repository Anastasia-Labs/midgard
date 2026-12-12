import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import type { LucidEvolution, Script, UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  referenceScriptByName,
  type ReferenceScriptResolved,
} from "../reference-scripts.js";

export const feeCreditReferenceScriptSpecs = (
  contracts: Pick<SDK.MidgardValidators, "feeAccounts">,
  feeCredit: SDK.MergeFeeCreditPlan | undefined,
): readonly { readonly name: string; readonly script: Script }[] =>
  feeCredit === undefined
    ? []
    : [
        {
          name: "fee-accounts spending",
          script: contracts.feeAccounts.spendingScript,
        },
        ...(feeCredit.kind === "create-and-credit"
          ? [
              {
                name: "fee-accounts minting",
                script: contracts.feeAccounts.mintingScript,
              },
            ]
          : []),
      ];

export const feeCreditReferenceScripts = (
  resolved: readonly ReferenceScriptResolved[],
  feeCredit: SDK.MergeFeeCreditPlan | undefined,
): Pick<
  SDKStateQueue.StateQueueMergeReferenceScripts,
  "feeAccountsSpending" | "feeAccountsMinting"
> =>
  feeCredit === undefined
    ? {}
    : {
        feeAccountsSpending: referenceScriptByName(
          resolved,
          "fee-accounts spending",
        ),
        ...(feeCredit.kind === "create-and-credit"
          ? {
              feeAccountsMinting: referenceScriptByName(
                resolved,
                "fee-accounts minting",
              ),
            }
          : {}),
      };

export const feeCreditSpentUtxos = (
  feeCredit: SDK.MergeFeeCreditPlan | undefined,
): readonly UTxO[] =>
  feeCredit === undefined
    ? []
    : [
        feeCredit.kind === "credit-existing"
          ? feeCredit.feeAccountNode.utxo
          : feeCredit.anchorNode.utxo,
      ];

export const resolveMergeFeeCreditForHeader = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "feeAccounts">,
  header: Pick<SDK.Header, "totalFees" | "operatorVkey">,
): Effect.Effect<
  SDK.MergeFeeCreditPlan | undefined,
  SDKStateQueue.StateQueueError
> =>
  Effect.gen(function* () {
    if (header.totalFees <= 0n) return undefined;
    const feeAccountNodes = yield* SDK.fetchFeeAccountNodesProgram(lucid, {
      feeAccountsAddress: contracts.feeAccounts.spendingScriptAddress,
      feeAccountsPolicyId: contracts.feeAccounts.policyId,
    }).pipe(
      Effect.mapError(
        (cause) =>
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to fetch fee-account linked-list nodes for fee-bearing merge transaction",
            cause,
          }),
      ),
    );
    return yield* SDK.resolveMergeFeeCreditPlan(
      feeAccountNodes,
      header.operatorVkey,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to resolve fee-credit plan for fee-bearing merge transaction",
            cause,
          }),
      ),
    );
  });
