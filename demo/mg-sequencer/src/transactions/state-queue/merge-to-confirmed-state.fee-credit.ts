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

export const feeCreditSpentUtxo = (feeCredit: SDK.MergeFeeCreditPlan): UTxO =>
  feeCredit.kind === "credit-existing"
    ? feeCredit.feeAccountNode.utxo
    : feeCredit.anchorNode.utxo;

type FeeHeader = Pick<SDK.Header, "operatorVkey" | "totalFees">;

// Existing accounts may all be credited together. Inserting a new account
// mints under the fee policy, so that batch can only pay that producer.
export const planMergeFeeCredits = (
  headers: readonly FeeHeader[],
  accounts: readonly SDK.FeeAccountNode[],
) =>
  Effect.gen(function* () {
    const feeCredits = new Map<string, SDK.MergeFeeCreditPlan>();
    let creating = false;
    for (const [index, header] of headers.entries()) {
      const producer = header.operatorVkey;
      if (header.totalFees === 0n || feeCredits.has(producer)) continue;
      if (creating) return { length: index, feeCredits };
      const plan = yield* SDK.resolveMergeFeeCreditPlan(accounts, producer);
      creating = plan.kind === "create-and-credit";
      if (creating && feeCredits.size > 0) return { length: index, feeCredits };
      feeCredits.set(producer, plan);
    }
    return { length: headers.length, feeCredits };
  });

export const resolveMergeFeeCredits = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "feeAccounts">,
  headers: readonly FeeHeader[],
) =>
  Effect.gen(function* () {
    const accounts = headers.some((h) => h.totalFees > 0n)
      ? yield* SDK.fetchFeeAccountNodesProgram(lucid, {
          feeAccountsAddress: contracts.feeAccounts.spendingScriptAddress,
          feeAccountsPolicyId: contracts.feeAccounts.policyId,
        })
      : [];
    return yield* planMergeFeeCredits(headers, accounts);
  }).pipe(
    Effect.mapError(
      (cause) =>
        new SDKStateQueue.StateQueueError({
          message: "Failed to resolve fee accounts for the merge prefix",
          cause,
        }),
    ),
  );
