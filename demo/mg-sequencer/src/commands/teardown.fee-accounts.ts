import { Effect } from "effect";

import type { IntentJournal } from "../services/intent-journal.js";
import type { Lucid } from "../services/lucid.js";
import type { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  claimOwnL2FeesProgram,
  closeOwnEmptyFeeAccountProgram,
} from "../transactions/fee-accounts/claim-l2-fees.js";
import type { TeardownPhaseResult } from "./teardown.actions.js";

export type TeardownFeeAccountSummary = Readonly<{
  accruedLovelace: string;
  minAdaLovelace: string;
}>;

/**
 * Phase 3b of deployment teardown: claims this operator's accrued L2 fees from
 * the L1 reserve and closes their empty `fee_accounts` node to reclaim min-ADA.
 */
export const runOperatorFeeAccountTeardownPhase = ({
  ownFeeAccount,
  execute,
}: {
  readonly ownFeeAccount: TeardownFeeAccountSummary | undefined;
  readonly execute: boolean;
}): Effect.Effect<
  TeardownPhaseResult,
  Error,
  Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    if (ownFeeAccount === undefined) {
      return {
        phase: "3b.operator-fee-account",
        status: "skipped",
        lovelace: "0",
        detail: "This operator key has no on-chain L2 fee account node",
      };
    }
    const ownAccrued = BigInt(ownFeeAccount.accruedLovelace);
    const ownNodeMinAda = BigInt(ownFeeAccount.minAdaLovelace);
    const totalReclaimable = (ownAccrued + ownNodeMinAda).toString();
    if (!execute) {
      return {
        phase: "3b.operator-fee-account",
        status: "ready",
        lovelace: totalReclaimable,
        detail:
          ownAccrued > 0n
            ? `Operator fee account holds ${ownAccrued.toString()} accrued lovelace (+ ${ownNodeMinAda.toString()} min-ADA); will claim-l2-fees then close-fee-account`
            : `Operator fee account is empty (${ownNodeMinAda.toString()} min-ADA); will run close-fee-account`,
      };
    }
    const txHashes: string[] = [];
    let blockedDetail: string | undefined;
    if (ownAccrued > 0n) {
      const claimRes = yield* claimOwnL2FeesProgram();
      if (claimRes.status === "claimed") {
        txHashes.push(claimRes.txHash);
      } else if (claimRes.status === "skipped_insufficient_reserve_liquidity") {
        blockedDetail = `Cannot claim ${ownAccrued.toString()} accrued lovelace: insufficient clean reserve liquidity`;
      } else if (claimRes.status === "skipped_in_flight") {
        blockedDetail = `Cannot claim ${ownAccrued.toString()} accrued lovelace: an own intent already holds the operator fee account`;
      }
    }
    if (blockedDetail === undefined) {
      const closeRes = yield* closeOwnEmptyFeeAccountProgram();
      if (closeRes.status === "closed") {
        txHashes.push(closeRes.txHash);
      } else if (closeRes.status === "skipped_nonzero_accrued_fees") {
        blockedDetail = `Fee account still reports ${closeRes.accruedLovelace} accrued lovelace after claim; re-run teardown once visible on-chain`;
      } else if (closeRes.status === "skipped_in_flight") {
        blockedDetail =
          "Cannot close operator fee account while an own intent already holds the node or its anchor";
      }
    }
    return {
      phase: "3b.operator-fee-account",
      status:
        blockedDetail !== undefined
          ? "blocked"
          : txHashes.length > 0
            ? "executed"
            : "skipped",
      lovelace: totalReclaimable,
      detail:
        blockedDetail ??
        `Claimed accrued L2 fees and closed operator fee account in ${txHashes.length.toString()} tx(s)`,
      ...(txHashes.length > 0 ? { txHashes } : {}),
    };
  });
