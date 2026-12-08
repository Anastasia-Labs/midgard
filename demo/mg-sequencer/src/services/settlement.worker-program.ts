import {
  ledgerTipBackdatedValidFromMs,
  SUBMIT_SLOT_VALIDITY_BUFFER,
} from "@al-ft/midgard-core/ogmios-slot";
import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import { withFollowerAtNodeTipRetries } from "@al-ft/midgard-l1-follower/provider";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import type { UTxO } from "@lucid-evolution/lucid";
import { Effect, Layer } from "effect";

import {
  resolveEventSettlementProofProgram,
  resolveWithdrawalProofsBatchProgram,
  type WithdrawalSettlementProofResolution,
} from "../commands/event-settlement-proof.js";
import { observedLedgerTip } from "../transactions/ledger-tip-lower-bound.js";
import { selectNodeWallet } from "../transactions/utils.wallet-view.js";
import { NodeConfig } from "./config.js";
import { Database } from "./database.js";
import { FollowerOverlayLucidAndContracts } from "./l1-adapter.follower.js";
import { Lucid } from "./lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "./midgard-contracts.make-midgard-contract-runtime.js";
import {
  type SettlementReferenceCache,
  settlementTick,
  type SettlementTickEnv,
} from "./settlement.scheduler.js";
import {
  SETTLEMENT_TICK_INTERVAL_MS,
  SETTLEMENT_VIEW_POLL_MS,
  type SettlementHealth,
  settlementWalletAddress,
} from "./settlement.types.js";
import { settlementCauseDetail, settlementCheck } from "./settlement-call.js";

/**
 * Long-running stateless settlement worker loop.
 * Triggers on every L1 follower tip advance/rewind AND every 3 seconds.
 */
export const settlementProgram = (report: (health: SettlementHealth) => void) =>
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const identity = yield* ContractDeploymentIdentity;
    if (
      identity.kind !== "manifest" ||
      identity.hubOraclePolicyId === undefined
    ) {
      return yield* Effect.fail(
        new Error(
          "Automatic settlement requires a canonical deployment manifest",
        ),
      );
    }
    const walletAddress = yield* settlementCheck(
      "settlement wallet address",
      () => settlementWalletAddress(config),
    );
    const baseLucid = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const sql = yield* SqlClient.SqlClient;
    selectNodeWallet(baseLucid.api, config.L1_SETTLEMENT_SEED_PHRASE!);
    const settlementLucid = new Lucid({
      ...baseLucid,
      switchToOperatorsMainWallet: Effect.void,
    });
    const refCache: SettlementReferenceCache = {};

    const readPendingTxs = async (): Promise<readonly PendingTransaction[]> => {
      if (baseLucid.pendingRead === undefined) return [];
      const at = await withFollowerAtNodeTipRetries(() =>
        baseLucid.pendingRead!.atTip(),
      );
      return at.pending;
    };

    const resolveOptionalWithdrawalProof = (eventId: Buffer) =>
      resolveEventSettlementProofProgram({ kind: "withdrawal", eventId }).pipe(
        Effect.provideService(SqlClient.SqlClient, sql),
        Effect.provideService(Lucid, settlementLucid),
        Effect.provideService(MidgardContracts, contracts),
        Effect.map((res) =>
          res.kind === "withdrawal"
            ? (res as WithdrawalSettlementProofResolution)
            : null,
        ),
        Effect.catchTag("EventSettlementProofError", () =>
          Effect.succeed(null),
        ),
      );

    const resolveOptionalWithdrawalProofs = (
      eventIds: readonly Buffer[],
      confirmed: Readonly<{ utxo: UTxO; state: SDKCore.ConfirmedState }>,
    ) =>
      resolveWithdrawalProofsBatchProgram(eventIds, confirmed).pipe(
        Effect.provideService(SqlClient.SqlClient, sql),
      );

    const env: SettlementTickEnv = {
      lucid: baseLucid.api,
      contracts,
      walletAddress,
      referenceScriptsAddress: baseLucid.referenceScriptsAddress,
      readPendingTxs,
      readNowMs: () =>
        observedLedgerTip(baseLucid.api).pipe(
          Effect.map((tip) =>
            ledgerTipBackdatedValidFromMs({
              lucid: baseLucid.api,
              submitSlotSnapshot: tip,
              backdateMs: SUBMIT_SLOT_VALIDITY_BUFFER * tip.slotLengthMs,
            }),
          ),
        ),
      proofs: {
        resolveWithdrawalProof: resolveOptionalWithdrawalProof,
        resolveWithdrawalProofs: resolveOptionalWithdrawalProofs,
      },
      refCache,
    };

    let lastViewSlot: number | undefined;
    let lastTickAt = 0;

    for (;;) {
      const now = Date.now();
      const slotExit = yield* Effect.either(baseLucid.viewSlot());
      const currentSlot =
        slotExit._tag === "Right" ? slotExit.right : undefined;
      const tipMoved =
        currentSlot !== undefined && currentSlot !== lastViewSlot;
      const timerDue = now - lastTickAt >= SETTLEMENT_TICK_INTERVAL_MS;

      if (tipMoved || timerDue) {
        lastViewSlot = currentSlot;
        lastTickAt = now;
        const tickExit = yield* Effect.exit(
          settlementTick(env).pipe(Effect.timeout("120 seconds")),
        );
        if (tickExit._tag === "Failure") {
          report({
            observedAt: Date.now(),
            state: "error",
            detail: settlementCauseDetail(tickExit.cause),
          });
        } else {
          const out = tickExit.value;
          report({
            tickCompleted: true,
            observedAt: Date.now(),
            state:
              out.submittedTxHashes.length > 0 || out.inFlightTxs > 0
                ? "running"
                : "waiting",
            inFlightTxs: out.inFlightTxs,
            readyWithdrawals: out.readyWithdrawals,
            readyDeposits: out.readyDeposits,
            detail:
              out.submittedTxHashes.length > 0
                ? `submitted ${out.submittedTxHashes.length} ${out.lastAction} tx(s); in-flight=${out.inFlightTxs}`
                : out.inFlightTxs > 0
                  ? `settlement pipeline saturated (${out.inFlightTxs} in-flight)`
                  : "settlement idle",
          });
        }
      }
      yield* Effect.sleep(`${SETTLEMENT_VIEW_POLL_MS} millis`);
    }
  });

export const settlementWorkerLayer = FollowerOverlayLucidAndContracts.pipe(
  Layer.provideMerge(Database.workerLayer),
  Layer.provideMerge(NodeConfig.layer),
);
