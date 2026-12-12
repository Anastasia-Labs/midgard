import { SqlClient } from "@effect/sql";
import { Effect } from "effect";
import type { Database } from "mg-sequencer/services/database";

import type { DbEvidence } from "../e2e/summary.parse-step-retry-summary.js";
import type { StackJournal } from "../full-stack/journal.js";
import {
  type OrderTokenOutput,
  orderTokenQuery,
  payoutConclusion,
  type SettlementObservation,
} from "../full-stack/payout-body.js";

type SettlementKind = "deposit" | "withdrawal";
type StackSettlementTarget = {
  readonly cycle: number;
  readonly kind: SettlementKind;
  readonly eventId: string;
};
type StackDatabaseObservation = {
  /** The row storage.ts writes once per stack database; null when absent. */
  readonly marker: {
    readonly runId: string;
    readonly hubOraclePolicyId: string;
  } | null;
  /** Keyed by `${kind}:${eventId}`. */
  readonly settlements: ReadonlyMap<string, SettlementObservation>;
};

const SOURCE = "postgres";
const settlementKey = (kind: SettlementKind, eventId: string) =>
  `${kind}:${eventId}`;

const stepData = (journal: StackJournal, id: string) => {
  const data = journal.steps[id]?.data;
  return typeof data === "object" && data !== null && !Array.isArray(data)
    ? (data as Record<string, unknown>)
    : {};
};

/** The settlement events the journal's confirmed journey names. */
export function stackSettlementTargets(
  journal: StackJournal | undefined,
  cycles: number,
): StackSettlementTarget[] {
  if (journal === undefined) return [];
  const targets: StackSettlementTarget[] = [];
  for (let cycle = 0; cycle < cycles; cycle++)
    for (const kind of ["deposit", "withdrawal"] as const) {
      const eventId = stepData(journal, `cycle-${cycle}-${kind}`).eventId;
      if (typeof eventId === "string" && /^[0-9a-f]+$/.test(eventId))
        targets.push({ cycle, kind, eventId });
    }
  return targets;
}

/** The stack database's identity row and the L1 event-token facts payout.ts reads. */
export const collectStackDatabase = (
  depositPolicyId: string,
  withdrawalPolicyId: string,
  targets: readonly Pick<StackSettlementTarget, "kind" | "eventId">[],
): Effect.Effect<StackDatabaseObservation, never, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const [table] = yield* sql<{ readonly exists: boolean }>`
      SELECT to_regclass('public.full_stack_controller_identity') IS NOT NULL AS exists
    `;
    const [row] = table?.exists
      ? yield* sql<{
          readonly runId: string;
          readonly hubOraclePolicyId: string;
        }>`
          SELECT run_id AS "runId", hub_oracle_policy_id AS "hubOraclePolicyId"
            FROM full_stack_controller_identity
        `
      : [];
    const settlements = new Map<string, SettlementObservation>();
    for (const { kind, eventId } of targets) {
      const orderPolicyId =
        kind === "deposit" ? depositPolicyId : withdrawalPolicyId;
      const [token] = yield* sql.unsafe<{
        readonly outputs: OrderTokenOutput[] | null;
      }>(orderTokenQuery(orderPolicyId, eventId));
      settlements.set(settlementKey(kind, eventId), {
        orderToken: token?.outputs ?? null,
      });
    }
    return {
      marker:
        row === undefined
          ? null
          : { runId: row.runId, hubOraclePolicyId: row.hubOraclePolicyId },
      settlements,
    };
  }).pipe(Effect.orDie);

/** One withdrawal's order-token L1 facts, as `collectStackDatabase` reads them. */
export const withdrawalOnL1 = (
  depositPolicyId: string,
  withdrawalPolicyId: string,
  eventId: string,
): Effect.Effect<SettlementObservation | undefined, never, Database> =>
  collectStackDatabase(depositPolicyId, withdrawalPolicyId, [
    { kind: "withdrawal", eventId },
  ]).pipe(
    Effect.map(({ settlements }) =>
      settlements.get(settlementKey("withdrawal", eventId)),
    ),
  );

function settlementFailure(
  journal: StackJournal,
  observation: StackDatabaseObservation,
  cycle: number,
): string | undefined {
  const depositId = stepData(journal, `cycle-${cycle}-deposit`).eventId;
  const deposit =
    typeof depositId === "string"
      ? observation.settlements.get(settlementKey("deposit", depositId))
      : undefined;
  if (deposit === undefined) return "deposit settlement is missing";
  try {
    if (payoutConclusion(deposit) === undefined)
      return "deposit order token has not been absorbed on L1";
  } catch (error) {
    return error instanceof Error ? error.message : String(error);
  }
  const payout = stepData(journal, `cycle-${cycle}-withdrawal`);
  const withdrawal =
    typeof payout.eventId === "string"
      ? observation.settlements.get(settlementKey("withdrawal", payout.eventId))
      : undefined;
  if (withdrawal === undefined) return "withdrawal settlement is missing";
  let conclusion: ReturnType<typeof payoutConclusion>;
  try {
    conclusion = payoutConclusion(withdrawal);
  } catch (error) {
    return error instanceof Error ? error.message : String(error);
  }
  if (conclusion === undefined)
    return "withdrawal order token has not been settled on L1";
  if (conclusion.txHash !== payout.txHash)
    return "confirmed payout differs from the journal's payout";
  return undefined;
}

/**
 * The database the finalizer reads is this run's (storage.ts identity row),
 * and per cycle it holds the L1 deposit absorption and the journal's
 * direct 1-tx withdrawal settlement (payout-body.ts `payoutConclusion`),
 * whichever operator or user submitted them.
 */
export function stackDatabaseGates({
  journal,
  cycles,
  hubOraclePolicyId,
  observation,
}: {
  readonly journal: StackJournal | undefined;
  readonly cycles: number;
  readonly hubOraclePolicyId: string;
  readonly observation: StackDatabaseObservation;
}): readonly DbEvidence[] {
  const marker = observation.marker;
  const identityMatches =
    journal !== undefined &&
    marker?.runId === journal.runId &&
    marker.hubOraclePolicyId === hubOraclePolicyId;
  const outcomes = Array.from({ length: cycles }, (_, cycle) =>
    journal === undefined
      ? "the stack journal did not verify"
      : settlementFailure(journal, observation, cycle),
  );
  return [
    {
      label: "stack_storage_identity",
      status: identityMatches ? "satisfied" : "failed",
      source: SOURCE,
      details: {
        runId: marker?.runId ?? "",
        hubOraclePolicyId: marker?.hubOraclePolicyId ?? "",
        ...(identityMatches
          ? {}
          : {
              reason:
                marker === null
                  ? "the database has no stack identity"
                  : "Storage identity differs from this deployment",
            }),
      },
    },
    {
      label: "stack_settlement",
      status: outcomes.every((failure) => failure === undefined)
        ? "satisfied"
        : "failed",
      source: SOURCE,
      details: Object.fromEntries(
        outcomes.map((failure, cycle) => [
          `cycle-${cycle}`,
          failure ?? "verified",
        ]),
      ),
    },
  ];
}
