import { spawn } from "node:child_process";
import { existsSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";

import { SqlClient } from "@effect/sql";
import { getAddressDetails } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { PendingBlockFinalizationsDB } from "mg-sequencer/database/index";
import type { Database } from "mg-sequencer/services/database";

import {
  type PayoutTokenOutput,
  payoutTokenQuery,
} from "../full-stack/payout-body.js";
import { countValue } from "./e2e-finalize-summary.collector-step.js";
import { readJson } from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";

export type JourneyResultArtifact = {
  readonly status: string;
  readonly executionPolicy: string;
  readonly category: string;
  readonly hubOraclePolicyId: string;
  readonly proverAddress: string;
  readonly successor: string;
  readonly completion: {
    readonly category: string;
    readonly headerHash: string;
    readonly proofToken: {
      readonly unit: string;
      readonly outRef: string;
      readonly createdByTxHash: string;
    };
    readonly correction: {
      readonly removalTxHash: string;
      readonly removedStateQueueOutRef: string;
    };
    readonly economics: {
      readonly operatorBondInputOutRef: string;
      readonly operatorBondInputLovelace: string;
      readonly slashTxHash: string;
      readonly slashedLovelace: string;
      readonly proverRewardOutputOutRef: string;
      readonly proverRewardLovelace: string;
    };
  };
};

export const journeyResultDirectory = (
  journeysRoot: string,
  category: string,
): string =>
  join(
    journeysRoot,
    category === "transitionTrace" ? "transition-trace" : category,
  );

export const loadJourneyResult = async (
  resultPath: string,
  expectedHubOraclePolicyId: string,
  label: string,
): Promise<JourneyResultArtifact> => {
  if (!existsSync(resultPath)) {
    throw new Error(
      `missing watcher journey artifact for ${label} at ${resultPath}`,
    );
  }
  const raw = (await readJson(resultPath)) as Partial<JourneyResultArtifact>;
  if (raw.status !== "passed") {
    throw new Error(
      `watcher journey for ${label} did not pass (status=${String(raw.status)})`,
    );
  }
  if (raw.executionPolicy !== "authenticated-inclusion") {
    throw new Error(
      `watcher journey for ${label} ended with executionPolicy=${String(raw.executionPolicy)}; launch-scope state_correction_acceptance requires authenticated-inclusion with a retained proof token and slash`,
    );
  }
  if (raw.hubOraclePolicyId !== expectedHubOraclePolicyId) {
    throw new Error(
      `watcher journey for ${label} belongs to hubOraclePolicyId=${String(raw.hubOraclePolicyId)}, expected ${expectedHubOraclePolicyId}`,
    );
  }
  if (
    raw.completion === undefined ||
    typeof raw.proverAddress !== "string" ||
    raw.proverAddress.length === 0
  ) {
    throw new Error(
      `watcher journey for ${label} is missing completion or proverAddress`,
    );
  }
  return raw as JourneyResultArtifact;
};

export const paymentKeyHashOf = (address: string, label: string): string => {
  const details = getAddressDetails(address);
  if (details.paymentCredential?.type !== "Key") {
    throw new Error(
      `${label} address ${address} must have a key payment credential`,
    );
  }
  return details.paymentCredential.hash;
};

export type StateCorrectionLiveRuntimeProbe = {
  readonly readPendingFinalizations: () => Promise<number>;
  readonly readWatcherReady: () => Promise<boolean>;
  readonly readDepositAbsorbTxHash?: (
    depositEventId: string,
  ) => Promise<string | undefined>;
  readonly readPayoutTokenSpends?: (
    withdrawalEventId: string,
  ) => Promise<
    readonly { readonly txHash: string; readonly spentTx: string | null }[]
  >;
};

const resolveNodeToolsPackageRoot = (): string => {
  let cursor = dirname(fileURLToPath(import.meta.url));
  for (let depth = 0; depth < 6; depth += 1) {
    if (
      existsSync(join(cursor, "devnet/watcher-journeys/run-journey-source.mjs"))
    ) {
      return cursor;
    }
    const parent = dirname(cursor);
    if (parent === cursor) break;
    cursor = parent;
  }
  throw new Error(
    "could not locate midgard-node-tools package root containing devnet/watcher-journeys/run-journey-source.mjs",
  );
};

/**
 * Spawns the source-resolved watcher-journey runner (`run-journey-source.mjs`)
 * to execute any missing launch-scope families and forced-classification drills
 * against a live stack.
 */
export const spawnStateCorrectionJourneys = async (input: {
  readonly stackConfigPath: string;
  readonly operator2ComposeProject: string;
  readonly operator2Endpoint: string;
  readonly operator2NodeConfig: string;
  readonly operator2SeedEnv?: string;
  readonly categories?: string;
}): Promise<void> => {
  const packageRoot = resolveNodeToolsPackageRoot();
  const launcher = join(
    packageRoot,
    "devnet/watcher-journeys/run-journey-source.mjs",
  );
  const entry = join(
    packageRoot,
    "devnet/watcher-journeys/run-state-correction-journeys.main.ts",
  );
  if (!existsSync(launcher) || !existsSync(entry)) {
    throw new Error(
      `watcher journey runner files not found under ${packageRoot}/devnet/watcher-journeys`,
    );
  }
  await new Promise<void>((resolveDone, rejectDone) => {
    const child = spawn(process.execPath, [launcher, entry], {
      cwd: packageRoot,
      stdio: "inherit",
      env: {
        ...process.env,
        MIDGARD_WATCHER_JOURNEY_STACK_CONFIG: input.stackConfigPath,
        MIDGARD_WATCHER_JOURNEY_OPERATOR2_COMPOSE_PROJECT:
          input.operator2ComposeProject,
        MIDGARD_WATCHER_JOURNEY_OPERATOR2_ENDPOINT: input.operator2Endpoint,
        MIDGARD_WATCHER_JOURNEY_OPERATOR2_NODE_CONFIG:
          input.operator2NodeConfig,
        ...(input.operator2SeedEnv === undefined
          ? {}
          : {
              MIDGARD_WATCHER_JOURNEY_OPERATOR2_SEED_ENV:
                input.operator2SeedEnv,
            }),
        ...(input.categories === undefined
          ? {}
          : { MIDGARD_WATCHER_JOURNEY_CATEGORIES: input.categories }),
      },
    });
    child.on("error", rejectDone);
    child.on("exit", (code, signal) => {
      if (code === 0) resolveDone();
      else
        rejectDone(
          new Error(
            `state-correction watcher journey runner failed (${signal !== null ? `signal ${signal}` : `exit code ${String(code)}`})`,
          ),
        );
    });
  });
};

export const createLiveStackStateCorrectionRuntimeProbe = ({
  hubOraclePolicyId,
  payoutPolicyId,
  watcherOperationsEndpoint,
}: {
  readonly hubOraclePolicyId: string;
  readonly payoutPolicyId: string;
  readonly watcherOperationsEndpoint: string;
}): Effect.Effect<StateCorrectionLiveRuntimeProbe, never, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return {
      readPendingFinalizations: async () => {
        const [row] = await Effect.runPromise(sql<{
          readonly pending_finalizations: number | bigint | string;
        }>`
          SELECT COUNT(*) AS pending_finalizations
            FROM pending_block_finalizations f
            WHERE ${PendingBlockFinalizationsDB.notAppliedOrFolded(sql, "f")}
        `);
        if (row === undefined) {
          throw new Error(
            "live state-correction database observation returned no row",
          );
        }
        return Number(countValue(row.pending_finalizations));
      },
      readWatcherReady: async () => {
        const statusUrl = `${watcherOperationsEndpoint.replace(/\/+$/u, "")}/v1/status`;
        const response = await fetch(statusUrl, {
          signal: AbortSignal.timeout(15_000),
        });
        if (!response.ok) return false;
        const body = (await response.json()) as {
          readonly hubOraclePolicyId?: unknown;
          readonly liveness?: unknown;
          readonly readiness?: unknown;
        };
        return (
          body.hubOraclePolicyId === hubOraclePolicyId &&
          body.liveness === "live" &&
          body.readiness === "ready"
        );
      },
      readDepositAbsorbTxHash: async (depositEventId: string) => {
        const [row] = await Effect.runPromise(sql<{
          readonly txHash: string;
        }>`
          SELECT tx_hash AS "txHash"
            FROM settlement_attempts
            WHERE hub_oracle_policy_id = ${hubOraclePolicyId}
              AND kind = 'deposit'
              AND event_id = ${depositEventId}
              AND phase = 'absorb'
              AND status = 'final'
            ORDER BY created_at DESC
            LIMIT 1
        `);
        return row?.txHash;
      },
      readPayoutTokenSpends: async (withdrawalEventId: string) => {
        const [row] = await Effect.runPromise(
          sql.unsafe<{ readonly outputs: PayoutTokenOutput[] | null }>(
            payoutTokenQuery(payoutPolicyId, withdrawalEventId),
          ),
        );
        return (row?.outputs ?? []).map(({ txHash, spentTx }) => ({
          txHash,
          spentTx,
        }));
      },
    };
  });
