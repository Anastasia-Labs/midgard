/**
 * What the stateless settlement worker reports when a provider call on its
 * path fails: the call's operation and the provider's own words, never Effect's
 * bare "An unknown error occurred in Effect.tryPromise".
 */
import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import type { SqlClient } from "@effect/sql";
import { generateSeedPhrase, OgmiosJsonRpcError } from "@lucid-evolution/lucid";
import { Cause, Effect, Fiber } from "effect";
import { UnknownException } from "effect/Cause";
import { describe, expect, it } from "vitest";

import { NodeConfig } from "../src/services/config.make-config.js";
import { Lucid } from "../src/services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../src/services/midgard-contracts.make-midgard-contract-runtime.js";
import type { SettlementHealth } from "../src/services/settlement.types.js";
import { settlementProgram } from "../src/services/settlement.worker-program.js";
import {
  settlementCall,
  settlementCauseDetail,
} from "../src/services/settlement-call.js";
import { runSettlementWorker } from "../src/workers/settlement.run-settlement-worker.js";
import { provideDatabaseLayers } from "./utils.js";

const run = <A, E>(
  effect: Effect.Effect<A, E, SqlClient.SqlClient | NodeConfig>,
) => Effect.runPromise(provideDatabaseLayers(effect));

const hubOraclePolicyId = "a2".repeat(28);
const UNKNOWN = "An unknown error occurred";

const exitReport = async (program: Effect.Effect<unknown, unknown>) => {
  const posted: SettlementHealth[] = [];
  let closed = false;
  const previous = process.exitCode;
  process.exitCode = undefined;
  try {
    await runSettlementWorker(
      {
        postMessage: (health) => posted.push(health),
        close: () => {
          closed = true;
        },
      },
      program,
    );
    return { posted, closed, exitCode: process.exitCode };
  } finally {
    process.exitCode = previous;
  }
};

describe("settlement tick reporting", () => {
  it("reports a failing provider read in the tick report with the operation name and provider message", async () => {
    const reports: SettlementHealth[] = [];
    await run(
      Effect.gen(function* () {
        const config = {
          ...(yield* NodeConfig),
          L1_SETTLEMENT_SEED_PHRASE: generateSeedPhrase(),
        };
        const fiber = yield* Effect.fork(
          settlementProgram((health) => reports.push(health)).pipe(
            Effect.provideService(NodeConfig, config),
            Effect.provideService(ContractDeploymentIdentity, {
              kind: "manifest",
              hubOraclePolicyId,
              l1Finality: DEPLOYMENT_MANIFEST_L1_FINALITY,
            } as unknown as ContractDeploymentIdentity),
            Effect.provideService(MidgardContracts, {
              eventHistory: {
                deposit: {},
                withdrawal: {},
              },
              stateQueue: {
                policyId: "aa".repeat(28),
                spendingScriptAddress: "addr_test1_sq",
              },
            } as unknown as MidgardContracts),
            Effect.provideService(
              Lucid,
              new Lucid({
                api: {
                  selectWallet: { fromSeed: () => undefined },
                  wallet: () => ({}),
                  utxosAt: () => Promise.reject(new Error("socket hang up")),
                  utxosAtWithUnit: () =>
                    Promise.reject(new Error("socket hang up")),
                  config: () => ({
                    network: "Preprod",
                    protocolParameters: { coinsPerUtxoByte: 4310n },
                  }),
                },
                viewSlot: () => Effect.succeed(10),
                referenceScriptsAddress: "addr_test1_refs",
              } as unknown as Lucid),
            ),
          ),
        );
        for (let polls = 0; polls < 200; polls++) {
          if (reports.some((report) => report.state === "error")) break;
          yield* Effect.sleep("25 millis");
        }
        yield* Fiber.interrupt(fiber);
      }),
    );

    const errorReport = reports.find((report) => report.state === "error");
    expect(errorReport).toBeDefined();
    expect(errorReport!.detail).toContain("read state queue confirmed root");
    expect(errorReport!.detail).toContain("socket hang up");
    expect(errorReport!.detail).not.toContain(UNKNOWN);
    expect(errorReport!.tickCompleted).toBeUndefined();
  }, 30_000);

  it("gives the worker-exit report the failing call and its reason when settlement seed is missing", async () => {
    const config = {
      ...(await run(NodeConfig)),
      L1_SETTLEMENT_SEED_PHRASE: "",
    };
    const { posted, closed, exitCode } = await exitReport(
      settlementProgram(() => undefined).pipe(
        Effect.provideService(NodeConfig, config),
        Effect.provideService(ContractDeploymentIdentity, {
          kind: "manifest",
          hubOraclePolicyId,
        } as unknown as ContractDeploymentIdentity),
        Effect.provideService(
          MidgardContracts,
          {} as unknown as MidgardContracts,
        ),
        Effect.provideService(Lucid, new Lucid({} as unknown as Lucid)),
        provideDatabaseLayers,
      ),
    );
    expect(posted).toEqual([
      {
        observedAt: expect.any(Number),
        state: "error",
        detail:
          "settlement wallet address: Automatic settlement requires a funded L1_SETTLEMENT_SEED_PHRASE (a distinct fee/collateral wallet)",
      },
    ]);
    expect(closed).toBe(true);
    expect(exitCode).toBe(1);
  }, 30_000);

  it("posts a worker program's labelled provider rejection as its exit report and exits 1", async () => {
    const { posted, closed, exitCode } = await exitReport(
      settlementCall("submit settlement transaction", () =>
        Promise.reject(
          new OgmiosJsonRpcError({
            code: 3005,
            message: "Some transactions failed to pass validation.",
            data: { valueNotConserved: true },
            method: "submitTransaction",
            id: null,
          }),
        ),
      ),
    );
    expect(posted).toHaveLength(1);
    expect(posted[0]!.state).toBe("error");
    expect(posted[0]!.detail).toBe(
      'submit settlement transaction: Ogmios JSON-RPC error 3005: Some transactions failed to pass validation.: {"valueNotConserved":true}',
    );
    expect(closed).toBe(true);
    expect(exitCode).toBe(1);

    // A program that ends without failing posts nothing and exits cleanly.
    const clean = await exitReport(Effect.void);
    expect(clean).toEqual({ posted: [], closed: false, exitCode: undefined });
  });

  it("unwraps an uncaught promise rejection and a defect to their own messages", () => {
    const rejection = new OgmiosJsonRpcError({
      code: 3117,
      message: "The transaction contains unknown UTxO references as inputs.",
      method: "submitTransaction",
      id: null,
    });
    expect(
      settlementCauseDetail(
        Cause.sequential(
          Cause.fail(new UnknownException(rejection)),
          Cause.die(new Error("worker bootstrap", { cause: rejection })),
        ),
      ),
    ).toBe(
      [
        "Ogmios JSON-RPC error 3117: The transaction contains unknown UTxO references as inputs.",
        "worker bootstrap: Ogmios JSON-RPC error 3117: The transaction contains unknown UTxO references as inputs.",
      ].join("\n"),
    );
    expect(settlementCauseDetail(Cause.interrupt("fiber" as never))).toBe(
      "settlement interrupted",
    );
  });
});
