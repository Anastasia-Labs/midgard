import { existsSync } from "node:fs";
import { join, resolve } from "node:path";

import { type Command } from "commander";
import { Effect } from "effect";
import {
  failCli,
  provideDatabaseServices,
  runCliEffect,
  tapJson,
} from "mg-sequencer/commands/cli-runtime";

import * as E2EFinalizeSummaryCommand from "./commands/e2e-finalize-summary.js";
import type { StackRunInputs } from "./commands/e2e-finalize-summary.stack-inputs.js";
import { loadStateCorrectionBundle } from "./commands/e2e-state-correction-bundle.js";
import * as E2EStateCorrectionRunner from "./commands/e2e-state-correction-runner.js";
import { l1KupmiosEnvironment } from "./environment.js";
export const registerStateCorrectionCommands = (program: Command): void => {
  program
    .command("e2e-state-correction-run")
    .description(
      "Execute or collect launch-scope state-correction release-readiness evidence (52 families, forced classification directions, withdrawal/reserve/payout chain, 22 watcher recovery drills, and final authenticated snapshot) into a bundle verifiable by e2e-finalize-summary",
    )
    .requiredOption(
      "--stack-config <path>",
      "Absolute path of the e2e-stack configuration whose running stack, watcher, Postgres, and local Kupmios to drive/read",
    )
    .requiredOption(
      "--out-dir <path>",
      "Output directory for the state-correction acceptance bundle (bundle.json and all independent sources)",
    )
    .option(
      "--blueprint <path>",
      "Path to plutus.json; defaults to MIDGARD_BLUEPRINT_PATH or onchain/aiken/plutus.json",
    )
    .option(
      "--journeys-dir <path>",
      "Directory holding per-family watcher journey results; defaults to <runDirectory>/work/journeys",
    )
    .option(
      "--cycle <index>",
      "Stack journey cycle index whose confirmed withdrawal/reserve/payout to authenticate",
      "0",
    )
    .option(
      "--collect-only",
      "Skip spawning live watcher journeys and collect/authenticate evidence from existing work/journeys artifacts plus live local Kupmios, Postgres, and the 22-case recovery matrix",
      false,
    )
    .option(
      "--operator2-compose-project <project>",
      "Compose project of operator-2's node (required unless --collect-only is set)",
    )
    .option(
      "--operator2-endpoint <url>",
      "HTTP/HTTPS endpoint of operator-2's node (required unless --collect-only is set)",
    )
    .option(
      "--operator2-node-config <path>",
      "Path to operator-2's node config JSON (required unless --collect-only is set)",
    )
    .option(
      "--operator2-seed-env <name>",
      "Environment variable holding operator-2's seed phrase when driving live journeys",
    )
    .option(
      "--watcher-status-url <url>",
      "Override the stack watcher's loopback operations base URL",
    )
    .option(
      "--finality-timeout-ms <ms>",
      "Maximum time to wait for required L1 transactions to reach release confirmation depth",
      "900000",
    )
    .option(
      "--finalize",
      "Immediately invoke e2e-finalize-summary against the generated bundle",
      false,
    )
    .option(
      "--summary-out-dir <path>",
      "Output directory for summary.json and summary.md when --finalize is passed",
    )
    .option(
      "--mode <mode>",
      "Run mode forwarded to e2e-finalize-summary when --finalize is passed: attach, resume, fresh, or unknown",
      "fresh",
    )
    .option(
      "--admin-api-key-env <name>",
      "Environment variable containing the admin API key when --finalize is passed",
      "ADMIN_API_KEY",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      let stackRun: StackRunInputs;
      try {
        const { loadStackRunInputs } = await import(
          "./commands/e2e-finalize-summary.stack-inputs.js"
        );
        stackRun = await loadStackRunInputs(String(opts.stackConfig));
      } catch (error) {
        failCli("e2e-state-correction-run", error);
        return;
      }
      Object.assign(process.env, stackRun.nodeEnvironment);
      if (stackRun.nodeTls !== undefined) {
        const { trustNodeTls } = await import("./full-stack/node-tls.js");
        trustNodeTls(stackRun.nodeTls.caFile, stackRun.nodeTls.servername);
      }
      const blueprintPath = (() => {
        if (typeof opts.blueprint === "string") return resolve(opts.blueprint);
        if (
          typeof process.env.MIDGARD_BLUEPRINT_PATH === "string" &&
          process.env.MIDGARD_BLUEPRINT_PATH.length > 0
        ) {
          return resolve(process.env.MIDGARD_BLUEPRINT_PATH);
        }
        for (const candidate of [
          resolve("onchain/aiken/plutus.json"),
          resolve("../../onchain/aiken/plutus.json"),
        ]) {
          if (existsSync(candidate)) return candidate;
        }
        return undefined;
      })();
      if (blueprintPath === undefined) {
        failCli(
          "e2e-state-correction-run",
          new Error(
            "Could not locate plutus.json; pass --blueprint <path> or set MIDGARD_BLUEPRINT_PATH",
          ),
        );
        return;
      }
      const watcherOperationsEndpoint =
        typeof opts.watcherStatusUrl === "string"
          ? opts.watcherStatusUrl
          : stackRun.watcherOperationsEndpoint;
      if (watcherOperationsEndpoint === undefined) {
        failCli(
          "e2e-state-correction-run",
          new Error(
            "Could not determine stack watcher operations endpoint; pass --watcher-status-url <url>",
          ),
        );
        return;
      }
      const collectOnly = Boolean(opts.collectOnly);
      const operator2ComposeProject =
        typeof opts.operator2ComposeProject === "string"
          ? opts.operator2ComposeProject
          : process.env.MIDGARD_WATCHER_JOURNEY_OPERATOR2_COMPOSE_PROJECT;
      const operator2Endpoint =
        typeof opts.operator2Endpoint === "string"
          ? opts.operator2Endpoint
          : process.env.MIDGARD_WATCHER_JOURNEY_OPERATOR2_ENDPOINT;
      const operator2NodeConfig =
        typeof opts.operator2NodeConfig === "string"
          ? opts.operator2NodeConfig
          : process.env.MIDGARD_WATCHER_JOURNEY_OPERATOR2_NODE_CONFIG;
      if (
        !collectOnly &&
        (operator2ComposeProject === undefined ||
          operator2Endpoint === undefined ||
          operator2NodeConfig === undefined)
      ) {
        failCli(
          "e2e-state-correction-run",
          new Error(
            "Live watcher journeys require --operator2-compose-project, --operator2-endpoint, and --operator2-node-config (or pass --collect-only when work/journeys artifacts already exist).",
          ),
        );
        return;
      }
      const cycle = Number(opts.cycle ?? "0");
      if (!Number.isSafeInteger(cycle) || cycle < 0) {
        failCli(
          "e2e-state-correction-run",
          new Error("--cycle must be a non-negative integer"),
        );
        return;
      }
      const finalityTimeoutMs = Number(opts.finalityTimeoutMs ?? "900000");
      if (!Number.isSafeInteger(finalityTimeoutMs) || finalityTimeoutMs <= 0) {
        failCli(
          "e2e-state-correction-run",
          new Error("--finality-timeout-ms must be a positive integer"),
        );
        return;
      }
      const kupmios = l1KupmiosEnvironment();
      const client =
        E2EStateCorrectionRunner.createLocalKupmiosL1CaptureClient(kupmios);
      const mode =
        opts.mode === "attach" ||
        opts.mode === "resume" ||
        opts.mode === "fresh" ||
        opts.mode === "unknown"
          ? opts.mode
          : "unknown";
      const adminApiKey =
        typeof opts.adminApiKeyEnv === "string"
          ? process.env[opts.adminApiKeyEnv]
          : undefined;

      const mainEffect = provideDatabaseServices(
        Effect.gen(function* () {
          const runtimeProbe =
            yield* E2EStateCorrectionRunner.createLiveStackStateCorrectionRuntimeProbe(
              {
                hubOraclePolicyId: stackRun.expectation.hubOraclePolicyId,
                payoutPolicyId: stackRun.payoutPolicyId,
                watcherOperationsEndpoint,
              },
            );
          const result = yield* Effect.promise(() =>
            E2EStateCorrectionRunner.runStateCorrectionAcceptance({
              runDirectory: stackRun.expectation.runDirectory,
              deploymentManifestPath: stackRun.manifestPath,
              blueprintPath,
              outDir: String(opts.outDir),
              ...(typeof opts.journeysDir === "string"
                ? { journeysDir: opts.journeysDir }
                : {}),
              cycle,
              finalityTimeoutMs,
              client,
              runtimeProbe,
              ...(collectOnly
                ? {}
                : {
                    runMissingJourneys: () =>
                      E2EStateCorrectionRunner.spawnStateCorrectionJourneys({
                        stackConfigPath: String(opts.stackConfig),
                        operator2ComposeProject: operator2ComposeProject!,
                        operator2Endpoint: operator2Endpoint!,
                        operator2NodeConfig: operator2NodeConfig!,
                        ...(typeof opts.operator2SeedEnv === "string"
                          ? { operator2SeedEnv: opts.operator2SeedEnv }
                          : {}),
                      }),
                  }),
            }),
          );
          if (!opts.finalize) {
            return result;
          }
          const resolved = yield* Effect.promise(() =>
            loadStateCorrectionBundle(result.bundlePath),
          );
          const summaryOutDir =
            typeof opts.summaryOutDir === "string"
              ? opts.summaryOutDir
              : join(resolve(String(opts.outDir)), "summary");
          const finalized =
            yield* E2EFinalizeSummaryCommand.finalizeE2ESummaryProgram({
              stackRun: {
                expectation: stackRun.expectation,
                payoutPolicyId: stackRun.payoutPolicyId,
                endpoint: stackRun.endpoint,
              },
              outDir: summaryOutDir,
              mode,
              ...(adminApiKey === undefined ? {} : { adminApiKey }),
              stateCorrectionEvidencePath: resolved.stateCorrectionEvidencePath,
              stateCorrectionIndependentSourcePaths:
                resolved.stateCorrectionIndependentSourcePaths,
              stateCorrectionLocalAuthorityConfig: kupmios,
            });
          return { ...result, finalized };
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
