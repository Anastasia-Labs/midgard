import { type Command } from "commander";
import {
  collectStringOption,
  failCli,
  parseE2EEnvInheritanceOption,
  parsePositiveIntegerOption,
  parseStringListOption,
  provideDatabaseServices,
  runCliEffect,
  tapJson,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";
import { parseEnvOverrides } from "mg-sequencer/e2e/env";

import * as E2EFinalizeSummaryCommand from "./commands/e2e-finalize-summary.js";
import { type StackRunInputs } from "./commands/e2e-finalize-summary.stack-inputs.js";
import * as E2EServiceCommand from "./commands/e2e-service.js";
import { loadStateCorrectionBundle } from "./commands/e2e-state-correction-bundle.js";
import { l1KupmiosEnvironment } from "./environment.js";

/** End-to-end stacks: services, the Preprod stack, release signing and run summaries. */
export const registerE2eCommands = (program: Command): void => {
  program
    .command("e2e-start-service")
    .description(
      "Start a long-running e2e service, write a PID file, and wait for readiness",
    )
    .requiredOption("--service <name>", "Service label")
    .requiredOption("--cwd <path>", "Working directory")
    .requiredOption("--raw-log <path>", "Raw log path")
    .requiredOption("--pid-file <path>", "PID file path")
    .requiredOption("--ready-url <url>", "Readiness endpoint URL")
    .option("--health-url <url>", "Optional health endpoint URL")
    .option("--ready-timeout-ms <ms>", "Readiness timeout", "120000")
    .option("--poll-interval-ms <ms>", "Readiness polling interval", "5000")
    .option(
      "--env-file <path>",
      "Dotenv-compatible env file to apply before explicit --env overrides; repeatable",
      collectStringOption,
      [],
    )
    .option(
      "--env <KEY=VALUE>",
      "Explicit environment override; repeatable and applied after --env-file",
      collectStringOption,
      [],
    )
    .option(
      "--env-inheritance <mode>",
      "Environment inheritance mode: process or none",
      "process",
    )
    .argument("<command>", "Command to execute")
    .argument("[args...]", "Command arguments")
    .action(async (command, args, opts) => {
      try {
        const summary = await E2EServiceCommand.startManagedService({
          service: opts.service,
          command,
          args,
          cwd: opts.cwd,
          envFiles: parseStringListOption(opts.envFile, "--env-file"),
          env: parseEnvOverrides(parseStringListOption(opts.env, "--env")),
          envInheritance: parseE2EEnvInheritanceOption(opts.envInheritance),
          rawLogPath: opts.rawLog,
          pidFilePath: opts.pidFile,
          readyUrl: opts.readyUrl,
          ...(typeof opts.healthUrl === "string"
            ? { healthUrl: opts.healthUrl }
            : {}),
          readyTimeoutMs: parsePositiveIntegerOption(
            opts.readyTimeoutMs,
            "--ready-timeout-ms",
          ),
          pollIntervalMs: parsePositiveIntegerOption(
            opts.pollIntervalMs,
            "--poll-interval-ms",
          ),
        });
        writeJson(summary);
      } catch (error) {
        failCli("e2e-start-service", error);
      }
    });

  program
    .command("sign-deployment-release")
    .description(
      "Sign a finalized deployment into a new release directory: the signed authority, its trust roots and every file public listen and the watcher verify",
    )
    .requiredOption(
      "--release-input <file>",
      "Absolute path of the release input JSON naming the ed25519 PEM signing key file",
    )
    .requiredOption(
      "--deployment-info <file>",
      "Absolute path of the finalized contract deployment info (the deployment manifest)",
    )
    .requiredOption(
      "--blueprint <file>",
      "Absolute path of the plutus.json the deployment was built from",
    )
    .requiredOption(
      "--output <directory>",
      "Absolute path of a new directory for the signed release",
    )
    .option(
      "--funding-payment-key-hash <hex>",
      "Payment key hash of the prover funding wallet; required when the release input supplies funding profiles",
    )
    .action(
      async (options: {
        releaseInput: string;
        deploymentInfo: string;
        blueprint: string;
        output: string;
        fundingPaymentKeyHash?: string;
      }) => {
        try {
          const { signDeploymentRelease } = await import(
            "./sign-deployment-release.js"
          );
          writeJson(await signDeploymentRelease(options));
        } catch (error) {
          failCli("sign-deployment-release", error);
        }
      },
    );

  program
    .command("e2e-stack")
    .description(
      "Set up or resume the persistent local-provider Preprod stack and verify wallet journeys, or attach another operator's node to a running preprod-testing stack",
    )
    .requiredOption(
      "--config <file>",
      "Absolute path of the stack configuration JSON, or of a second instance's configuration (with attachTo)",
    )
    .option(
      "--setup-only",
      "Finish after setup; Compose continues supervising services",
    )
    .option(
      "--check",
      "Run the configuration checks only, offline except for resolving a public stack's retained DA name: no build, service start or transaction",
    )
    .option(
      "--confirm-mainnet",
      "Explicit safety confirmation required to run e2e-stack against Cardano Mainnet",
    )
    .action(
      async (options: {
        config: string;
        setupOnly?: boolean;
        check?: boolean;
        confirmMainnet?: boolean;
      }) => {
        try {
          const [major, minor] = process.versions.node.split(".").map(Number);
          if (major! < 22 || (major === 22 && minor! < 16))
            throw new Error("Node 22.16 or newer is required");
          const { runStackController } = await import(
            "./full-stack/controller.js"
          );
          await runStackController(options);
        } catch (error) {
          console.error(
            error instanceof Error
              ? error.message
              : "Stack command failed; inspect saved artifacts",
          );
          process.exitCode = 1;
        }
      },
    );

  program
    .command("e2e-finalize-summary")
    .description(
      "Re-derive an e2e-stack run's evidence from its records, node and database, and write summary.json plus summary.md",
    )
    .requiredOption(
      "--stack-config <path>",
      "Absolute path of the e2e-stack configuration whose run directory, node and database to read",
    )
    .option("--out-dir <path>", "Output directory for summary artifacts")
    .option(
      "--mode <mode>",
      "Run mode: attach, resume, fresh, or unknown; fresh also requires this run directory to have created the deployment",
    )
    .option(
      "--admin-api-key-env <name>",
      "Environment variable that contains the admin API key",
      "ADMIN_API_KEY",
    )
    .option("--node-log <path>", "Raw Midgard node log artifact to link")
    .option(
      "--stress-summary <path>",
      "Optional e2e-stress-l2-throughput summary.json artifact to include as a functional gate",
    )
    .option(
      "--state-correction-evidence <path>",
      "Launch-scope fault-proof aggregate claim; cannot satisfy acceptance without the independent source options",
    )
    .option(
      "--state-correction-deployment-manifest <path>",
      "Finalized Preprod deployment manifest independently loaded for state-correction acceptance",
    )
    .option(
      "--state-correction-blueprint <path>",
      "Aiken blueprint independently hashed for state-correction acceptance",
    )
    .option(
      "--state-correction-catalogue <path>",
      "Fraud-proof catalogue JSON independently matched to the deployment manifest",
    )
    .option(
      "--state-correction-parameters <path>",
      "Cardano protocol-parameter snapshot independently digested for state-correction acceptance",
    )
    .option(
      "--state-correction-l1-observation <path>",
      "Authenticated local Kupmios/Ogmios L1 transaction observation; repeat for every required transaction",
      collectStringOption,
      [],
    )
    .option(
      "--state-correction-recovery-observation <path>",
      "Raw structured recovery drill observation; repeat in canonical recovery-matrix order",
      collectStringOption,
      [],
    )
    .option(
      "--state-correction-final-snapshot <path>",
      "Authenticated final chain/queue/economic/withdrawal/classification snapshot",
    )
    .option(
      "--state-correction-bundle <path>",
      "Directory or bundle.json produced by e2e-state-correction-run; supplies the aggregate claim and all independent sources together",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mode =
        opts.mode === "attach" ||
        opts.mode === "resume" ||
        opts.mode === "fresh" ||
        opts.mode === "unknown"
          ? opts.mode
          : "unknown";
      const stateCorrectionL1ObservationPaths = parseStringListOption(
        opts.stateCorrectionL1Observation,
        "--state-correction-l1-observation",
      );
      const stateCorrectionRecoveryObservationPaths = parseStringListOption(
        opts.stateCorrectionRecoveryObservation,
        "--state-correction-recovery-observation",
      );
      const stateCorrectionSingleSourceValues = [
        opts.stateCorrectionDeploymentManifest,
        opts.stateCorrectionBlueprint,
        opts.stateCorrectionCatalogue,
        opts.stateCorrectionParameters,
        opts.stateCorrectionFinalSnapshot,
      ];
      const hasAnyStateCorrectionIndependentSource =
        stateCorrectionSingleSourceValues.some(
          (value) => typeof value === "string",
        ) ||
        stateCorrectionL1ObservationPaths.length > 0 ||
        stateCorrectionRecoveryObservationPaths.length > 0;
      const hasAllStateCorrectionIndependentSources =
        stateCorrectionSingleSourceValues.every(
          (value) => typeof value === "string",
        ) &&
        stateCorrectionL1ObservationPaths.length > 0 &&
        stateCorrectionRecoveryObservationPaths.length > 0;
      const hasBundle = typeof opts.stateCorrectionBundle === "string";
      if (
        hasBundle &&
        (typeof opts.stateCorrectionEvidence === "string" ||
          hasAnyStateCorrectionIndependentSource)
      ) {
        failCli(
          "e2e-finalize-summary",
          new Error(
            "--state-correction-bundle cannot be combined with explicit --state-correction-* file flags",
          ),
        );
        return;
      }
      if (
        !hasBundle &&
        hasAnyStateCorrectionIndependentSource &&
        !hasAllStateCorrectionIndependentSources
      ) {
        throw new Error(
          "State-correction independent reconciliation requires manifest, blueprint, catalogue, parameters, at least one authenticated L1 observation, at least one recovery observation, and the final snapshot together.",
        );
      }
      let resolvedBundle:
        | Awaited<ReturnType<typeof loadStateCorrectionBundle>>
        | undefined;
      if (hasBundle) {
        try {
          resolvedBundle = await loadStateCorrectionBundle(
            String(opts.stateCorrectionBundle),
          );
        } catch (error) {
          failCli("e2e-finalize-summary", error);
          return;
        }
      }
      let stackRun: StackRunInputs;
      try {
        const { loadStackRunInputs } = await import(
          "./commands/e2e-finalize-summary.stack-inputs.js"
        );
        stackRun = await loadStackRunInputs(String(opts.stackConfig));
      } catch (error) {
        failCli("e2e-finalize-summary", error);
        return;
      }
      // Read the stack's own database, admin key and L1 provider, exactly as the
      // stack's host node commands do.
      Object.assign(process.env, stackRun.nodeEnvironment);
      if (stackRun.nodeTls !== undefined) {
        const { trustNodeTls } = await import("./full-stack/node-tls.js");
        trustNodeTls(stackRun.nodeTls.caFile, stackRun.nodeTls.servername);
      }
      const adminApiKey =
        typeof opts.adminApiKeyEnv === "string"
          ? process.env[opts.adminApiKeyEnv]
          : undefined;
      const stateCorrectionEvidencePath =
        resolvedBundle?.stateCorrectionEvidencePath ??
        (typeof opts.stateCorrectionEvidence === "string"
          ? opts.stateCorrectionEvidence
          : undefined);
      const stateCorrectionIndependentSourcePaths =
        resolvedBundle?.stateCorrectionIndependentSourcePaths ??
        (hasAllStateCorrectionIndependentSources
          ? {
              deploymentManifestPath:
                opts.stateCorrectionDeploymentManifest as string,
              blueprintPath: opts.stateCorrectionBlueprint as string,
              cataloguePath: opts.stateCorrectionCatalogue as string,
              parametersPath: opts.stateCorrectionParameters as string,
              l1ObservationPaths: stateCorrectionL1ObservationPaths,
              recoveryObservationPaths: stateCorrectionRecoveryObservationPaths,
              finalSnapshotPath: opts.stateCorrectionFinalSnapshot as string,
            }
          : undefined);
      const mainEffect = provideDatabaseServices(
        E2EFinalizeSummaryCommand.finalizeE2ESummaryProgram({
          stackRun: {
            expectation: stackRun.expectation,
            payoutPolicyId: stackRun.payoutPolicyId,
            endpoint: stackRun.endpoint,
          },
          ...(typeof opts.outDir === "string" ? { outDir: opts.outDir } : {}),
          mode,
          ...(adminApiKey === undefined ? {} : { adminApiKey }),
          ...(typeof opts.nodeLog === "string"
            ? { nodeLogPath: opts.nodeLog }
            : {}),
          ...(typeof opts.stressSummary === "string"
            ? { stressSummaryPath: opts.stressSummary }
            : {}),
          ...(stateCorrectionEvidencePath === undefined
            ? {}
            : { stateCorrectionEvidencePath }),
          ...(stateCorrectionIndependentSourcePaths === undefined
            ? {}
            : {
                stateCorrectionIndependentSourcePaths,
                stateCorrectionLocalAuthorityConfig: l1KupmiosEnvironment(),
              }),
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
