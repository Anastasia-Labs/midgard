import { type Command } from "commander";
import { Effect } from "effect";

import {
  failCli,
  provideDatabaseServices,
  provideDatabaseTxServices,
  provideNodeRuntimeServices,
  provideOperatorTxServices,
  provideTxServices,
  runCliEffect,
  tapJson,
} from "./commands/cli-runtime.js";
import { parseEventId, parseHexBytes } from "./commands/command-utils.js";
import * as ContractDeploymentInfo from "./commands/contract-deployment-info.js";
import * as ReconcileCommand from "./commands/reconcile.js";
import * as RetentionCheck from "./commands/retention-check.js";
import { defaultDeploymentRunStatePath } from "./e2e/run-state.parse-deployment-run-state.js";
import { NodeConfig } from "./services/config.make-config.js";

/** `reconcile`: read-only checks that a deployment and the node agree. */
export const registerReconcileCommands = (program: Command): void => {
  const reconcile = program
    .command("reconcile")
    .description(
      "Inspect and optionally repair idempotent e2e recovery milestones",
    );

  reconcile
    .command("phas-registered")
    .description("Reconcile PHAS membership reward-account registration")
    .option(
      "--repair",
      "Run the idempotent PHAS registration repair if missing",
    )
    .option("--json", "Print machine-readable JSON output", true)
    .action(async (options: { readonly repair?: boolean }) => {
      const mainEffect = provideOperatorTxServices(
        ReconcileCommand.reconcilePhasRegisteredProgram({
          repair: options.repair === true,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  reconcile
    .command("reference-scripts-complete")
    .description("Reconcile node-runtime reference-script publication")
    .option(
      "--manifest <path>",
      "Deployment manifest path; the configured MidgardContracts manifest is used for verification",
    )
    .option("--scope <scope>", "Reference-script scope", "node-runtime")
    .option("--repair", "Publish only missing node-runtime reference scripts")
    .option("--json", "Print machine-readable JSON output", true)
    .action(
      async (options: {
        readonly scope?: string;
        readonly repair?: boolean;
      }) => {
        if ((options.scope ?? "node-runtime") !== "node-runtime") {
          failCli(
            "reconcile reference-scripts-complete",
            new Error("only --scope node-runtime is supported"),
          );
          return;
        }
        // Before an auth policy is recorded no contracts can be derived to
        // observe with; that state is reported without them.
        const beforeAuthPolicy = Effect.gen(function* () {
          const nodeConfig = yield* NodeConfig;
          return yield* Effect.tryPromise(() =>
            ReconcileCommand.reconcileReferenceScriptsBeforeAuthPolicy({
              runStatePath: defaultDeploymentRunStatePath(),
              address: nodeConfig.L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS,
            }),
          );
        }).pipe(Effect.provide(NodeConfig.layer));
        const mainEffect = beforeAuthPolicy.pipe(
          Effect.flatMap((notStarted) =>
            notStarted !== null
              ? Effect.succeed(notStarted)
              : provideTxServices(
                  ReconcileCommand.reconcileReferenceScriptsCompleteProgram({
                    repair: options.repair === true,
                  }),
                ),
          ),
          tapJson(),
        );

        runCliEffect(mainEffect);
      },
    );

  reconcile
    .command("deployment-manifest")
    .description(
      "Reconcile the deployment manifest after a confirmed protocol initialization",
    )
    .requiredOption(
      "--out <path>",
      "Destination filepath for the contract deployment info JSON",
    )
    .requiredOption(
      "--init-tx-hash <hex>",
      "32-byte protocol initialization transaction hash",
    )
    .option(
      "--run-state <path>",
      "Deployment run-state path the deployment's prepare-hub-oracle-one-shot-nonce wrote (default: MIDGARD_RUN_STATE_PATH or deploymentInfo/midgard-run-state.json)",
    )
    .option("--json", "Print machine-readable JSON output", true)
    .action(
      async (options: {
        readonly out: string;
        readonly initTxHash: string;
        readonly runState?: string;
      }) => {
        let initTxHash: string;
        try {
          initTxHash = parseHexBytes(
            options.initTxHash,
            "initTxHash",
            32,
          ).toString("hex");
        } catch (error) {
          failCli("reconcile deployment-manifest", error);
          return;
        }

        const mainEffect = provideTxServices(
          ContractDeploymentInfo.reconcileInitializedDeploymentManifestProgram({
            outputPath: options.out,
            initTxHash,
            ...(options.runState === undefined
              ? {}
              : { runStatePath: options.runState }),
          }).pipe(tapJson()),
        );

        runCliEffect(mainEffect);
      },
    );

  reconcile
    .command("deposit-projected")
    .description(
      "Inspect deposit visibility and projection into the L2 mempool ledger (read-only)",
    )
    .option(
      "--event-id <hex>",
      "Canonical OutputReference CBOR deposit event id",
    )
    .option(
      "--cardano-tx-hash <hex>",
      "32-byte Cardano deposit transaction hash",
    )
    .option("--json", "Print machine-readable JSON output", true)
    .action(
      async (options: {
        readonly eventId?: string;
        readonly cardanoTxHash?: string;
      }) => {
        let eventId: Buffer | undefined;
        let cardanoTxHash: Buffer | undefined;
        try {
          eventId =
            options.eventId === undefined
              ? undefined
              : parseEventId(options.eventId, "eventId");
          cardanoTxHash =
            options.cardanoTxHash === undefined
              ? undefined
              : parseHexBytes(options.cardanoTxHash, "cardanoTxHash", 32);
          if (eventId === undefined && cardanoTxHash === undefined) {
            throw new Error("Provide --event-id or --cardano-tx-hash.");
          }
        } catch (error) {
          failCli("reconcile deposit-projected", error);
          return;
        }

        const mainEffect = provideDatabaseServices(
          ReconcileCommand.reconcileDepositProjectedProgram({
            eventId,
            cardanoTxHash,
          }).pipe(tapJson()),
        );

        runCliEffect(mainEffect);
      },
    );

  reconcile
    .command("tx-committed")
    .description("Reconcile an L2 transaction's local commit status")
    .requiredOption("--tx-hash <hex>", "32-byte Midgard L2 transaction id")
    .option("--json", "Print machine-readable JSON output", true)
    .action(async (options: { readonly txHash: string }) => {
      let txHash: Buffer;
      try {
        txHash = parseHexBytes(options.txHash, "txHash", 32);
      } catch (error) {
        failCli("reconcile tx-committed", error);
        return;
      }
      const mainEffect = provideDatabaseServices(
        ReconcileCommand.reconcileTxCommittedProgram({ txHash }).pipe(
          tapJson(),
        ),
      );

      runCliEffect(mainEffect);
    });

  reconcile
    .command("da-attested")
    .description(
      "Reconcile local DA payload and canonical state-queue DA commitment status",
    )
    .requiredOption("--header-hash <hex>", "28-byte block header hash")
    .option(
      "--repair",
      "Backfill missing local DA payload rows from finalized journals",
    )
    .option("--json", "Print machine-readable JSON output", true)
    .action(
      async (options: {
        readonly headerHash: string;
        readonly repair?: boolean;
      }) => {
        let headerHash: Buffer;
        try {
          headerHash = parseHexBytes(options.headerHash, "headerHash", 28);
        } catch (error) {
          failCli("reconcile da-attested", error);
          return;
        }
        const mainEffect = provideDatabaseTxServices(
          ReconcileCommand.reconcileDaAttestedProgram({
            headerHash,
            repair: options.repair === true,
          }).pipe(tapJson()),
        );

        runCliEffect(mainEffect);
      },
    );

  reconcile
    .command("block-committed")
    .description(
      "Reconcile block commitment in canonical state_queue/local journals",
    )
    .requiredOption("--header-hash <hex>", "28-byte block header hash")
    .option("--json", "Print machine-readable JSON output", true)
    .action(async (options: { readonly headerHash: string }) => {
      let headerHash: Buffer;
      try {
        headerHash = parseHexBytes(options.headerHash, "headerHash", 28);
      } catch (error) {
        failCli("reconcile block-committed", error);
        return;
      }
      const mainEffect = provideDatabaseTxServices(
        ReconcileCommand.reconcileBlockCommittedProgram({ headerHash }).pipe(
          tapJson(),
        ),
      );

      runCliEffect(mainEffect);
    });

  reconcile
    .command("retention-check")
    .description(
      "Check retained DA payload retention deadlines; with --alert-threshold-ms, lists still-challengeable records inside that threshold and exits nonzero when any is listed (every merged payload passes through it on its way to pruning, so this is information, not a health gate)",
    )
    .option(
      "--alert-threshold-ms <ms>",
      "Alert when a still-challengeable record has at most this many milliseconds left; must be below the merged-payload window, the challengeability horizon minus block maturity (no default: without it no deadline alert is raised)",
    )
    .option("--json", "Print machine-readable JSON output", true)
    .action(async (options: { readonly alertThresholdMs?: string }) => {
      let alertThresholdMs: number | undefined;
      try {
        alertThresholdMs = RetentionCheck.parseRetentionAlertThresholdOption(
          options.alertThresholdMs,
        );
      } catch (error) {
        failCli("reconcile retention-check", error);
        return;
      }
      const mainEffect = provideDatabaseTxServices(
        RetentionCheck.retentionCheckProgram(alertThresholdMs).pipe(tapJson()),
      ).pipe(
        Effect.tap((result) =>
          Effect.sync(() => {
            process.exitCode = RetentionCheck.retentionCheckExitCode(result);
          }),
        ),
      );

      runCliEffect(mainEffect);
    });

  reconcile
    .command("merge-complete")
    .description(
      "Report merge completion for a committed block header (read-only; the node's scheduled merge fiber merges)",
    )
    .requiredOption("--header-hash <hex>", "28-byte block header hash")
    .option("--json", "Print machine-readable JSON output", true)
    .action(async (options: { readonly headerHash: string }) => {
      let headerHash: Buffer;
      try {
        headerHash = parseHexBytes(options.headerHash, "headerHash", 28);
      } catch (error) {
        failCli("reconcile merge-complete", error);
        return;
      }
      const mainEffect = provideNodeRuntimeServices(
        ReconcileCommand.reconcileMergeCompleteProgram({
          headerHash,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
