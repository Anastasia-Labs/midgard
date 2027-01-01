import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { type Command } from "commander";
import { Effect } from "effect";

import {
  failCli,
  provideLucidOnlyServices,
  provideOperatorTxServices,
  provideTxServices,
  runCliEffect,
  writeJson,
} from "./commands/cli-runtime.js";
import { formatJson } from "./commands/command-utils.js";
import * as ContractDeploymentInfo from "./commands/contract-deployment-info.js";
import * as DeploymentRunStateCommand from "./commands/deployment-run-state.js";
import { hubOracleNonceCliOutput } from "./commands/prepare-hub-oracle-nonce.cli-output.js";
import * as PrepareHubOracleNonce from "./commands/prepare-hub-oracle-nonce.js";
import { nodeHubOracleNonceOriginSource } from "./commands/prepare-hub-oracle-nonce.l1-origin.js";
import { hubOracleNonceRunStateHooks } from "./commands/prepare-hub-oracle-nonce.run-state-hooks.js";
import * as Services from "./services/index.js";
import * as Initialization from "./transactions/initialization.js";
import * as PhasMembershipRegistration from "./transactions/phas-membership-registration.js";

/** Deploying the protocol: hub-oracle nonce, initialization and the deployment manifest. */
export const registerDeployCommands = (program: Command): void => {
  program
    .command("prepare-hub-oracle-one-shot-nonce")
    .description(
      "Create a fresh marked operator-wallet UTxO for HUB_ORACLE_ONE_SHOT_* in a new deployment",
    )
    .option(
      "--amount-lovelace <lovelace>",
      "Lovelace to lock in the marked nonce output",
      PrepareHubOracleNonce.DEFAULT_NONCE_LOVELACE.toString(10),
    )
    .option(
      "--dry-run",
      "Only inspect operator-wallet readiness; do not submit a transaction",
    )
    .option(
      "--run-state <path>",
      "Deployment run-state path used to prevent accidental identity replacement",
    )
    .option(
      "--fresh-redeploy",
      "Allow creation of a replacement deployment identity",
    )
    .option(
      "--fresh-redeploy-reason <text>",
      "Required reason when --fresh-redeploy is used",
    )
    .option("--json", "Print machine-readable JSON")
    .action(async (_args, options) => {
      const opts = options.opts();
      const runOptions =
        DeploymentRunStateCommand.resolveDeploymentRunCliOptions(opts);
      let amountLovelace: bigint;
      try {
        amountLovelace = PrepareHubOracleNonce.parseNonceLovelaceOption(
          opts.amountLovelace,
        );
      } catch (error) {
        failCli("prepare-hub-oracle-one-shot-nonce", error);
        return;
      }

      let pendingAttempt: DeploymentRunStateCommand.PendingHubOracleNonceAttempt | null =
        null;
      if (!opts.dryRun && !runOptions.freshRedeploy) {
        try {
          pendingAttempt =
            await DeploymentRunStateCommand.loadPendingHubOracleNonceAttempt({
              options: runOptions,
            });
        } catch (error) {
          failCli("prepare-hub-oracle-one-shot-nonce", error);
          return;
        }
      }

      if (pendingAttempt !== null) {
        const attempt = pendingAttempt;
        const mainEffect = provideLucidOnlyServices(
          Effect.gen(function* () {
            const nodeConfig = yield* Services.NodeConfig;
            const result =
              yield* PrepareHubOracleNonce.reconcileHubOracleOneShotNonceAttemptProgram(
                attempt,
                {
                  onTxHashConfirmed: hubOracleNonceRunStateHooks(
                    runOptions,
                    nodeConfig.NETWORK,
                  ).onTxHashConfirmed,
                },
              );
            yield* Effect.tryPromise({
              try: () =>
                DeploymentRunStateCommand.recordHubOracleNonce({
                  options: runOptions,
                  network: nodeConfig.NETWORK,
                  txHash: result.txHash,
                  outputIndex: result.outputIndex,
                  outRef: result.outRef,
                }),
              catch: (cause) =>
                cause instanceof Error
                  ? cause
                  : new Error(
                      `Failed to record hub-oracle nonce in run state: ${String(cause)}`,
                    ),
            });
            return result;
          }).pipe(
            Effect.tap((result) =>
              Effect.sync(() => {
                process.stdout.write(
                  hubOracleNonceCliOutput(result, {
                    json: opts.json === true,
                    verb: "reconciled",
                  }),
                );
              }),
            ),
          ),
        );
        runCliEffect(mainEffect);
        return;
      }

      try {
        if (!opts.dryRun) {
          await DeploymentRunStateCommand.guardHubOracleNonceCreation({
            options: runOptions,
          });
        }
      } catch (error) {
        failCli("prepare-hub-oracle-one-shot-nonce", error);
        return;
      }

      if (opts.dryRun) {
        const mainEffect = provideLucidOnlyServices(
          PrepareHubOracleNonce.inspectOperatorWalletForNonceProgram(
            amountLovelace,
          ).pipe(
            Effect.tap((result) =>
              Effect.sync(() => {
                if (opts.json) {
                  writeJson(result);
                  return;
                }
                process.stdout.write(
                  [
                    `operator address=${result.address}`,
                    `requested nonce lovelace=${result.requestedNonceLovelace}`,
                    `spendable utxos=${result.spendableUtxos.length.toString()}`,
                    `total spendable lovelace=${result.totalSpendableLovelace}`,
                  ].join("\n") + "\n",
                );
              }),
            ),
          ),
        );
        runCliEffect(mainEffect);
        return;
      }

      const mainEffect = provideLucidOnlyServices(
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          const result = yield* Effect.scoped(
            Effect.gen(function* () {
              const l1Origin =
                yield* nodeHubOracleNonceOriginSource(nodeConfig);
              return yield* PrepareHubOracleNonce.prepareHubOracleOneShotNonceProgram(
                amountLovelace,
                {
                  ...hubOracleNonceRunStateHooks(
                    runOptions,
                    nodeConfig.NETWORK,
                  ),
                  ...(l1Origin === undefined ? {} : { l1Origin }),
                },
              );
            }),
          );
          yield* Effect.tryPromise({
            try: () =>
              DeploymentRunStateCommand.recordHubOracleNonce({
                options: runOptions,
                network: nodeConfig.NETWORK,
                txHash: result.txHash,
                outputIndex: result.outputIndex,
                outRef: result.outRef,
              }),
            catch: (cause) =>
              cause instanceof Error
                ? cause
                : new Error(
                    `Failed to record hub-oracle nonce in run state: ${String(cause)}`,
                  ),
          });
          return result;
        }).pipe(
          Effect.tap((result) =>
            Effect.sync(() => {
              process.stdout.write(
                hubOracleNonceCliOutput(result, {
                  json: opts.json === true,
                  verb: "prepared",
                }),
              );
            }),
          ),
        ),
      );
      runCliEffect(mainEffect);
    });

  program
    .command("init")
    .description(
      "Initialize hub-oracle, state_queue, registered/active/retired operators, and scheduler roots",
    )
    .option(
      "--contract-deployment-info-output <path>",
      "Optional override path for the contract deployment info JSON written after initialization completes",
    )
    .option(
      "--run-state <path>",
      "Deployment run-state path the deployment's prepare-hub-oracle-one-shot-nonce wrote (default: MIDGARD_RUN_STATE_PATH or deploymentInfo/midgard-run-state.json)",
    )
    .action(async (_args, options) => {
      const { contractDeploymentInfoOutput, runState } = options.opts();
      const mainEffect = provideTxServices(
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          if (
            (nodeConfig.MIDGARD_DA_SCHEME ?? "committee-v1") ===
              "celestia-v1" &&
            nodeConfig.MIDGARD_CELESTIA_NAMESPACE.length === 0
          ) {
            return yield* Effect.fail(
              new Error(
                "MIDGARD_CELESTIA_NAMESPACE must be set before initializing a celestia-v1 deployment",
              ),
            );
          }
          const txHash = yield* Initialization.program(
            typeof runState === "string" ? runState : undefined,
          );
          const manifestOutputPath =
            typeof contractDeploymentInfoOutput === "string"
              ? contractDeploymentInfoOutput
              : ContractDeploymentInfo.defaultContractDeploymentInfoOutputPath();
          const manifestPath =
            yield* ContractDeploymentInfo.writeLiveContractDeploymentInfoProgram(
              manifestOutputPath,
              {
                ...(typeof runState === "string"
                  ? { runStatePath: runState }
                  : {}),
                hubOracleOneShotStatus: "consumed_by_init",
                steps: {
                  initProtocol: {
                    status: "complete",
                    txHash,
                  },
                },
              },
            );
          yield* Effect.logInfo(
            `contract deployment info written: ${manifestPath}`,
          );
          return txHash;
        }).pipe(
          Effect.tap((txHash) =>
            Effect.logInfo(`init completed: txHash=${txHash}`),
          ),
        ),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("deployment-status")
    .description(
      "Print live protocol deployment status for configured contracts",
    )
    .action(async () => {
      // The contracts are not loaded: a live nonce needs none, and a spent
      // one needs only the hub-oracle policy it parameterizes.
      const mainEffect = provideLucidOnlyServices(
        Effect.gen(function* () {
          const manifestVerification = yield* Effect.either(
            ContractDeploymentInfo.verifyConfiguredDeploymentManifestIfPresentProgram,
          );
          const lucidService = yield* Services.Lucid;
          const keys = yield* Initialization.configuredProtocolDeploymentKeys();
          const status = yield* Initialization.fetchProtocolDeploymentStatus(
            {
              lucid: lucidService.api,
              viewSlot: lucidService.viewSlot(),
              hubOraclePolicyId: Initialization.hubOraclePolicyOfNonce(
                keys.nonce,
              ),
            },
            keys,
          );
          process.stdout.write(
            `${formatJson({
              manifest:
                manifestVerification._tag === "Right"
                  ? (manifestVerification.right ?? {
                      ok: false,
                      mismatches: ["deployment manifest file not found"],
                      recommendation: "fresh_redeploy_required",
                    })
                  : {
                      ok: false,
                      mismatches: [
                        formatUnknownError(manifestVerification.left),
                      ],
                      recommendation: "fresh_redeploy_required",
                    },
              protocol: status,
            })}\n`,
          );
        }),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("export-contract-deployment-info")
    .description(
      "Write contract deployment info JSON for the currently configured live validator bundle",
    )
    .requiredOption(
      "--out <path>",
      "Destination filepath for the contract deployment info JSON",
    )
    .option(
      "--run-state <path>",
      "Deployment run-state path the deployment's prepare-hub-oracle-one-shot-nonce wrote (default: MIDGARD_RUN_STATE_PATH or deploymentInfo/midgard-run-state.json)",
    )
    .action(async (_args, options) => {
      const { out, runState } = options.opts();
      const mainEffect = provideTxServices(
        ContractDeploymentInfo.writeLiveContractDeploymentInfoProgram(
          out,
          typeof runState === "string" ? { runStatePath: runState } : {},
        ).pipe(
          Effect.tap((outputPath) =>
            Effect.logInfo(
              `export-contract-deployment-info completed: ${outputPath}`,
            ),
          ),
        ),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("register-phas-membership-reward-account")
    .description(
      "Explicitly register the canonical PHAS membership reward account for an existing deployment",
    )
    .action(async () => {
      const mainEffect = provideOperatorTxServices(
        Effect.gen(function* () {
          const lucidService = yield* Services.Lucid;
          yield* lucidService.switchToOperatorsMainWallet;
          return yield* PhasMembershipRegistration.ensurePhasMembershipRewardAccountRegisteredProgram(
            lucidService.api,
          );
        }).pipe(
          Effect.tap((result) =>
            Effect.logInfo(
              `register-phas-membership-reward-account completed: ${formatJson(
                result,
              )}`,
            ),
          ),
        ),
      );

      runCliEffect(mainEffect);
    });
};
