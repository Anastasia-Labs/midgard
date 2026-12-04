import {
  assertReferenceScriptAuthUnexpired,
  type ReferenceScriptAuthPolicy,
} from "@al-ft/midgard-sdk/state-queue";
import { type Command } from "commander";
import { Effect } from "effect";

import {
  parseL1AddressOption,
  parsePositiveIntegerOption,
  provideOperatorTxServices,
  provideReferenceScriptDeploymentServices,
  runCliEffect,
  tapJson,
  writeJson,
} from "./commands/cli-runtime.js";
import { formatJson } from "./commands/command-utils.js";
import * as ContractDeploymentInfo from "./commands/contract-deployment-info.js";
import * as DeploymentRunStateCommand from "./commands/deployment-run-state.js";
import { canonicalSlotConfigForLucid } from "./lucid-time.js";
import * as Services from "./services/index.js";
import { stripOperatorWalletScriptRefsProgram } from "./transactions/operator-wallet-script-ref-strip.js";
import {
  liveReferenceScriptDeployment,
  referenceScriptSweepLimitsFromProtocolParameters,
} from "./transactions/reference-script-sweep.reference-script-fee.js";
import { sweepRetiredReferenceScriptsProgram } from "./transactions/reference-script-sweep.sweep-retired-reference-scripts-program.js";
import {
  ensureNodeRuntimeReferenceScriptsProgram,
  nodeRuntimeReferenceScriptTargets,
  planNodeRuntimeReferenceScriptsProgram,
  referenceScriptWalletStatusProgram,
} from "./transactions/reference-scripts.js";

/** The current protocol parameters as the sweep and strip batch limits. */
const readBatchLimits = (lucidService: Services.Lucid) =>
  Effect.tryPromise({
    try: async () => {
      const { snapshot } =
        await ContractDeploymentInfo.cardanoProtocolParametersIdentityFromLedger(
          ContractDeploymentInfo.ledgerProtocolParametersReader(lucidService),
        );
      return referenceScriptSweepLimitsFromProtocolParameters(snapshot);
    },
    catch: (cause) =>
      new Error(`Failed to read current protocol parameters: ${String(cause)}`),
  });

/** Publishing, inspecting and sweeping the reference-script wallet. */
export const registerReferenceScriptCommands = (program: Command): void => {
  program
    .command("deploy-reference-script-node-runtime")
    .description("Publish every reference script the node runtime needs")
    .option(
      "--contract-deployment-info-output <path>",
      "Optional override path for the contract deployment info JSON written after reference-script deployment completes",
    )
    .option(
      "--plan-only",
      "Print the reference-script deployment plan without publishing transactions",
    )
    .option(
      "--run-state <path>",
      "Deployment run-state path used to resume reference-script auth policy identity",
    )
    .option(
      "--fresh-redeploy",
      "Create a replacement reference-script auth policy instead of reusing run-state/manifest identity",
    )
    .option(
      "--fresh-redeploy-reason <text>",
      "Required reason when --fresh-redeploy is used",
    )
    .action(async (_args, options) => {
      const commandOptions = options.opts();
      const { contractDeploymentInfoOutput, planOnly } = commandOptions;
      const runOptions =
        DeploymentRunStateCommand.resolveDeploymentRunCliOptions(
          commandOptions,
        );
      const mainEffect = provideReferenceScriptDeploymentServices(
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          const lucidService = yield* Services.Lucid;
          yield* lucidService.switchToOperatorsMainWallet;
          yield* lucidService.switchToReferenceScriptWallet;
          const manifestOutputPath =
            typeof contractDeploymentInfoOutput === "string"
              ? contractDeploymentInfoOutput
              : ContractDeploymentInfo.defaultContractDeploymentInfoOutputPath();
          const existingManifest = runOptions.freshRedeploy
            ? null
            : yield* Effect.try({
                try: () =>
                  DeploymentRunStateCommand.readExistingDeploymentManifest(
                    manifestOutputPath,
                  ),
                catch: (cause) =>
                  cause instanceof Error ? cause : new Error(String(cause)),
              });
          if (
            existingManifest !== null &&
            nodeConfig.MIDGARD_DA_SCHEME !== undefined &&
            nodeConfig.MIDGARD_DA_SCHEME !== existingManifest.da.scheme
          ) {
            return yield* Effect.fail(
              new Error(
                `Refusing deploy-reference-script-node-runtime: MIDGARD_DA_SCHEME=${nodeConfig.MIDGARD_DA_SCHEME} conflicts with existing manifest da.scheme=${existingManifest.da.scheme}`,
              ),
            );
          }
          const daScheme =
            existingManifest?.da.scheme ??
            nodeConfig.MIDGARD_DA_SCHEME ??
            "committee-v1";
          const deployment = {
            options: runOptions,
            network: nodeConfig.NETWORK,
            hubOracleOneShotTxHash: nodeConfig.HUB_ORACLE_ONE_SHOT_TX_HASH,
            hubOracleOneShotOutputIndex:
              nodeConfig.HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX,
            manifestOutputPath,
            existingManifest,
          };
          const baseContracts = yield* Services.AlwaysSucceedsContract;
          // The scripts take the slot mapping Lucid reads through the L1
          // access, a named network's only when it equals its static one.
          const l1SlotConfig = yield* Effect.try({
            try: () =>
              Services.derivedDeploymentL1SlotConfig(
                nodeConfig.NETWORK,
                canonicalSlotConfigForLucid(lucidService.api),
              ),
            catch: (cause) =>
              cause instanceof Error ? cause : new Error(String(cause)),
          });
          const contractsFor = (authPolicy: ReferenceScriptAuthPolicy) =>
            Services.withRealStateQueueAndOperatorContracts(
              nodeConfig.NETWORK,
              baseContracts,
              {
                txHash: nodeConfig.HUB_ORACLE_ONE_SHOT_TX_HASH,
                outputIndex: nodeConfig.HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX,
              },
              Services.derivedRealContractDeploymentParametersFromEnvironment({
                daScheme,
                referenceScriptAuth: authPolicy,
                l1SlotConfig,
              }),
            );
          const { contracts } =
            planOnly === true
              ? yield* DeploymentRunStateCommand.resolveReferenceScriptAuthPolicyProgram(
                  {
                    ...deployment,
                    lucid: lucidService.referenceScriptsApi,
                    timelockDurationMs:
                      nodeConfig.REFERENCE_SCRIPT_AUTH_TIMELOCK_MS,
                    persistRunState: false,
                  },
                ).pipe(
                  Effect.flatMap(contractsFor),
                  Effect.map((contracts) => ({ contracts })),
                )
              : yield* DeploymentRunStateCommand.resolvePublishableReferenceScriptAuthPolicyProgram(
                  {
                    deployment,
                    lucid: lucidService.referenceScriptsApi,
                    referenceScriptsAddress:
                      lucidService.referenceScriptsAddress,
                    timelockDurationMs:
                      nodeConfig.REFERENCE_SCRIPT_AUTH_TIMELOCK_MS,
                    contractsFor,
                  },
                );
          yield* Effect.try({
            try: () =>
              assertReferenceScriptAuthUnexpired({
                lucid: lucidService.referenceScriptsApi,
                policy: contracts.referenceScriptAuth,
                scopeName: `deploy-reference-script-node-runtime`,
                targetNames: nodeRuntimeReferenceScriptTargets(contracts).map(
                  ({ name }) => name,
                ),
              }),
            catch: (cause) =>
              cause instanceof Error
                ? cause
                : new Error(
                    `Reference-script auth guard failed: ${String(cause)}`,
                  ),
          });
          if (planOnly === true) {
            const plan = yield* planNodeRuntimeReferenceScriptsProgram(
              lucidService.referenceScriptsApi,
              contracts,
              contracts.referenceScriptAuth,
              lucidService.referenceScriptsAddress,
            );
            writeJson(plan);
            return { mode: "plan" as const, plan };
          }
          const published = yield* ensureNodeRuntimeReferenceScriptsProgram(
            lucidService.referenceScriptsApi,
            contracts,
            contracts.referenceScriptAuth,
            lucidService.api,
            lucidService.referenceScriptsAddress,
          );
          return { mode: "publish" as const, published };
        }).pipe(
          Effect.tap((result) => {
            if (result.mode === "plan") {
              return Effect.logInfo(
                `deploy-reference-script-node-runtime plan-only completed: ${formatJson(result.plan)}`,
              );
            }
            return Effect.logInfo(
              `deploy-reference-script-node-runtime completed: ${JSON.stringify(
                result.published.map(({ name, utxo }) => ({
                  name,
                  outRef: `${utxo.txHash}#${utxo.outputIndex}`,
                })),
              )}`,
            );
          }),
        ),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("reference-script-wallet-status")
    .description(
      "Print total, plain ADA-only, and scriptRef/token-bearing balances for L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS",
    )
    .option("--json", "Print machine-readable JSON", true)
    .action(async () => {
      const mainEffect = provideOperatorTxServices(
        Effect.gen(function* () {
          const lucidService = yield* Services.Lucid;
          yield* lucidService.switchToReferenceScriptWallet;
          return yield* referenceScriptWalletStatusProgram(
            lucidService.referenceScriptsApi,
            lucidService.referenceScriptsAddress,
          );
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("sweep-reference-script-wallet")
    .description(
      "Reclaim the ADA in reference-script UTxOs of one retired auth policy, in confirmed batches; burns the retired tokens while the policy is satisfiable, otherwise quarantines them",
    )
    .requiredOption(
      "--retired-auth-policy <policyId>",
      "Reference-script auth policy of the retired deployment; only UTxOs carrying a reference script and a token of this policy are spent",
    )
    .option(
      "--retired-auth-policy-script <cborHex>",
      "Native script CBOR of the retired policy; lets the sweep burn its tokens while the policy is still satisfiable",
    )
    .option(
      "--quarantine-address <address>",
      "Receives the retired tokens with minimum ADA when they cannot be burned (default: the reference-script wallet address)",
    )
    .option(
      "--max-reference-script-bytes-per-batch <bytes>",
      "Lower the per-transaction reference-script byte budget (default: 90% of the protocol maximum)",
      (value) =>
        parsePositiveIntegerOption(
          value,
          "--max-reference-script-bytes-per-batch",
        ),
    )
    .option(
      "--execute",
      "Submit the batches. Without this flag the command only prints the plan.",
    )
    .option(
      "--i-am-retiring-reference-scripts",
      "Required with --execute; confirms the retired policy's reference scripts are no longer live.",
    )
    .action(async (_args, options) => {
      const opts = options.opts() as {
        readonly retiredAuthPolicy: string;
        readonly retiredAuthPolicyScript?: string;
        readonly quarantineAddress?: string;
        readonly maxReferenceScriptBytesPerBatch?: number;
        readonly execute?: boolean;
        readonly iAmRetiringReferenceScripts?: boolean;
      };
      const mainEffect = provideOperatorTxServices(
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          const contracts = yield* Services.MidgardContracts;
          const lucidService = yield* Services.Lucid;
          yield* lucidService.switchToReferenceScriptWallet;
          const quarantineAddress = yield* Effect.try({
            try: () =>
              opts.quarantineAddress === undefined
                ? undefined
                : parseL1AddressOption(
                    opts.quarantineAddress,
                    "--quarantine-address",
                    nodeConfig.NETWORK,
                  ),
            catch: (cause) =>
              cause instanceof Error
                ? cause
                : new Error(
                    `Failed to parse --quarantine-address: ${String(cause)}`,
                  ),
          });
          const limits = yield* readBatchLimits(lucidService);
          return yield* sweepRetiredReferenceScriptsProgram({
            lucid: lucidService.referenceScriptsApi,
            referenceScriptsAddress: lucidService.referenceScriptsAddress,
            live: liveReferenceScriptDeployment(contracts),
            limits,
            options: {
              retiredAuthPolicyId: opts.retiredAuthPolicy,
              ...(opts.retiredAuthPolicyScript === undefined
                ? {}
                : {
                    retiredAuthPolicyScript: {
                      type: "Native" as const,
                      script: opts.retiredAuthPolicyScript.trim().toLowerCase(),
                    },
                  }),
              ...(quarantineAddress === undefined ? {} : { quarantineAddress }),
              ...(opts.maxReferenceScriptBytesPerBatch === undefined
                ? {}
                : {
                    maxReferenceScriptBytesPerBatch:
                      opts.maxReferenceScriptBytesPerBatch,
                  }),
              execute: opts.execute === true,
              acknowledgeRetirement: opts.iAmRetiringReferenceScripts === true,
            },
          });
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("strip-operator-wallet-script-refs")
    .description(
      "Spend every operator-wallet UTxO that carries a reference script back to the operator wallet without one, in confirmed batches; lovelace and tokens stay in the wallet, less the fees",
    )
    .option(
      "--max-reference-script-bytes-per-batch <bytes>",
      "Lower the per-transaction reference-script byte budget (default: 90% of the protocol maximum)",
      (value) =>
        parsePositiveIntegerOption(
          value,
          "--max-reference-script-bytes-per-batch",
        ),
    )
    .option(
      "--execute",
      "Submit the batches. Without this flag the command only prints the plan.",
    )
    .action(async (_args, options) => {
      const opts = options.opts() as {
        readonly maxReferenceScriptBytesPerBatch?: number;
        readonly execute?: boolean;
      };
      const mainEffect = provideOperatorTxServices(
        Effect.gen(function* () {
          const contracts = yield* Services.MidgardContracts;
          const lucidService = yield* Services.Lucid;
          yield* lucidService.switchToOperatorsMainWallet;
          const limits = yield* readBatchLimits(lucidService);
          return yield* stripOperatorWalletScriptRefsProgram({
            lucid: lucidService.api,
            contracts,
            referenceScriptsWalletAddress:
              lucidService.referenceScriptsWalletAddress,
            limits,
            options: {
              execute: opts.execute === true,
              ...(opts.maxReferenceScriptBytesPerBatch === undefined
                ? {}
                : {
                    maxReferenceScriptBytesPerBatch:
                      opts.maxReferenceScriptBytesPerBatch,
                  }),
            },
          });
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
