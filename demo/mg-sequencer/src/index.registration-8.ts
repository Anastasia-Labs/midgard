import "./index.registration-7.js";

import { readFileSync } from "node:fs";

import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Effect, pipe } from "effect";

import {
  failCli,
  parseL1AddressOption,
  parsePositiveIntegerOption,
  provideOperatorTxServices,
  runCliEffect,
  tapJson,
} from "./commands/cli-runtime.js";
import * as ContractDeploymentInfo from "./commands/contract-deployment-info.js";
import { program } from "./index.registration.js";
import * as Services from "./services/index.js";
import type { IntentJournal } from "./services/intent-journal.js";
import { stripOperatorWalletScriptRefsProgram } from "./transactions/operator-wallet-script-ref-strip.js";
import * as OperatorCommands from "./transactions/operators/commands.js";
import {
  liveReferenceScriptDeployment,
  referenceScriptSweepLimitsFromProtocolParameters,
} from "./transactions/reference-script-sweep.reference-script-fee.js";
import { sweepRetiredReferenceScriptsProgram } from "./transactions/reference-script-sweep.sweep-retired-reference-scripts-program.js";
import * as RegisterActiveOperator from "./transactions/register-active-operator.js";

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

program
  .command("sweep-reference-script-wallet")
  .description(
    "Reclaim the ADA in reference-script UTxOs of one retired (or tearing-down) auth policy, in confirmed batches; burns tokens while the policy is satisfiable, otherwise quarantines them",
  )
  .option(
    "--manifest <path>",
    "Deployment manifest JSON (extracts referenceScriptAuthPolicy.policyId and native script CBOR automatically)",
  )
  .option(
    "--retired-auth-policy <policyId>",
    "Reference-script auth policy of the deployment to sweep (optional when --manifest is passed)",
  )
  .option(
    "--retired-auth-policy-script <cborHex>",
    "Native script CBOR of the policy; lets the sweep burn its tokens while the policy is still satisfiable",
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
    "--teardown-live-deployment",
    "Permit sweeping the currently configured deployment's own reference scripts during teardown (requires --confirm-hub-oracle)",
  )
  .option(
    "--confirm-hub-oracle <policyId>",
    "Must equal the live deployment's hub-oracle policy ID when --teardown-live-deployment is set",
  )
  .option(
    "--force-live-teardown",
    "Bypass the empty state-queue and zero active-operators safety check under --teardown-live-deployment",
  )
  .option(
    "--execute",
    "Submit the batches. Without this flag the command only prints the plan.",
  )
  .option(
    "--i-am-retiring-reference-scripts",
    "Required with --execute; confirms the policy's reference scripts are no longer needed.",
  )
  .action(async (_args, options) => {
    const opts = options.opts() as {
      readonly manifest?: string;
      readonly retiredAuthPolicy?: string;
      readonly retiredAuthPolicyScript?: string;
      readonly quarantineAddress?: string;
      readonly maxReferenceScriptBytesPerBatch?: number;
      readonly teardownLiveDeployment?: boolean;
      readonly confirmHubOracle?: string;
      readonly forceLiveTeardown?: boolean;
      readonly execute?: boolean;
      readonly iAmRetiringReferenceScripts?: boolean;
    };
    const mainEffect = provideOperatorTxServices(
      Effect.gen(function* () {
        const nodeConfig = yield* Services.NodeConfig;
        const contracts = yield* Services.MidgardContracts;
        const lucidService = yield* Services.Lucid;
        let retiredAuthPolicy = opts.retiredAuthPolicy;
        let retiredAuthPolicyScript = opts.retiredAuthPolicyScript;
        if (opts.manifest !== undefined) {
          const parsed = yield* Effect.try({
            try: () =>
              JSON.parse(readFileSync(opts.manifest!, "utf8")) as {
                referenceScriptAuthPolicy?: {
                  policyId?: string;
                  nativeScript?: { cborHex?: string };
                };
              },
            catch: (cause) =>
              new Error(
                `Failed to read --manifest ${opts.manifest}: ${String(cause)}`,
              ),
          });
          retiredAuthPolicy ??= parsed.referenceScriptAuthPolicy?.policyId;
          retiredAuthPolicyScript ??=
            parsed.referenceScriptAuthPolicy?.nativeScript?.cborHex;
        }
        if (!retiredAuthPolicy) {
          return yield* Effect.fail(
            new Error(
              "Pass --manifest <path> or --retired-auth-policy <policyId>",
            ),
          );
        }
        const allowLiveDeploymentTeardown =
          opts.teardownLiveDeployment === true;
        if (allowLiveDeploymentTeardown) {
          const liveHubOracle = contracts.hubOracle.policyId.toLowerCase();
          if (opts.confirmHubOracle?.trim().toLowerCase() !== liveHubOracle) {
            return yield* Effect.fail(
              new Error(
                `--teardown-live-deployment requires --confirm-hub-oracle ${liveHubOracle}`,
              ),
            );
          }
          if (opts.forceLiveTeardown !== true) {
            const [queueUtxos, directory] = yield* Effect.all([
              SDKStateQueue.fetchSortedStateQueueUTxOsProgram(
                lucidService.api,
                {
                  stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
                  stateQueuePolicyId: contracts.stateQueue.policyId,
                },
              ),
              SDKOperators.fetchOperatorDirectorySnapshotProgram(
                lucidService.api,
                contracts,
              ),
            ]);
            const unmergedBlocks = Math.max(0, queueUtxos.length - 1);
            const activeCount = directory.active.filter(
              (node) => node.datum.key !== "Empty",
            ).length;
            if (unmergedBlocks > 0 || activeCount > 0) {
              return yield* Effect.fail(
                new Error(
                  `Refusing live reference-script teardown while deployment still has ${unmergedBlocks.toString()} queued block(s) and ${activeCount.toString()} active operator(s); drain/retire first or pass --force-live-teardown`,
                ),
              );
            }
          }
        }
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
            retiredAuthPolicyId: retiredAuthPolicy,
            ...(retiredAuthPolicyScript === undefined
              ? {}
              : {
                  retiredAuthPolicyScript: {
                    type: "Native" as const,
                    script: retiredAuthPolicyScript.trim().toLowerCase(),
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
            allowLiveDeploymentTeardown,
          },
        });
      }).pipe(tapJson()),
    );

    runCliEffect(mainEffect);
  });

program
  .command("strip-operator-wallet-script-refs")
  .description(
    "Spend every selected wallet UTxO that carries a reference script back to the same wallet without one, in confirmed batches; lovelace and tokens stay in the wallet, less the fees",
  )
  .option(
    "--wallet <role>",
    "Target wallet: operator | merge | settlement | all (default: operator)",
    "operator",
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
      readonly wallet: string;
      readonly maxReferenceScriptBytesPerBatch?: number;
      readonly execute?: boolean;
    };
    const walletRole = opts.wallet.trim().toLowerCase();
    if (!["operator", "merge", "settlement", "all"].includes(walletRole)) {
      failCli(
        "strip-operator-wallet-script-refs",
        new Error(
          `Unsupported --wallet "${opts.wallet}". Expected operator, merge, settlement, or all.`,
        ),
      );
      return;
    }
    const roles: readonly ("operator" | "merge" | "settlement")[] =
      walletRole === "all"
        ? ["operator", "merge", "settlement"]
        : [walletRole as "operator" | "merge" | "settlement"];
    const mainEffect = provideOperatorTxServices(
      Effect.gen(function* () {
        const nodeConfig = yield* Services.NodeConfig;
        const contracts = yield* Services.MidgardContracts;
        const lucidService = yield* Services.Lucid;
        const limits = yield* readBatchLimits(lucidService);
        const results = [];
        for (const role of roles) {
          if (role === "operator") {
            yield* lucidService.switchToOperatorsMainWallet;
          } else if (role === "merge") {
            yield* lucidService.switchToOperatorsMergingWallet;
          } else {
            const settlementSeed = nodeConfig.L1_SETTLEMENT_SEED_PHRASE?.trim();
            if (!settlementSeed) {
              if (walletRole === "all") continue;
              return yield* Effect.fail(
                new Error(
                  "L1_SETTLEMENT_SEED_PHRASE is required for --wallet settlement",
                ),
              );
            }
            lucidService.api.selectWallet.fromSeed(settlementSeed);
          }
          const result = yield* stripOperatorWalletScriptRefsProgram({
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
          results.push({ wallet: role, ...result });
        }
        return roles.length === 1 ? results[0]! : { wallets: results };
      }).pipe(tapJson()),
    );

    runCliEffect(mainEffect);
  });

program
  .command("register-active-operator")
  .description(
    "Register operator bond and activate the current operator wallet in the active-operators set",
  )
  .action(async () => {
    const mainEffect = pipe(
      RegisterActiveOperator.program,
      provideOperatorTxServices,
      Effect.tap((result) =>
        Effect.logInfo(
          `register-active-operator completed: ${JSON.stringify(result)}`,
        ),
      ),
    );

    runCliEffect(mainEffect);
  });

/**
 * Runs an operator lifecycle verb: prints the JSON result on success, and on a
 * local refusal or funding shortfall prints the one-line reason and exits
 * non-zero without a fiber trace.
 */
export const runOperatorCommand = <A, E>(
  label: string,
  effect: Effect.Effect<
    A,
    E,
    | Services.NodeConfig
    | Services.MidgardContracts
    | Services.Lucid
    | IntentJournal
  >,
): void => {
  runCliEffect(
    pipe(
      effect,
      tapJson((result) => ({ command: label, ...(result as object) })),
      Effect.asVoid,
      Effect.catchAll((error) =>
        OperatorCommands.isOperatorCommandRefusal(error)
          ? Effect.sync(() => failCli(label, error))
          : Effect.fail(error),
      ),
      provideOperatorTxServices,
    ),
  );
};

program
  .command("register-operator")
  .description(
    "Lock the operator bond in a new registered-operators node for the operator wallet (refused locally if the key is already registered, active, or retired)",
  )
  .action(async () => {
    runOperatorCommand(
      "register-operator",
      OperatorCommands.registerOperatorCommand,
    );
  });

program
  .command("activate-operator")
  .description(
    "Move a registered operator into the active set once its activation time has passed; defaults to the operator wallet's own key",
  )
  .option(
    "--operator-key-hash <hex>",
    "Payment key hash of the registered operator to activate",
    OperatorCommands.parseOperatorKeyHashOption,
  )
  .action(async (options: { operatorKeyHash?: string }) => {
    runOperatorCommand(
      "activate-operator",
      OperatorCommands.activateOperatorCommand({
        operatorKeyHash: options.operatorKeyHash,
      }),
    );
  });

program
  .command("operator-status")
  .description(
    "Print the operator directory status (state, bond, strikes, scheduler shift, inactivity threshold, local watchdog) as JSON; defaults to the operator wallet's own key",
  )
  .option(
    "--operator-key-hash <hex>",
    "Payment key hash of the operator to inspect",
    OperatorCommands.parseOperatorKeyHashOption,
  )
  .action(async (options: { operatorKeyHash?: string }) => {
    runCliEffect(
      pipe(
        OperatorCommands.operatorStatusCommand({
          operatorKeyHash: options.operatorKeyHash,
        }),
        tapJson(),
        Effect.asVoid,
        provideOperatorTxServices,
      ),
    );
  });

program
  .command("retire-operator")
  .description(
    "Voluntarily retire the operator wallet: move its active node to the retired list with the full bond, advancing or rewinding the scheduler if it holds the shift",
  )
  .action(async () => {
    runOperatorCommand(
      "retire-operator",
      OperatorCommands.retireOperatorCommand,
    );
  });

program
  .command("recover-operator-bond")
  .description(
    "Burn the operator wallet's retired node and return the bond to the wallet; refused before the bond unlock time",
  )
  .action(async () => {
    runOperatorCommand(
      "recover-operator-bond",
      OperatorCommands.recoverOperatorBondCommand,
    );
  });

program
  .command("deregister-operator")
  .description(
    "Remove the operator wallet's registered node before activation and return the bond",
  )
  .action(async () => {
    runOperatorCommand(
      "deregister-operator",
      OperatorCommands.deregisterOperatorCommand,
    );
  });

program
  .command("strike-inactive-operator")
  .description(
    "Strike the scheduled operator for a missed shift and hand the shift to the next operator; refused before the inactivity threshold",
  )
  .action(async () => {
    runOperatorCommand(
      "strike-inactive-operator",
      OperatorCommands.strikeInactiveOperatorCommand,
    );
  });

program
  .command("force-retire-operator")
  .description(
    "Retire an operator that has reached the maximum inactivity strikes; the inactivity penalty is paid from its bond as the fee",
  )
  .requiredOption(
    "--operator-key-hash <hex>",
    "Payment key hash of the operator to force-retire",
    OperatorCommands.parseOperatorKeyHashOption,
  )
  .action(async (options: { operatorKeyHash: string }) => {
    runOperatorCommand(
      "force-retire-operator",
      OperatorCommands.forceRetireOperatorCommand({
        operatorKeyHash: options.operatorKeyHash,
      }),
    );
  });
