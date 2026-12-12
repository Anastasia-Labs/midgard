import { type Command } from "commander";
import { Effect, pipe } from "effect";

import {
  failCli,
  parseL1AddressOption,
  provideOperatorTxServices,
  runCliEffect,
  tapJson,
} from "./commands/cli-runtime.js";
import * as Services from "./services/index.js";
import { type IntentJournal } from "./services/intent-journal.js";
import * as FeeAccounts from "./transactions/fee-accounts/claim-l2-fees.js";
import * as OperatorCommands from "./transactions/operators/commands.js";
import * as RegisterActiveOperator from "./transactions/register-active-operator.js";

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

/** The operator lifecycle: registration, activation, retirement and slashing. */
export const registerOperatorCommands = (program: Command): void => {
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

  program
    .command("slash-duplicate-operator")
    .description(
      "Remove a duplicate registered node for an operator that is already registered, active, or retired; the slashing penalty is paid from its bond as the fee and the bounty goes to the enterprise address of this node's wallet key",
    )
    .requiredOption(
      "--operator-key-hash <hex>",
      "Payment key hash of the duplicated operator",
      OperatorCommands.parseOperatorKeyHashOption,
    )
    .action(async (options: { operatorKeyHash: string }) => {
      runOperatorCommand(
        "slash-duplicate-operator",
        OperatorCommands.slashDuplicateOperatorCommand({
          operatorKeyHash: options.operatorKeyHash,
        }),
      );
    });

  program
    .command("claim-l2-fees")
    .description(
      "Sweep 100% of this operator's accrued L2 transaction fees from the L1 reserve",
    )
    .option(
      "--payout-address <bech32>",
      "Optional recipient address for the claimed L2 fee ADA (defaults to operator change)",
    )
    .action(async (options: { payoutAddress?: string }) => {
      runOperatorCommand(
        "claim-l2-fees",
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          const payoutAddress =
            options.payoutAddress === undefined
              ? undefined
              : yield* Effect.try({
                  try: () =>
                    parseL1AddressOption(
                      options.payoutAddress,
                      "--payout-address",
                      nodeConfig.NETWORK,
                    ),
                  catch: (cause) =>
                    cause instanceof Error
                      ? cause
                      : new Error(`Invalid --payout-address: ${String(cause)}`),
                });
          return yield* FeeAccounts.claimOwnL2FeesProgram(
            payoutAddress === undefined ? {} : { payoutAddress },
          );
        }),
      );
    });

  program
    .command("close-fee-account")
    .description(
      "Burn this operator's zero-balance L2 fee account node and reclaim its min-ADA",
    )
    .action(async () => {
      runOperatorCommand(
        "close-fee-account",
        FeeAccounts.closeOwnEmptyFeeAccountProgram(),
      );
    });
};
