import { Command } from "commander";

import { failCli, writeJson } from "./commands/cli-runtime.js";
import * as DaBondCommand from "./commands/da-bond.js";
import * as DaBondFiles from "./commands/da-bond-files.js";

const daBondChainOptions = (command: Command): Command =>
  command.requiredOption(
    "--manifest <path>",
    "Verified finalized contract deployment manifest",
  );

/** The pooled DA committee bond: status, top-up and owner-quorum withdrawal. */
export const registerDaBondCommands = (program: Command): void => {
  const daBond = program
    .command("da-bond")
    .description(
      "Operate the pooled DA committee bond: status, top-up, and owner-quorum withdrawal",
    );

  daBondChainOptions(
    daBond
      .command("status")
      .description("Print the pool's state, backing and unlock_at"),
  ).action(async (options: DaBondCommand.DaBondChainOptions) => {
    try {
      writeJson(await DaBondCommand.runDaBondStatus(options));
    } catch (error) {
      failCli("da-bond status", error);
    }
  });

  daBondChainOptions(
    daBond
      .command("top-up")
      .description(
        "Add lovelace to the pool from a wallet (anyone may top up); signs and submits",
      ),
  )
    .requiredOption("--amount <lovelace>", "Lovelace to add to the pool")
    .requiredOption(
      "--wallet-seed-env <name>",
      "Environment variable holding the funding wallet's mnemonic or bech32 payment key",
    )
    .action(
      async (
        options: DaBondCommand.DaBondChainOptions & {
          amount: string;
          walletSeedEnv: string;
        },
      ) => {
        try {
          writeJson(await DaBondCommand.runDaBondTopUp(options));
        } catch (error) {
          failCli("da-bond top-up", error);
        }
      },
    );

  const daBondWithdraw = daBond
    .command("withdraw")
    .description(
      "Build an unsigned owner-quorum withdrawal step; owners witness it with da-bond witness, then da-bond assemble submits it",
    );

  for (const step of ["begin", "cancel", "complete"] as const) {
    const command = daBondChainOptions(
      daBondWithdraw
        .command(step)
        .description(
          step === "begin"
            ? "Build BeginWithdraw: Bonded -> Withdrawing, unlock_at = upper bound + withdraw delay"
            : step === "cancel"
              ? "Build CancelWithdraw: Withdrawing -> Bonded"
              : "Build CompleteWithdraw: at or after unlock_at, pay --amount to --to",
        ),
    )
      .requiredOption(
        "--fee-address <bech32>",
        "Key address whose UTxOs pay the fee and collateral; its key must also witness",
      )
      .requiredOption(
        "--signers <keyhash,...>",
        "The DA params owners who will sign; each becomes a required signer, so list exactly those",
      )
      .requiredOption(
        "--build-unsigned <file>",
        "Write the unsigned transaction to this new file; nothing is submitted",
      );
    if (step === "begin") {
      command.option(
        "--valid-for-ms <ms>",
        "Validity range length; unlock_at counts from its end (default and maximum: the max validity range)",
      );
    }
    if (step === "complete") {
      command
        .option("--amount <lovelace>", "Lovelace to withdraw (or pass --max)")
        .option(
          "--max",
          "Withdraw all available pool backing above the protocol floor",
        )
        .requiredOption(
          "--to <bech32>",
          "Address that receives the withdrawal",
        );
    }
    command.action(
      async (
        options: DaBondCommand.DaBondChainOptions &
          DaBondCommand.DaBondWithdrawBuildOptions,
      ) => {
        try {
          writeJson(await DaBondCommand.runDaBondWithdrawBuild(step, options));
        } catch (error) {
          failCli(`da-bond withdraw ${step}`, error);
        }
      },
    );
  }

  daBond
    .command("witness")
    .description(
      "Offline: witness an unsigned da-bond transaction with one owner's (or the fee payer's) key",
    )
    .argument(
      "<unsigned-file>",
      "File written by da-bond withdraw --build-unsigned",
    )
    .requiredOption(
      "--key-env <name>",
      "Environment variable holding a bech32 ed25519_sk/ed25519e_sk key or a mnemonic",
    )
    .option(
      "--out <file>",
      "Write the witness to this new file instead of stdout",
    )
    .action(
      async (
        unsignedFile: string,
        options: DaBondFiles.DaBondWitnessOptions,
      ) => {
        try {
          writeJson(
            await DaBondFiles.runDaBondWitnessCommand(unsignedFile, options),
          );
        } catch (error) {
          failCli("da-bond witness", error);
        }
      },
    );

  daBondChainOptions(
    daBond
      .command("assemble")
      .description(
        "Check the owner quorum, merge the witnesses and submit; refuses below update_threshold",
      )
      .argument(
        "<unsigned-file>",
        "File written by da-bond withdraw --build-unsigned",
      )
      .argument(
        "<witness-files...>",
        "Witness files written by da-bond witness",
      ),
  ).action(
    async (
      unsignedFile: string,
      witnessFiles: string[],
      options: DaBondCommand.DaBondChainOptions,
    ) => {
      try {
        writeJson(
          await DaBondCommand.runDaBondAssemble(
            options,
            unsignedFile,
            witnessFiles,
          ),
        );
      } catch (error) {
        failCli("da-bond assemble", error);
      }
    },
  );
};
