import { type Command, Option } from "commander";
import {
  collectStringOption,
  failCli,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";

import * as WalletsFundCommand from "./commands/wallets-fund.js";
import { l1KupmiosEnvironment } from "./environment.js";
/** Funding role wallets on L1 from a treasury wallet. */
export const registerWalletsFundCommand = (program: Command): void => {
  program
    .command("wallets:fund")
    .description(
      "Check L1 balances & pure-ADA collateral UTxOs for role wallets and fund deficits in one batched transaction from a treasury wallet (dry-run by default)",
    )
    .option(
      "--network <network>",
      "Cardano network: Mainnet, Preprod, Preview, Custom (default: NETWORK env or Preprod)",
    )
    .option(
      "--env-file <path>",
      "Optional .env file providing role seed env vars",
    )
    .option(
      "--treasury-seed-env <envVar>",
      "Env var holding the treasury wallet seed phrase",
      "L1_TREASURY_SEED_PHRASE",
    )
    .option(
      "--role <spec>",
      "Role target: <role>=<ENV_VAR|bech32>:<targetLovelace>[:collateral] (repeatable)",
      collectStringOption,
      [],
    )
    .addOption(
      new Option("--l1 <access>", "L1 provider: kupmios | blockfrost")
        .choices(["kupmios", "blockfrost"])
        .default("kupmios"),
    )
    .option("--kupo-url <url>", "Kupo URL", l1KupmiosEnvironment().kupoUrl)
    .option(
      "--ogmios-url <url>",
      "Ogmios URL",
      l1KupmiosEnvironment().ogmiosUrl,
    )
    .option("--blockfrost-url <url>", "Blockfrost URL")
    .option("--blockfrost-project-id <id>", "Blockfrost project ID")
    .option(
      "--collateral-lovelace <lovelace>",
      "Dedicated pure-ADA collateral UTxO size when :collateral is requested",
      WalletsFundCommand.DEFAULT_COLLATERAL_LOVELACE.toString(),
    )
    .option(
      "--execute",
      "Submit the funding transaction (dry-run without this flag)",
    )
    .option("--confirm-mainnet", "Required with --execute on Cardano Mainnet")
    .action(async (opts) => {
      try {
        const env = WalletsFundCommand.loadEnvWithOptionalFile(opts.envFile);
        const rawNetwork = (opts.network ?? env.NETWORK ?? "Preprod").trim();
        if (!["Mainnet", "Preprod", "Preview", "Custom"].includes(rawNetwork)) {
          throw new Error(`Unsupported --network: ${rawNetwork}`);
        }
        const network = rawNetwork as
          | "Mainnet"
          | "Preprod"
          | "Preview"
          | "Custom";
        const treasurySeedPhrase = env[opts.treasurySeedEnv]?.trim();
        if (!treasurySeedPhrase) {
          throw new Error(
            `Treasury seed env var ${opts.treasurySeedEnv} is unset or empty`,
          );
        }
        const targets = (opts.role as readonly string[]).map((spec) =>
          WalletsFundCommand.parseWalletRoleTargetSpec(spec, network, env),
        );
        const result = await WalletsFundCommand.runWalletsFund({
          network,
          treasurySeedPhrase,
          targets,
          l1Access: opts.l1,
          kupoUrl: opts.kupoUrl ?? env.L1_KUPO_URL,
          ogmiosUrl: opts.ogmiosUrl ?? env.L1_OGMIOS_URL,
          blockfrostUrl: opts.blockfrostUrl ?? env.L1_BLOCKFROST_URL,
          blockfrostProjectId:
            opts.blockfrostProjectId ?? env.L1_BLOCKFROST_PROJECT_ID,
          collateralLovelace: BigInt(opts.collateralLovelace),
          execute: opts.execute === true,
          confirmMainnet: opts.confirmMainnet === true,
        });
        writeJson(result);
      } catch (error) {
        failCli("wallets:fund", error);
      }
    });
};
