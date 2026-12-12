import { type Command } from "commander";
import { Effect } from "effect";

import {
  collectStringOption,
  failCli,
  parseL1AddressOption,
  provideDatabaseTxServices,
  provideOperatorTxServices,
  runCliEffect,
  tapJson,
} from "./commands/cli-runtime.js";
import { inspectDeploymentProgram } from "./commands/inspect.js";
import { selectToolL1Access } from "./commands/l1-command-access.js";
import { teardownDeploymentProgram } from "./commands/teardown.js";
import * as Services from "./services/index.js";

const parseWalletSeedSpecs = (
  specs: readonly string[],
): readonly Readonly<{ role: string; envName: string }>[] =>
  specs.map((raw) => {
    const eq = raw.indexOf("=");
    if (eq <= 0 || eq === raw.length - 1) {
      throw new Error(
        `--wallet-seed-env must have format <role>=<ENV_VAR>, got ${JSON.stringify(raw)}`,
      );
    }
    return {
      role: raw.slice(0, eq).trim(),
      envName: raw.slice(eq + 1).trim(),
    };
  });

/** Inspecting a deployment and tearing it down to reclaim its ADA. */
export const registerTeardownCommands = (program: Command): void => {
  program
    .command("inspect")
    .description(
      "Read-only full deployment overview: state queue, operators, L2 fee accounts, reserve, DA bond pool, reference scripts, vestigial proof artifacts, role wallets, and itemized reclaimable vs permanently-locked ADA",
    )
    .option("--manifest <path>", "Finalized deployment manifest JSON")
    .option(
      "--prover-seed-env <envVar>",
      "Optional env var holding prover wallet seed (also inspects its proof-materials address)",
    )
    .option(
      "--prover-address <bech32>",
      "Optional prover funding address (alternative to --prover-seed-env for read-only inspection)",
    )
    .option(
      "--wallet-seed-env <role=ENV_VAR>",
      "Additional role wallet seed env var to inspect (repeatable, e.g. daSubmitter=DA_SUBMITTER_SEED)",
      collectStringOption,
      [],
    )
    .action(async (_args, options) => {
      const opts = options.opts() as {
        readonly manifest?: string;
        readonly proverSeedEnv?: string;
        readonly proverAddress?: string;
        readonly walletSeedEnv: readonly string[];
      };
      let extraWalletSeedEnvs: readonly Readonly<{
        role: string;
        envName: string;
      }>[];
      try {
        extraWalletSeedEnvs = parseWalletSeedSpecs(opts.walletSeedEnv);
      } catch (error) {
        failCli("inspect", error);
        return;
      }
      const inspectEffect = inspectDeploymentProgram({
        ...(opts.manifest === undefined ? {} : { manifestPath: opts.manifest }),
        ...(opts.proverSeedEnv === undefined
          ? {}
          : { proverSeedEnv: opts.proverSeedEnv }),
        ...(opts.proverAddress === undefined
          ? {}
          : { proverAddress: opts.proverAddress }),
        extraWalletSeedEnvs,
      }).pipe(tapJson());
      let useNodeDb = false;
      try {
        useNodeDb = selectToolL1Access(process.env) === "node";
      } catch {
        useNodeDb = false;
      }
      const mainEffect = useNodeDb
        ? provideDatabaseTxServices(inspectEffect)
        : provideOperatorTxServices(inspectEffect);
      runCliEffect(mainEffect);
    });

  program
    .command("teardown")
    .description(
      "Idempotent, resumable deployment teardown & FULL ADA reclamation (proof materials, field certificates, operator bonds, L2 fee accounts, DA bond pool guidance, reference scripts, script-ref strip, and role wallet consolidation). Dry-run by default.",
    )
    .requiredOption(
      "--treasury-address <bech32>",
      "Destination L1 treasury address receiving reclaimed ADA",
    )
    .option(
      "--manifest <path>",
      "Finalized deployment manifest JSON (used for reference-script auth policy & native script burn)",
    )
    .option(
      "--prover-seed-env <envVar>",
      "Optional env var holding prover wallet seed (sweeps proof-materials address and owned field certificates)",
    )
    .option(
      "--wallet-seed-env <role=ENV_VAR>",
      "Additional role wallet seed env var to inspect and consolidate (repeatable)",
      collectStringOption,
      [],
    )
    .option(
      "--execute",
      "Execute ready reclamation phases on-chain (without this flag, prints dry-run inventory & plan only)",
    )
    .option(
      "--confirm-hub-oracle <policyId>",
      "Required with --execute; must match the deployment's hub-oracle policy ID",
    )
    .option("--confirm-mainnet", "Required with --execute on Cardano Mainnet")
    .option(
      "--force",
      "Allow sweeping reference scripts even while queued blocks or active operators remain",
    )
    .option(
      "--skip-wallet-consolidation",
      "Skip final free-ADA consolidation from role wallets to --treasury-address",
    )
    .action(async (_args, options) => {
      const opts = options.opts() as {
        readonly treasuryAddress: string;
        readonly manifest?: string;
        readonly proverSeedEnv?: string;
        readonly walletSeedEnv: readonly string[];
        readonly execute?: boolean;
        readonly confirmHubOracle?: string;
        readonly confirmMainnet?: boolean;
        readonly force?: boolean;
        readonly skipWalletConsolidation?: boolean;
      };
      let extraWalletSeedEnvs: readonly Readonly<{
        role: string;
        envName: string;
      }>[];
      try {
        extraWalletSeedEnvs = parseWalletSeedSpecs(opts.walletSeedEnv);
      } catch (error) {
        failCli("teardown", error);
        return;
      }
      const mainEffect = provideOperatorTxServices(
        Effect.gen(function* () {
          const nodeConfig = yield* Services.NodeConfig;
          const treasuryAddress = yield* Effect.try({
            try: () =>
              parseL1AddressOption(
                opts.treasuryAddress,
                "--treasury-address",
                nodeConfig.NETWORK,
              ),
            catch: (cause) =>
              cause instanceof Error
                ? cause
                : new Error(`Invalid --treasury-address: ${String(cause)}`),
          });
          return yield* teardownDeploymentProgram({
            treasuryAddress,
            ...(opts.manifest === undefined
              ? {}
              : { manifestPath: opts.manifest }),
            ...(opts.proverSeedEnv === undefined
              ? {}
              : { proverSeedEnv: opts.proverSeedEnv }),
            extraWalletSeedEnvs,
            execute: opts.execute === true,
            ...(opts.confirmHubOracle === undefined
              ? {}
              : { confirmHubOracle: opts.confirmHubOracle }),
            confirmMainnet: opts.confirmMainnet === true,
            force: opts.force === true,
            skipWalletConsolidation: opts.skipWalletConsolidation === true,
          });
        }).pipe(tapJson()),
      );
      runCliEffect(mainEffect);
    });
};
