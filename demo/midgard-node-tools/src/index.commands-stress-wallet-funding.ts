import { randomUUID } from "node:crypto";
import { join } from "node:path";

import { defaultUserCliDeps, runDeposit } from "@al-ft/midgard-user-cli";
import { SqlClient } from "@effect/sql";
import { walletFromSeed } from "@lucid-evolution/lucid";
import { Command } from "commander";
import { Effect } from "effect";
import {
  assertUserCliWalletIsOperationallyIsolated,
  failCli,
  ToolLucidLive,
  ToolMidgardContractServices,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";
import {
  DEFAULT_WALLET_SEED_ENV,
  defaultMidgardNodeEndpoint,
  fetchNodeTxStatus,
  type ResolvedWalletSeedPhrase,
  resolveWalletSeedPhrase,
} from "mg-sequencer/commands/command-utils";
import * as SubmitL2Transfer from "mg-sequencer/commands/submit-l2-transfer";
import * as Services from "mg-sequencer/services/index";

import * as StressWalletsCommand from "./commands/stress-wallets/index.js";
import { l1KupmiosEnvironment } from "./environment.js";

/** Creating, funding and fanning out the persisted L2 stress wallets. */
export const registerStressWalletFundingCommands = (program: Command): void => {
  program
    .command("create-l2-wallet")
    .description(
      "Generate or read persisted L2 stress wallets and write seed env exports",
    )
    .option("--count <count>", "Number of L2 stress wallets to create", "1")
    .option("--start-index <index>", "First wallet index to create", "1")
    .option(
      "--out-dir <path>",
      "Directory that stores stress wallet JSON/env/args files",
      StressWalletsCommand.DEFAULT_STRESS_WALLET_DIR,
    )
    .option(
      "--env-prefix <prefix>",
      "Environment variable prefix for generated seed phrases",
      StressWalletsCommand.DEFAULT_STRESS_WALLET_ENV_PREFIX,
    )
    .option(
      "--network <network>",
      "Override network; defaults to NETWORK/Preprod",
    )
    .option("--reuse-existing", "Read existing wallet files instead of failing")
    .option(
      "--overwrite",
      "Replace existing wallet files with new seed phrases",
    )
    .action(async (options) => {
      try {
        const result = await StressWalletsCommand.createL2Wallets({
          count: StressWalletsCommand.parseStressWalletCount(
            options.count,
            "--count",
          ),
          startIndex: StressWalletsCommand.parseStressWalletCount(
            options.startIndex,
            "--start-index",
          ),
          outDir: options.outDir,
          envPrefix: options.envPrefix,
          network: StressWalletsCommand.parseStressWalletNetwork(
            options.network,
          ),
          reuseExisting: options.reuseExisting === true,
          overwrite: options.overwrite === true,
        });
        writeJson(result);
      } catch (error) {
        failCli("create-l2-wallet", error);
      }
    });

  program
    .command("stress-wallets:prepare")
    .description(
      "Fund, project, and verify persisted L2 stress wallets for parallel-fanout benchmarks",
    )
    .requiredOption("--count <count>", "Number of stress wallets to prepare")
    .requiredOption(
      "--lovelace-per-wallet <amount>",
      "Projected L2 lovelace funding required for each wallet",
    )
    .option(
      "--endpoint <url>",
      "Midgard node HTTP endpoint used for /utxos verification",
      defaultMidgardNodeEndpoint(),
    )
    .option("--start-index <index>", "First wallet index to prepare", "1")
    .option(
      "--out-dir <path>",
      "Directory that stores stress wallet JSON/env/args files",
      StressWalletsCommand.DEFAULT_STRESS_WALLET_DIR,
    )
    .option(
      "--env-prefix <prefix>",
      "Environment variable prefix for generated seed phrases",
      StressWalletsCommand.DEFAULT_STRESS_WALLET_ENV_PREFIX,
    )
    .option(
      "--network <network>",
      "Override network; defaults to NETWORK/Preprod",
    )
    .option(
      "--funding-wallet-seed-phrase-env <envVar>",
      "Environment variable holding the seed phrase of the dedicated L1 wallet that submits the deposits",
    )
    .option(
      "--funding-wallet-seed-phrase-file <path>",
      "Absolute path of a mode-0600 file holding that seed phrase instead",
    )
    .option(
      "--manifest <path>",
      "Deployment manifest the deposits target (env MIDGARD_DEPLOYMENT_MANIFEST)",
    )
    .option(
      "--kupo-url <url>",
      "Kupo the deposits read L1 through; it must match every address",
      l1KupmiosEnvironment().kupoUrl,
    )
    .option(
      "--ogmios-url <url>",
      "Ogmios the deposits read and submit through",
      l1KupmiosEnvironment().ogmiosUrl,
    )
    .option(
      "--projection-wait-ms <ms>",
      "Delay after submitted deposits before polling /utxos for their funding",
      StressWalletsCommand.DEFAULT_PROJECTION_WAIT_MS.toString(),
    )
    .option(
      "--verify-timeout-ms <ms>",
      "Maximum time to poll /utxos for confirmed L2 funding",
      StressWalletsCommand.DEFAULT_VERIFY_TIMEOUT_MS.toString(),
    )
    .option(
      "--poll-interval-ms <ms>",
      "Polling interval while verifying projected L2 funding",
      StressWalletsCommand.DEFAULT_VERIFY_POLL_INTERVAL_MS.toString(),
    )
    .option("--create-missing", "Create missing wallet files before funding")
    .option(
      "--force-fund-existing",
      "Submit a new deposit even when a wallet already has spendable L2 funding",
    )
    .action(
      async (options: {
        readonly count: string;
        readonly lovelacePerWallet: string;
        readonly endpoint: string;
        readonly startIndex: string;
        readonly outDir: string;
        readonly envPrefix: string;
        readonly network?: string;
        readonly fundingWalletSeedPhraseEnv?: string;
        readonly fundingWalletSeedPhraseFile?: string;
        readonly manifest?: string;
        readonly kupoUrl: string;
        readonly ogmiosUrl: string;
        readonly projectionWaitMs: string;
        readonly verifyTimeoutMs: string;
        readonly pollIntervalMs: string;
        readonly createMissing?: boolean;
        readonly forceFundExisting?: boolean;
      }) => {
        try {
          // Operator tooling: never fund stress wallets from a node wallet.
          if (
            (options.fundingWalletSeedPhraseEnv === undefined) ===
            (options.fundingWalletSeedPhraseFile === undefined)
          )
            throw new Error(
              "pass exactly one of --funding-wallet-seed-phrase-env or --funding-wallet-seed-phrase-file",
            );
          const fundingWalletSeedPhrase = resolveWalletSeedPhrase({
            walletSeedPhraseEnv: options.fundingWalletSeedPhraseEnv ?? "",
            walletSeedPhraseFile: options.fundingWalletSeedPhraseFile,
          });
          const operational = await Effect.runPromise(
            Services.NodeConfig.pipe(Effect.provide(Services.NodeConfig.layer)),
          );
          assertUserCliWalletIsOperationallyIsolated({
            commandName: "stress-wallets:prepare",
            walletAddress: walletFromSeed(fundingWalletSeedPhrase.seedPhrase, {
              network: operational.NETWORK,
            }).address,
            operatorMainAddress: walletFromSeed(
              operational.L1_OPERATOR_SEED_PHRASE,
              { network: operational.NETWORK },
            ).address,
            operatorMergeAddress: walletFromSeed(
              operational.L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX,
              { network: operational.NETWORK },
            ).address,
            referenceScriptsAddress: operational.L1_REFERENCE_SCRIPT_ADDRESS,
          });
          const result = await StressWalletsCommand.prepareStressWallets(
            {
              count: StressWalletsCommand.parseStressWalletCount(
                options.count,
                "--count",
              ),
              lovelacePerWallet: StressWalletsCommand.parseStressWalletLovelace(
                options.lovelacePerWallet,
                "--lovelace-per-wallet",
              ),
              nodeEndpoint: options.endpoint,
              startIndex: StressWalletsCommand.parseStressWalletCount(
                options.startIndex,
                "--start-index",
              ),
              outDir: options.outDir,
              envPrefix: options.envPrefix,
              network: StressWalletsCommand.parseStressWalletNetwork(
                options.network,
              ),
              createMissing: options.createMissing === true,
              forceFundExisting: options.forceFundExisting === true,
              projectionWaitMs:
                StressWalletsCommand.parseStressWalletNonNegativeMs(
                  options.projectionWaitMs,
                  "--projection-wait-ms",
                ),
              verifyTimeoutMs:
                StressWalletsCommand.parseStressWalletNonNegativeMs(
                  options.verifyTimeoutMs,
                  "--verify-timeout-ms",
                ),
              pollIntervalMs:
                StressWalletsCommand.parseStressWalletNonNegativeMs(
                  options.pollIntervalMs,
                  "--poll-interval-ms",
                ),
            },
            {
              // One deposit at a time, each awaited to confirmation (prepare
              // loops in order): the funding wallet never runs two at once.
              submitDeposit: async ({ wallet, lovelace }) => {
                const outcome = await runDeposit(
                  {
                    submissionId: `stress-wallet-${randomUUID()}`,
                    manifest: options.manifest,
                    l1: "kupmios",
                    kupoUrl: options.kupoUrl,
                    ogmiosUrl: options.ogmiosUrl,
                    recordDir: join(options.outDir, "deposit-records"),
                    walletSeedPhraseEnv: options.fundingWalletSeedPhraseEnv,
                    walletSeedPhraseFile: options.fundingWalletSeedPhraseFile,
                    l2Address: wallet.l2Address,
                    lovelace: lovelace.toString(10),
                    asset: [],
                  },
                  { ...defaultUserCliDeps(), stdout: () => {} },
                );
                return {
                  txHash: outcome.admissionTxHash,
                  depositEventId: outcome.eventId,
                };
              },
            },
          );
          writeJson(result);
        } catch (error) {
          failCli("stress-wallets:prepare", error);
        }
      },
    );

  program
    .command("stress-wallets:fanout")
    .description(
      "Fund persisted L2 stress wallets from one already-funded L2 treasury wallet through a bounded L2 fan-out tree",
    )
    .requiredOption("--count <count>", "Number of stress wallets to fund")
    .requiredOption(
      "--lovelace-per-wallet <amount>",
      "Minimum verified lovelace per final stress wallet",
    )
    .option(
      "--treasury-wallet-seed-phrase-env <envVar>",
      "Environment variable containing the already-funded L2 treasury seed phrase",
      DEFAULT_WALLET_SEED_ENV,
    )
    .option(
      "--endpoint <url>",
      "Midgard node endpoint used for /submit, /tx-status, and /utxos",
      defaultMidgardNodeEndpoint(),
    )
    .option("--start-index <index>", "First wallet index to use", "1")
    .option("--out-dir <path>", "Stress wallet directory", ".stress-wallets")
    .option(
      "--env-prefix <prefix>",
      "Environment variable prefix for generated stress wallet records",
      "STRESS_WALLET_SEED_PHRASE",
    )
    .option("--network <network>", "Wallet network; defaults to NETWORK env")
    .option("--create-missing", "Create missing wallet records before fanout")
    .option("--branch-factor <count>", "Fan-out tree branching factor", "16")
    .option(
      "--max-in-flight <count>",
      "Maximum parent wallets funding children concurrently per level",
      "32",
    )
    .option(
      "--fee-headroom-lovelace <amount>",
      "Per-transfer lovelace headroom reserved inside subtree budgets",
      "500000",
    )
    .option(
      "--acceptance-timeout-ms <ms>",
      "Per-transfer timeout waiting for accepted-or-later tx status",
      "300000",
    )
    .option(
      "--poll-initial-interval-ms <ms>",
      "Initial adaptive /tx-status poll interval",
      "250",
    )
    .option(
      "--poll-max-interval-ms <ms>",
      "Maximum adaptive /tx-status poll interval",
      "5000",
    )
    .action(
      async (options: {
        readonly count: string;
        readonly lovelacePerWallet: string;
        readonly treasuryWalletSeedPhraseEnv: string;
        readonly endpoint: string;
        readonly startIndex: string;
        readonly outDir: string;
        readonly envPrefix: string;
        readonly network?: string;
        readonly createMissing?: boolean;
        readonly branchFactor: string;
        readonly maxInFlight: string;
        readonly feeHeadroomLovelace: string;
        readonly acceptanceTimeoutMs: string;
        readonly pollInitialIntervalMs: string;
        readonly pollMaxIntervalMs: string;
      }) => {
        let treasurySeedPhrase: ResolvedWalletSeedPhrase;
        try {
          treasurySeedPhrase = resolveWalletSeedPhrase({
            walletSeedPhraseEnv: options.treasuryWalletSeedPhraseEnv,
          });
        } catch (error) {
          failCli("stress-wallets:fanout", error);
          return;
        }

        try {
          const result = await Effect.runPromise(
            StressWalletsCommand.runWithSharedFanoutContext<
              Awaited<
                ReturnType<typeof StressWalletsCommand.fanoutStressWallets>
              >,
              | Services.Lucid
              | SqlClient.SqlClient
              | Services.BatchSql
              | Services.WriteBehind
              | Services.NodeConfig
              | Services.ContractDeploymentIdentity
            >((runShared) =>
              StressWalletsCommand.fanoutStressWallets(
                {
                  count: StressWalletsCommand.parseStressWalletCount(
                    options.count,
                    "--count",
                  ),
                  lovelacePerWallet:
                    StressWalletsCommand.parseStressWalletLovelace(
                      options.lovelacePerWallet,
                      "--lovelace-per-wallet",
                    ),
                  treasurySeedPhrase: treasurySeedPhrase.seedPhrase,
                  nodeEndpoint: options.endpoint,
                  startIndex: StressWalletsCommand.parseStressWalletCount(
                    options.startIndex,
                    "--start-index",
                  ),
                  outDir: options.outDir,
                  envPrefix: options.envPrefix,
                  network: StressWalletsCommand.parseStressWalletNetwork(
                    options.network,
                  ),
                  createMissing: options.createMissing === true,
                  branchFactor: StressWalletsCommand.parseStressWalletCount(
                    options.branchFactor,
                    "--branch-factor",
                  ),
                  maxInFlight: StressWalletsCommand.parseStressWalletCount(
                    options.maxInFlight,
                    "--max-in-flight",
                  ),
                  feeHeadroomLovelace:
                    StressWalletsCommand.parseStressWalletNonNegativeLovelace(
                      options.feeHeadroomLovelace,
                      "--fee-headroom-lovelace",
                    ),
                  acceptanceTimeoutMs:
                    StressWalletsCommand.parseStressWalletNonNegativeMs(
                      options.acceptanceTimeoutMs,
                      "--acceptance-timeout-ms",
                    ),
                  pollInitialIntervalMs:
                    StressWalletsCommand.parseStressWalletCount(
                      options.pollInitialIntervalMs,
                      "--poll-initial-interval-ms",
                    ),
                  pollMaxIntervalMs:
                    StressWalletsCommand.parseStressWalletCount(
                      options.pollMaxIntervalMs,
                      "--poll-max-interval-ms",
                    ),
                },
                {
                  submitTransfer: async ({ source, destination, lovelace }) => {
                    const sourceSeedPhrase =
                      source.kind === "treasury"
                        ? source.seedPhrase
                        : source.wallet.seedPhrase;
                    const sourceLabel =
                      source.kind === "treasury"
                        ? treasurySeedPhrase.resolvedFrom
                        : source.wallet.envName;
                    const transferConfig =
                      SubmitL2Transfer.parseSubmitL2TransferConfig({
                        l2Address: destination.l2Address,
                        lovelace: lovelace.toString(10),
                        assetSpecs: [],
                        nodeEndpoint: options.endpoint,
                      });
                    return runShared(
                      Effect.gen(function* () {
                        const lucidService = yield* Services.Lucid;
                        const submitted =
                          yield* SubmitL2Transfer.submitL2TransferProgram({
                            config: transferConfig,
                            apiSubmitRetryPolicy:
                              SubmitL2Transfer.FANOUT_NATIVE_TRANSFER_SUBMIT_RETRY_POLICY,
                            resolvedWalletSeedPhrase: {
                              seedPhrase: sourceSeedPhrase,
                              resolvedFrom: sourceLabel,
                            },
                            assertWalletAddress: (walletAddress) =>
                              assertUserCliWalletIsOperationallyIsolated({
                                commandName: "stress-wallets:fanout",
                                walletAddress,
                                operatorMainAddress:
                                  lucidService.operatorMainAddress,
                                operatorMergeAddress:
                                  lucidService.operatorMergeAddress,
                                referenceScriptsAddress:
                                  lucidService.referenceScriptsWalletAddress,
                              }),
                          });
                        return {
                          txHash: submitted.txId,
                          status: submitted.status,
                        };
                      }),
                    );
                  },
                  fetchTxStatus: fetchNodeTxStatus,
                },
              ),
            ).pipe(
              Effect.provide(Services.WriteBehindLive),
              Effect.provide(ToolLucidLive),
              Effect.provide(Services.Database.layer),
              Effect.provide(Services.NodeConfig.layer),
              Effect.provide(ToolMidgardContractServices),
            ),
          );
          writeJson(result);
        } catch (error) {
          failCli("stress-wallets:fanout", error);
        }
      },
    );
};
