import "./index.registration-7.js";

import { Option } from "commander";
import {
  collectStringOption,
  failCli,
  parseE2EEnvInheritanceOption,
  parsePositiveIntegerOption,
  parseStringListOption,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";
import { parseEnvOverrides } from "mg-sequencer/e2e/env";

import * as E2EServiceCommand from "./commands/e2e-service.js";
import * as WalletsFundCommand from "./commands/wallets-fund.js";
import { l1KupmiosEnvironment } from "./environment.js";
import { program } from "./index.registration.js";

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

const optInt = (value: unknown, flag: string): number | undefined =>
  typeof value === "string"
    ? parsePositiveIntegerOption(value, flag)
    : undefined;

const celestiaDevnet = program
  .command("celestia-devnet")
  .description(
    "Start, inspect, or stop a local Celestia DA instance (mock or local celestia-appd + celestia bridge)",
  );

celestiaDevnet
  .command("up")
  .description("Start or idempotently continue a local Celestia DA instance")
  .requiredOption(
    "--home <dir>",
    "Directory holding Celestia state, logs, bridge-token (0600), and celestia.json",
  )
  .addOption(
    new Option(
      "--mode <mode>",
      "Backend mode: mock (persistent midgard-celestia-mock) or local-node (celestia-appd + celestia bridge)",
    )
      .choices(["mock", "local-node"])
      .default("mock"),
  )
  .option(
    "--bridge-port <port>",
    "Bridge / mock JSON-RPC port on 127.0.0.1 (default: 26758)",
  )
  .option(
    "--rpc-port <port>",
    "Validator Tendermint RPC port (local-node only, default: 26757)",
  )
  .option(
    "--grpc-port <port>",
    "Validator gRPC port (local-node only, default: 9190)",
  )
  .option(
    "--chain-id <id>",
    "Chain ID (local-node only, default: midgard-devnet)",
  )
  .option(
    "--bin-dir <dir>",
    "Directory holding celestia-appd and celestia binaries (local-node only)",
  )
  .option("--max-blob-bytes <bytes>", "Maximum blob bytes (mock only)")
  .option("--ready-timeout-ms <ms>", "Readiness timeout in milliseconds")
  .action(async (opts) => {
    try {
      const { ensureLocalCelestia } = await import(
        "./devnet-stack/celestia.js"
      );
      const bridge = optInt(opts.bridgePort, "--bridge-port");
      const readyTimeoutMs = optInt(opts.readyTimeoutMs, "--ready-timeout-ms");
      if (opts.mode === "mock") {
        for (const [flag, value] of [
          ["--rpc-port", opts.rpcPort],
          ["--grpc-port", opts.grpcPort],
          ["--chain-id", opts.chainId],
          ["--bin-dir", opts.binDir],
        ] as const) {
          if (value !== undefined) {
            throw new Error(`${flag} is only valid with --mode local-node`);
          }
        }
        writeJson(
          await ensureLocalCelestia({
            home: opts.home,
            mode: "mock",
            ports: { bridge },
            maxBlobBytes: optInt(opts.maxBlobBytes, "--max-blob-bytes"),
            readyTimeoutMs,
          }),
        );
      } else {
        if (opts.maxBlobBytes !== undefined) {
          throw new Error("--max-blob-bytes is only valid with --mode mock");
        }
        writeJson(
          await ensureLocalCelestia({
            home: opts.home,
            mode: "local-node",
            ports: {
              bridge,
              rpc: optInt(opts.rpcPort, "--rpc-port"),
              grpc: optInt(opts.grpcPort, "--grpc-port"),
            },
            chainId: opts.chainId,
            binDir: opts.binDir,
            readyTimeoutMs,
          }),
        );
      }
    } catch (error) {
      failCli("celestia-devnet up", error);
    }
  });

celestiaDevnet
  .command("status")
  .description(
    "Report liveness and header.NetworkHead readiness for a local Celestia home",
  )
  .requiredOption("--home <dir>", "Celestia devnet home directory")
  .action(async (opts) => {
    try {
      const { localCelestiaStatus } = await import(
        "./devnet-stack/celestia.js"
      );
      writeJson(await localCelestiaStatus(opts.home));
    } catch (error) {
      failCli("celestia-devnet status", error);
    }
  });

celestiaDevnet
  .command("down")
  .description(
    "Stop owned local Celestia processes under --home (preserves chain data unless --reset)",
  )
  .requiredOption("--home <dir>", "Celestia devnet home directory")
  .option("--reset", "Also remove --home after stopping processes", false)
  .action(async (opts) => {
    try {
      const { stopLocalCelestia } = await import("./devnet-stack/celestia.js");
      const reset = opts.reset === true;
      writeJson({
        stopped: await stopLocalCelestia(opts.home, { reset }),
        reset,
      });
    } catch (error) {
      failCli("celestia-devnet down", error);
    }
  });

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
  .option("--ogmios-url <url>", "Ogmios URL", l1KupmiosEnvironment().ogmiosUrl)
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

program.parse(process.argv);
