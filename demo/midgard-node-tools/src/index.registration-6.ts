import "./index.registration-5.js";

import {
  failCli,
  provideDatabaseServices,
  runCliEffect,
  tapJson,
  writeJson,
} from "mg-sequencer/commands/cli-runtime";

import * as E2EFinalizeSummaryCommand from "./commands/e2e-finalize-summary.js";
import type { StackRunInputs } from "./commands/e2e-finalize-summary.stack-inputs.js";
import * as StressCorpusCommand from "./commands/stress-corpus-generate.js";
import { program } from "./index.registration.js";

program
  .command("stress-corpus-generate")
  .description(
    "Pre-build and verify an offline NDJSON corpus of signed Midgard L2 stress transactions",
  )
  .requiredOption("--target-rate-tps <rate>", "Target offered TPS")
  .requiredOption("--duration-ms <ms>", "Measured run duration in milliseconds")
  .option("--warmup-count <count>", "Warmup rows to reserve", "0")
  .option("--cooldown-count <count>", "Cooldown rows to reserve", "0")
  .option("--wallet-count <count>", "Override generated chain count")
  .option("--safety-factor <factor>", "Sizing safety factor", "1.1")
  .option("--amount-lovelace <amount>", "Self-transfer amount", "1000000")
  .option("--min-fee-a <amount>", "Midgard MIN_FEE_A; defaults to env")
  .option("--min-fee-b <amount>", "Midgard MIN_FEE_B; defaults to env")
  .option(
    "--max-submit-tx-cbor-bytes <bytes>",
    "Midgard MAX_SUBMIT_TX_CBOR_BYTES; defaults to env",
  )
  .option(
    "--assumed-acceptance-latency-ms <ms>",
    "Acceptance-latency bound used for wallet-count safety checks",
    "1000",
  )
  .option("--wallets-dir <path>", "Prepared stress wallet directory")
  .option("--out-dir <path>", "Output directory for corpus artifacts")
  .option("--workers <count>", "Worker thread count")
  .option("--slices <count>", "Number of corpus slice ids", "1")
  .option(
    "--slice-wallet-counts <counts>",
    "Comma-separated wallet counts for ordered, dependency-isolated slices (must sum to --wallet-count)",
  )
  .option("--corpus-slice-id-prefix <id>", "Corpus slice id prefix", "default")
  .option(
    "--rebuild-sample-rate <rate>",
    "Fraction of chains to rebuild and byte-compare during verification",
    "0.001",
  )
  .option(
    "--funding-source <source>",
    "Funding source mode: existing or fanout",
    "existing",
  )
  .option("--network <network>", "Mainnet or Preprod; defaults to NETWORK env")
  .option("--yes", "Confirm generation")
  .action(async (options) => {
    try {
      const config =
        StressCorpusCommand.parseStressCorpusGenerateConfig(options);
      const result = await StressCorpusCommand.generateStressCorpus(config);
      writeJson(result);
    } catch (error) {
      failCli("stress-corpus-generate", error);
    }
  });

program
  .command("stress-corpus-verify")
  .description("Stream-verify a generated Midgard stress corpus and sidecars")
  .requiredOption("--corpus-path <path>", "Corpus NDJSON path")
  .option("--index-path <path>", "Corpus index path")
  .option("--manifest-path <path>", "Corpus manifest path")
  .option(
    "--result-out <path>",
    "Write a SHA-bindable standalone verification result artifact",
  )
  .option(
    "--rebuild-wallets-dir <path>",
    "Prepared stress wallet directory for rebuild-sample verification",
  )
  .option(
    "--rebuild-sample-rate <rate>",
    "Fraction of chains to rebuild and byte-compare when --rebuild-wallets-dir is set",
    "0.001",
  )
  .option("--amount-lovelace <amount>", "Self-transfer amount", "1000000")
  .option("--min-fee-a <amount>", "Midgard MIN_FEE_A; defaults to env")
  .option("--min-fee-b <amount>", "Midgard MIN_FEE_B; defaults to env")
  .option(
    "--max-submit-tx-cbor-bytes <bytes>",
    "Midgard MAX_SUBMIT_TX_CBOR_BYTES; defaults to env",
  )
  .option("--network <network>", "Mainnet or Preprod; defaults to NETWORK env")
  .action(async (options) => {
    try {
      const config = StressCorpusCommand.parseStressCorpusVerifyConfig(options);
      const result = await StressCorpusCommand.verifyStressCorpus(config);
      writeJson(result);
    } catch (error) {
      failCli("stress-corpus-verify", error);
    }
  });

program
  .command("e2e-finalize-summary")
  .description(
    "Re-derive an e2e-stack run's evidence from its records, node and database, and write summary.json plus summary.md",
  )
  .requiredOption(
    "--stack-config <path>",
    "Absolute path of the e2e-stack configuration whose run directory, node and database to read",
  )
  .option("--out-dir <path>", "Output directory for summary artifacts")
  .option(
    "--mode <mode>",
    "Run mode: attach, resume, fresh, or unknown; fresh also requires this run directory to have created the deployment",
  )
  .option(
    "--admin-api-key-env <name>",
    "Environment variable that contains the admin API key",
    "ADMIN_API_KEY",
  )
  .option("--node-log <path>", "Raw Midgard node log artifact to link")
  .option(
    "--stress-summary <path>",
    "Optional e2e-stress-l2-throughput summary.json artifact to include as a functional gate",
  )
  .action(async (_args, options) => {
    const opts = options.opts();
    const mode =
      opts.mode === "attach" ||
      opts.mode === "resume" ||
      opts.mode === "fresh" ||
      opts.mode === "unknown"
        ? opts.mode
        : "unknown";
    let stackRun: StackRunInputs;
    try {
      const { loadStackRunInputs } = await import(
        "./commands/e2e-finalize-summary.stack-inputs.js"
      );
      stackRun = await loadStackRunInputs(String(opts.stackConfig));
    } catch (error) {
      failCli("e2e-finalize-summary", error);
      return;
    }
    // Read the stack's own database, admin key and L1 provider, exactly as the
    // stack's host node commands do.
    Object.assign(process.env, stackRun.nodeEnvironment);
    if (stackRun.nodeTls !== undefined) {
      const { trustNodeTls } = await import("./full-stack/node-tls.js");
      trustNodeTls(stackRun.nodeTls.caFile, stackRun.nodeTls.servername);
    }
    const adminApiKey =
      typeof opts.adminApiKeyEnv === "string"
        ? process.env[opts.adminApiKeyEnv]
        : undefined;
    const mainEffect = provideDatabaseServices(
      E2EFinalizeSummaryCommand.finalizeE2ESummaryProgram({
        stackRun: {
          expectation: stackRun.expectation,
          payoutPolicyId: stackRun.payoutPolicyId,
          endpoint: stackRun.endpoint,
        },
        ...(typeof opts.outDir === "string" ? { outDir: opts.outDir } : {}),
        mode,
        ...(adminApiKey === undefined ? {} : { adminApiKey }),
        ...(typeof opts.nodeLog === "string"
          ? { nodeLogPath: opts.nodeLog }
          : {}),
        ...(typeof opts.stressSummary === "string"
          ? { stressSummaryPath: opts.stressSummary }
          : {}),
      }).pipe(tapJson()),
    );

    runCliEffect(mainEffect);
  });
