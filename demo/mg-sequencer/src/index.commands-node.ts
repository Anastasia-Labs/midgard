import { readFile } from "node:fs/promises";

import { decodeDaEntryList } from "@al-ft/midgard-core/da-blob";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { normalizeHex } from "@al-ft/midgard-core/hex";
import { awaitLedgerEd25519SignatureReady } from "@al-ft/midgard-validation/ledger-ed25519-ready";
import { Command } from "commander";
import { Effect, pipe } from "effect";

import * as AddressFromSeed from "./commands/address-from-seed.js";
import {
  failCli,
  provideDatabaseServices,
  provideDatabaseTxServices,
  provideOperatorTxServices,
  runCliEffect,
  tapJson,
  writeJson,
} from "./commands/cli-runtime.js";
import { parseAddressArgument } from "./commands/command-utils.js";
import * as L1ProviderPreflightCommand from "./commands/l1-provider-preflight.js";
import * as L1UtxosCommand from "./commands/l1-utxos.js";
import { runListen } from "./commands/listen.cli-runtime.js";
import {
  isPublicDeploymentProfile,
  readMountedHttpFile,
} from "./commands/listen-public-http.js";
import { runMpfAudit } from "./commands/mpf-audit.js";
import { mpfReplayProgram } from "./commands/mpf-replay.make-seeded-adversarial-mpf-corpus-block.js";
import * as StateReconciliation from "./commands/state-reconciliation.js";
import * as UtxosCommand from "./commands/utxos.js";
import * as Services from "./services/index.js";
import { openNodeLedgerAccessFromConfig } from "./services/l1-node-ledger-access.js";
import { commitExplicitBlockHeaderProgram } from "./workers/commit-block-header.commit-explicit-block-header-program.js";

const parseMerkleRootOption = (value: unknown, label: string): string => {
  if (typeof value !== "string") {
    throw new Error(`${label} must be 32 bytes of hex`);
  }
  try {
    return normalizeHex(value, { byteLength: 32, trim: false });
  } catch {
    throw new Error(`${label} must be 32 bytes of hex`);
  }
};

const parseOptionalEndTimeMs = (value: unknown): number | undefined => {
  if (value === undefined) {
    return undefined;
  }
  if (typeof value !== "string" || !/^\d+$/.test(value)) {
    throw new Error("--end-time-ms must be a non-negative integer");
  }
  const parsed = Number(value);
  if (!Number.isSafeInteger(parsed)) {
    throw new Error("--end-time-ms must be a safe non-negative integer");
  }
  return parsed;
};

/** Running the node and reading its L1 view and local state. */
export const registerNodeCommands = (program: Command): void => {
  program
    .command("listen")
    .option(
      "-m, --with-monitoring",
      "Flag for enabling interactions with monitoring services",
    )
    .action(async (_args, options) => {
      console.log("🌳 Midgard");

      const { withMonitoring } = options.opts();
      const mainEffect = runListen(withMonitoring);

      runCliEffect(mainEffect);
    });

  program
    .command("l1-utxos")
    .description(
      "Fetch and print Cardano L1 UTxOs for an address through the --l1 access (the local node's ledger by default)",
    )
    .requiredOption("--address <address>", "Cardano payment address to query")
    .option("--network <network>", "Override network; defaults to NETWORK")
    .action(async (_args, options) => {
      let address: string;
      let network: ReturnType<typeof L1UtxosCommand.resolveL1UtxosNetwork>;
      try {
        address = parseAddressArgument(options.opts().address);
        network = L1UtxosCommand.resolveL1UtxosNetwork({
          network: options.opts().network,
        });
      } catch (error) {
        failCli("l1-utxos", error);
        return;
      }

      try {
        writeJson(await L1UtxosCommand.fetchAddressUtxos({ address, network }));
      } catch (error) {
        failCli("l1-utxos", error);
      }
    });

  program
    .command("l1-provider-preflight")
    .description(
      "Check the local node's transport and ledger tip, and fail before state-changing work when it is not healthy",
    )
    .option("--json", "Print machine-readable JSON", true)
    .action(async () => {
      const mainEffect = Effect.gen(function* () {
        const nodeConfig = yield* Services.NodeConfig;
        // A tool: the local node's ledger, never the node's follower store.
        const report = yield* Effect.acquireUseRelease(
          Effect.tryPromise(() => openNodeLedgerAccessFromConfig(nodeConfig)),
          (access) =>
            Effect.tryPromise(() =>
              L1ProviderPreflightCommand.runL1ProviderPreflight({
                config: {
                  network: nodeConfig.NETWORK,
                  endpoint: access.endpoint,
                  timeoutMs: nodeConfig.L1_PROVIDER_PREFLIGHT_TIMEOUT_MS,
                  transportReadiness: access.transportReadiness,
                  readSubmitSlotSnapshot: access.submitSlotSnapshot,
                },
              }),
            ),
          (access) => Effect.promise(access.close),
        );
        yield* Effect.sync(() => {
          writeJson(report);
        });
        if (!report.ok) {
          return yield* Effect.fail(
            new Error("The local node failed the L1 preflight"),
          );
        }
        return report;
      }).pipe(Effect.provide(Services.NodeConfig.layer));

      runCliEffect(mainEffect);
    });

  program
    .command("address-from-seed")
    .description(
      "Derive the Cardano address for a seed phrase on an explicit network",
    )
    .requiredOption(
      isPublicDeploymentProfile(SELECTED_DEPLOYMENT_PROFILE.name)
        ? "--seed-phrase-file <path>"
        : "--seed-phrase <seedPhrase>",
      isPublicDeploymentProfile(SELECTED_DEPLOYMENT_PROFILE.name)
        ? "Private mounted BIP-39 file used to derive the payment address"
        : "Quoted BIP-39 seed phrase for an explicit testing profile",
    )
    .option("--network <network>", "Override network; defaults to NETWORK")
    .action(async (_args, options) => {
      try {
        const network = AddressFromSeed.resolveNetwork({
          network: options.opts().network,
        });
        const address = AddressFromSeed.deriveAddressFromSeedPhrase(
          isPublicDeploymentProfile(SELECTED_DEPLOYMENT_PROFILE.name)
            ? readMountedHttpFile(options.opts().seedPhraseFile, true).toString(
                "utf8",
              )
            : options.opts().seedPhrase,
          network,
        );
        process.stdout.write(`${address}\n`);
      } catch (error) {
        failCli("address-from-seed", error);
      }
    });

  program
    .command("utxos")
    .description(
      "Print the current Midgard ledger UTxOs and summed asset totals for an address",
    )
    .requiredOption(
      "--address <address>",
      "Cardano payment address to query in the local Midgard ledger view",
    )
    .action(async (_args, options) => {
      let address: string;
      try {
        address = parseAddressArgument(options.opts().address);
      } catch (error) {
        failCli("utxos", error);
        return;
      }

      const mainEffect = provideDatabaseServices(
        // A pending withdrawal hides its output once its signature checks out.
        awaitLedgerEd25519SignatureReady.pipe(
          Effect.zipRight(UtxosCommand.utxosProgram(address)),
          Effect.flatMap((result) =>
            Effect.sync(() => {
              writeJson(result);
            }),
          ),
        ),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("commit-explicit-block-header")
    .description(
      "Commit a state_queue block header with caller-supplied roots using the live operator path; the block must carry at least one event",
    )
    .requiredOption(
      "--da-entries <file>",
      "Canonical CBOR list of DA entries for the supplied roots",
    )
    .requiredOption("--utxos-root <hex>", "Committed UTxO MPF root")
    .requiredOption(
      "--transactions-root <hex>",
      "Committed Midgard-native transaction MPF root",
    )
    .requiredOption("--deposits-root <hex>", "Committed deposits MPF root")
    .requiredOption(
      "--withdrawals-root <hex>",
      "Committed withdrawals MPF root",
    )
    .option(
      "--l2-transaction-count <n>",
      "L2 transaction count to commit in the header (must be > 0 for a non-empty transactions root)",
    )
    .option(
      "--deposit-count <n>",
      "Deposit count to commit in the header (must be > 0 for a non-empty deposits root)",
    )
    .option(
      "--withdrawal-count <n>",
      "Withdrawal count to commit in the header (must be > 0 for a non-empty withdrawals root)",
    )
    .option(
      "--transition-trace-root <hex>",
      "Committed transition-trace MPF root (required non-empty when total event count > 0)",
    )
    .option(
      "--event-to-step-root <hex>",
      "Committed event-to-step MPF root (required non-empty when total event count > 0)",
    )
    .option(
      "--end-time-ms <ms>",
      "Optional candidate block end time in POSIX milliseconds",
    )
    .requiredOption(
      "--unsafe-commit-caller-supplied-roots",
      "Acknowledge that this submits caller-supplied roots and is only for explicit fault-proof drills",
    )
    .option(
      "--no-await-confirmation",
      "Submit without waiting for confirmation",
    )
    .action(async (opts) => {
      const params = {
        daEntries: decodeDaEntryList(await readFile(opts.daEntries)),
        utxosRoot: parseMerkleRootOption(opts.utxosRoot, "--utxos-root"),
        transactionsRoot: parseMerkleRootOption(
          opts.transactionsRoot,
          "--transactions-root",
        ),
        depositsRoot: parseMerkleRootOption(
          opts.depositsRoot,
          "--deposits-root",
        ),
        withdrawalsRoot: parseMerkleRootOption(
          opts.withdrawalsRoot,
          "--withdrawals-root",
        ),
        l2TransactionCount:
          opts.l2TransactionCount === undefined
            ? undefined
            : BigInt(opts.l2TransactionCount),
        depositCount:
          opts.depositCount === undefined
            ? undefined
            : BigInt(opts.depositCount),
        withdrawalCount:
          opts.withdrawalCount === undefined
            ? undefined
            : BigInt(opts.withdrawalCount),
        transitionTraceRoot:
          opts.transitionTraceRoot === undefined
            ? undefined
            : parseMerkleRootOption(
                opts.transitionTraceRoot,
                "--transition-trace-root",
              ),
        eventToStepRoot:
          opts.eventToStepRoot === undefined
            ? undefined
            : parseMerkleRootOption(
                opts.eventToStepRoot,
                "--event-to-step-root",
              ),
        endTimeMs: parseOptionalEndTimeMs(opts.endTimeMs),
        awaitConfirmation: opts.awaitConfirmation !== false,
      };
      const mainEffect = provideDatabaseTxServices(
        commitExplicitBlockHeaderProgram(params).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("mpf-audit")
    .description(
      "Recompute the ledger MPF root at the confirmed and committed-tip points and halt commits when the persisted root does not match",
    )
    .option(
      "--acknowledge-clean",
      "clear a sticky divergence only after this invocation completes a clean audit",
      false,
    )
    .action(async (opts: { acknowledgeClean: boolean }) => {
      const mainEffect = pipe(
        runMpfAudit({ acknowledgeClean: opts.acknowledgeClean }),
        Effect.tap((result) =>
          Effect.logInfo(`mpf-audit summary: ${JSON.stringify(result)}`),
        ),
        Effect.flatMap((result) =>
          result.diverged
            ? Effect.fail(
                new Error(
                  `MPF audit divergence: persisted=${result.persistedRoot},confirmed=${result.confirmedRoot},tip=${result.tipRoot ?? "unavailable"}${
                    result.tipIntegrityFailure === undefined
                      ? ""
                      : `,tip_integrity_failure=${result.tipIntegrityFailure}`
                  }${
                    result.tipUnverifiable === undefined
                      ? ""
                      : `,tip_committed_root=${result.tipCommittedRoot ?? "unavailable"},tip_unverifiable=${result.tipUnverifiable}`
                  }`,
                ),
              )
            : Effect.succeed(result),
        ),
        Effect.provide(Services.Database.layer),
        Effect.provide(Services.NodeConfig.layer),
      );
      runCliEffect(mainEffect);
    });

  program
    .command("reconcile-state")
    .description(
      "Read-only: compare L1, SQL, the native ledger root and the ledger cache; exit 1 on any failing check",
    )
    .option("--json", "print the report as JSON", false)
    .option(
      "--node-url <url>",
      "read the native root only from /readyz at the given node URL. Without --node-url, try this host on PORT and use a private copy of LEDGER_MPF_DB_PATH if the owner gives no answer",
    )
    .option(
      "--allow-in-flight",
      "accept transient states the reconciler cannot prove (listed in the report) instead of failing",
      false,
    )
    .action(
      async (opts: {
        json: boolean;
        nodeUrl?: string;
        allowInFlight: boolean;
      }) => {
        const mainEffect = pipe(
          StateReconciliation.stateReconciliationProgram({
            allowInFlight: opts.allowInFlight,
            ...(opts.nodeUrl === undefined ? {} : { nodeUrl: opts.nodeUrl }),
          }),
          Effect.tap((report) =>
            Effect.sync(() =>
              opts.json
                ? writeJson(report)
                : process.stdout.write(
                    `${StateReconciliation.formatStateReconciliationReport(report)}\n`,
                  ),
            ),
          ),
          Effect.flatMap((report) =>
            report.ok
              ? Effect.succeed(report)
              : Effect.fail(
                  new Error(
                    `state reconciliation: ${report.summary.fail.toString()} failing check(s)`,
                  ),
                ),
          ),
          Effect.provide(Services.Database.layer),
          provideOperatorTxServices,
        );
        runCliEffect(mainEffect);
      },
    );

  program
    .command("mpf-replay")
    .description(
      "Replay a recorded MPF NDJSON corpus through the TypeScript reference MPF and Architecture G using insert/fromlist fixtures",
    )
    .argument("<corpus-path>", "NDJSON corpus path")
    .action(async (corpusPath: string) => {
      runCliEffect(
        mpfReplayProgram(corpusPath).pipe(
          Effect.tap((summary) =>
            Effect.logInfo(`mpf-replay summary: ${JSON.stringify(summary)}`),
          ),
        ),
      );
    });
};
