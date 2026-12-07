/**
 * `runUserCli(argv, deps)`: the whole `midgard-user` command, returning its
 * exit code. 0: confirmed (or `status`/`config` printed). 75 (EX_TEMPFAIL):
 * the deadline passed; rerun with the same --submission-id. 1: refused or
 * failed.
 */
import { randomUUID } from "node:crypto";

import { UserSubmissionPending } from "@al-ft/midgard-sdk/users";
import { Command, CommanderError, Option } from "commander";

import { type AddressOptions, formatAddress, runAddress } from "./address.js";
import { type BalanceOptions, formatBalance, runBalance } from "./balance.js";
import {
  type ClaimPayoutOptions,
  formatClaimPayout,
  runClaimPayout,
} from "./claim-payout.js";
import {
  type DepositOptions,
  runDeposit,
  waitForDepositProjection,
} from "./deposit.js";
import { type UserCliDeps } from "./deps.js";
import {
  type ForcedOrderOptions,
  formatForcedOrder,
  runForcedOrder,
} from "./forced-order.js";
import { FORCED_ORDER_SHAPE_NAMES, FORCED_ORDER_SHAPES } from "./l2-shapes.js";
import {
  formatPlutusTx,
  type PlutusTxOptions,
  runPlutusTx,
} from "./plutus-tx.js";
import {
  collect,
  commonOptions,
  EXIT_CONFIRMED,
  EXIT_PENDING,
  EXIT_REFUSED,
  l1AccessOptions,
  l2Options,
  manifestOption,
  printOutcome,
  registerConfigCommands,
  seedOptions,
  submitOptions,
  withContext,
} from "./run-options.js";
import { formatSend, runSend, type SendOptions } from "./send.js";
import {
  formatStatusList,
  formatStatusReport,
  runStatus,
  runStatusList,
  type StatusOptions,
} from "./status.js";
import { runWithdrawSelection, type WithdrawOptions } from "./withdraw.js";

export { EXIT_CONFIRMED, EXIT_PENDING, EXIT_REFUSED } from "./run-options.js";

const shapeHelp = FORCED_ORDER_SHAPE_NAMES.map(
  (name) =>
    `  ${name}: ${FORCED_ORDER_SHAPES[name].summary}${FORCED_ORDER_SHAPES[name].refusedAt === null ? "" : ` (refused at ${FORCED_ORDER_SHAPES[name].refusedAt})`}`,
).join("\n");

const program = (
  deps: UserCliDeps,
  setExit: (code: number) => void,
  setPendingSubmissionId: (id: string) => void,
) => {
  const root = new Command("midgard-user")
    .description(
      "Submit Midgard deposits, L2 transfers, withdrawals, and payout claims through your own L1 indexer and mg-node.",
    )
    .option(
      "--context <path>",
      "Saved user context file (env MIDGARD_USER_CONTEXT, default ~/.midgard/user-context.json)",
    )
    .exitOverride()
    .configureOutput({
      writeOut: (text) => deps.stdout(text),
      writeErr: (text) => deps.stderr(text),
    });

  registerConfigCommands(root, deps, setExit);

  seedOptions(
    manifestOption(
      root
        .command("address")
        .description("Derive and print the wallet's Cardano address.")
        .exitOverride(),
    ),
  )
    .option(
      "--network <network>",
      "Cardano network (Mainnet, Preprod, Preview, Custom)",
    )
    .option("--json", "print the result as JSON")
    .action(async (raw: AddressOptions) => {
      const options = withContext(root, raw, deps);
      const result = await runAddress(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatAddress(result),
      );
      setExit(EXIT_CONFIRMED);
    });

  l1AccessOptions(
    seedOptions(
      manifestOption(
        root
          .command("balance")
          .description(
            "Show L2 (and L1 when configured) lovelace, native assets, and UTxO outRefs.",
          )
          .exitOverride(),
      ),
    ),
  )
    .option(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .option("--address <address>", "Cardano bech32 address to query")
    .option(
      "--network <network>",
      "Cardano network (Mainnet, Preprod, Preview, Custom)",
    )
    .option("--l1-only", "Query only L1 balance (no --node-endpoint required)")
    .option(
      "--l2-only",
      "Query only L2 balance even when L1 access is configured",
    )
    .option("--json", "print the result as JSON")
    .action(async (raw: BalanceOptions) => {
      const options = withContext(root, raw, deps);
      const result = await runBalance(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatBalance(result),
      );
      setExit(EXIT_CONFIRMED);
    });

  seedOptions(
    manifestOption(
      root
        .command("send")
        .description("Send an L2 transfer through a Midgard node.")
        .exitOverride(),
    ),
  )
    .option(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .option(
      "--submit-endpoint <url>",
      "optional mg-sequencer /submit URL (defaults to --node-endpoint failover router or env MIDGARD_SEQUENCER_URL)",
    )
    .requiredOption("--to <address>", "the L2 recipient address")
    .requiredOption("--lovelace <n>", "lovelace to send")
    .option(
      "--asset <policyId.assetName:amount>",
      "an additional asset (repeatable)",
      collect,
      [],
    )
    .option(
      "--network <network>",
      "Cardano network (Mainnet, Preprod, Preview, Custom)",
    )
    .option("--wait", "wait for /tx-status until accepted or committed")
    .option("--timeout-ms <ms>", "maximum time to wait when --wait is set")
    .option("--json", "print the result as JSON")
    .action(async (raw: SendOptions) => {
      const options = withContext(root, raw, deps);
      if (!options.nodeEndpoint) {
        throw new Error(
          "--node-endpoint <url> (or MIDGARD_READ_URL) is required (or set in `midgard-user config init`)",
        );
      }
      const result = await runSend(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatSend(result),
      );
      setExit(EXIT_CONFIRMED);
    });

  submitOptions(
    root
      .command("deposit")
      .description("Deposit L1 funds to an L2 address.")
      .exitOverride(),
  )
    .requiredOption("--l2-address <address>", "the L2 recipient")
    .requiredOption("--lovelace <n>", "lovelace to deposit")
    .option(
      "--asset <policyId.assetName:amount>",
      "an additional asset (repeatable)",
      collect,
      [],
    )
    .option("--l2-datum <cbor>", "Plutus data CBOR attached on L2")
    .option(
      "--structural-lovelace <n>",
      "ADA kept apart from the deposited value (quoted when omitted)",
    )
    .option(
      "--wait",
      "then wait for the node's /deposit-status to report it projected",
    )
    .option(
      "--node-endpoint <url>",
      "with --wait, an mg-node public HTTP API serving this deployment",
    )
    .option(
      "--wait-timeout-ms <ms>",
      "with --wait, how long to wait for projection (default 20 minutes)",
    )
    .action(
      async (
        raw: Omit<DepositOptions, "submissionId"> & { submissionId?: string },
      ) => {
        const resolved = withContext(root, raw, deps);
        const submissionId = resolved.submissionId ?? `deposit-${randomUUID()}`;
        setPendingSubmissionId(submissionId);
        const options: DepositOptions = { ...resolved, submissionId };
        const outcome = await runDeposit(options, deps);
        const depositStatus =
          options.wait === true
            ? await waitForDepositProjection(options, outcome.eventId, deps)
            : undefined;
        printOutcome(deps, submissionId, outcome, options.json, {
          depositStatus,
        });
        setExit(EXIT_CONFIRMED);
      },
    );

  submitOptions(
    root
      .command("withdraw")
      .description(
        "Withdraw one (or --all / --select-lovelace) committed L2 output(s) to L1.",
      )
      .exitOverride(),
  )
    .option("--l2-out-ref <txHash#index>", "the L2 output to withdraw")
    .option(
      "--select-lovelace <n>",
      "auto-select a committed key-owned L2 UTxO holding at least <n> lovelace",
    )
    .option(
      "--all",
      "withdraw every withdrawable committed L2 UTxO at the wallet's address, each as <submission-id>/<txHash#index>",
    )
    .option(
      "--l1-policy <hex>",
      "L1 policy ID preimage for bridged tokens (repeatable)",
      collect,
      [],
    )
    .requiredOption("--l1-address <address>", "the L1 payout address")
    .option("--l1-datum <cbor>", "Plutus data CBOR for the L1 payout")
    .option(
      "--refund-address <address>",
      "where a refused withdrawal's ADA returns (default --l1-address)",
    )
    .option("--refund-datum <cbor>", "Plutus data CBOR for the refund")
    .option("--lovelace <n>", "order lovelace (quoted when omitted)")
    .option(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .action(
      async (
        raw: Omit<WithdrawOptions, "submissionId"> & { submissionId?: string },
      ) => {
        const resolved = withContext(root, raw, deps);
        if (!resolved.nodeEndpoint) {
          throw new Error(
            "--node-endpoint <url> (or MIDGARD_READ_URL) is required (or set in `midgard-user config init`)",
          );
        }
        const submissionId =
          resolved.submissionId ?? `withdrawal-${randomUUID()}`;
        setPendingSubmissionId(submissionId);
        const options: WithdrawOptions = { ...resolved, submissionId };
        const results = await runWithdrawSelection(options, deps);
        if (results.length === 1 && !options.all) {
          printOutcome(
            deps,
            results[0]!.submissionId,
            results[0]!.outcome,
            options.json,
          );
        } else if (options.json === true) {
          deps.stdout(
            `${JSON.stringify({
              withdrawals: results.map((r) => ({
                submissionId: r.submissionId,
                l2OutRef: r.l2OutRef,
                eventId: r.outcome.eventId,
                admissionTxHash: r.outcome.admissionTxHash,
                slot: r.outcome.slot,
                attempts: r.outcome.attempts,
              })),
            })}\n`,
          );
        } else {
          for (const r of results) {
            printOutcome(deps, r.submissionId, r.outcome, false);
          }
        }
        setExit(EXIT_CONFIRMED);
      },
    );

  l1AccessOptions(
    seedOptions(
      manifestOption(
        root
          .command("claim-payout")
          .description(
            "Permissionlessly fund (from reserve) and conclude an initialized L1 withdrawal payout without operator Postgres.",
          )
          .exitOverride(),
      ),
    ),
  )
    .option(
      "--withdrawal-event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .option(
      "--submission-id <id>",
      "Withdrawal submission id (reads eventId from saved local record)",
    )
    .option("--record-dir <path>", "Submission record directory")
    .option(
      "--dry-run",
      "Inspect payout phase and remaining reserve funding without submitting",
    )
    .option("--json", "print the result as JSON")
    .action(async (raw: ClaimPayoutOptions) => {
      const options = withContext(root, raw, deps);
      const result = await runClaimPayout(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatClaimPayout(result),
      );
      setExit(EXIT_CONFIRMED);
    });

  l1AccessOptions(
    l2Options(
      root
        .command("forced-order")
        .description(
          "Mint a forced order carrying an L2 transaction of one shape (operator rehearsal).",
        )
        .exitOverride(),
    ),
  )
    .addOption(
      new Option("--shape <shape>", "the L2 transaction's shape")
        .choices(FORCED_ORDER_SHAPE_NAMES)
        .makeOptionMandatory(),
    )
    .addHelpText("after", `\nShapes:\n${shapeHelp}\n`)
    .action(async (raw: ForcedOrderOptions) => {
      const options = withContext(root, raw, deps);
      if (!options.nodeEndpoint) {
        throw new Error("--node-endpoint <url> is required");
      }
      const result = await runForcedOrder(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatForcedOrder(result),
      );
      setExit(EXIT_CONFIRMED);
    });

  l2Options(
    root
      .command("plutus-tx")
      .description(
        "Submit an L2 transaction that runs a PlutusV3 mint (operator rehearsal).",
      )
      .exitOverride(),
  ).action(async (raw: PlutusTxOptions) => {
    const options = withContext(root, raw, deps);
    if (!options.nodeEndpoint) {
      throw new Error("--node-endpoint <url> is required");
    }
    const result = await runPlutusTx(options, deps);
    deps.stdout(
      options.json === true
        ? `${JSON.stringify(result)}\n`
        : formatPlutusTx(result),
    );
    setExit(EXIT_CONFIRMED);
  });

  commonOptions(
    root
      .command("status")
      .description(
        "Show a submission's record and its L1/L2 status, or --list all recorded submissions.",
      )
      .exitOverride(),
  )
    .addOption(
      new Option("--kind <kind>", "the submission kind").choices([
        "deposit",
        "withdrawal",
      ]),
    )
    .option(
      "--list",
      "List all locally recorded submissions without contacting L1",
    )
    .option(
      "--node-endpoint <url>",
      "Optional mg-node URL to enrich deposit status with L2 state",
    )
    .action(async (raw: StatusOptions) => {
      const options = withContext(root, raw, deps);
      if (options.list === true) {
        const listReport = await runStatusList(options, deps);
        deps.stdout(
          options.json === true
            ? `${JSON.stringify(listReport)}\n`
            : formatStatusList(listReport),
        );
        setExit(EXIT_CONFIRMED);
        return;
      }
      const report = await runStatus(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(report)}\n`
          : formatStatusReport(report),
      );
      setExit(EXIT_CONFIRMED);
    });

  return root;
};

const message = (cause: unknown) =>
  cause instanceof Error ? cause.message : String(cause);

export const runUserCli = async (
  argv: readonly string[],
  deps: UserCliDeps,
): Promise<number> => {
  let exitCode = EXIT_REFUSED;
  let pendingSubmissionId: string | undefined;
  try {
    await program(
      deps,
      (code) => {
        exitCode = code;
      },
      (id) => {
        pendingSubmissionId = id;
      },
    ).parseAsync([...argv], { from: "user" });
    return exitCode;
  } catch (cause) {
    if (cause instanceof CommanderError)
      // Help and version exit 0; usage errors were already printed.
      return cause.exitCode === 0 ? EXIT_CONFIRMED : EXIT_REFUSED;
    if (cause instanceof UserSubmissionPending) {
      const idHint =
        pendingSubmissionId === undefined ? "" : ` (${pendingSubmissionId})`;
      deps.stderr(
        `${cause.message}\n${cause.attempt === undefined ? "" : `in flight: ${cause.attempt.phase.toLowerCase()} ${cause.attempt.txHash}\n`}pending; rerun with the same --submission-id${idHint}\n`,
      );
      return EXIT_PENDING;
    }
    deps.stderr(`midgard-user: ${message(cause)}\n`);
    return EXIT_REFUSED;
  }
};
