/**
 * `runUserCli(argv, deps)`: the whole `midgard-user` command, returning its
 * exit code. 0: confirmed (or `status` printed). 75 (EX_TEMPFAIL): the
 * deadline passed; rerun with the same --submission-id. 1: refused or failed.
 * `forced-order` and `plutus-tx` are operator rehearsal commands over the
 * wallet's L2 outputs; they keep no submission record.
 */
import {
  type UserSubmissionOutcome,
  UserSubmissionPending,
} from "@al-ft/midgard-sdk/users";
import { Command, CommanderError, Option } from "commander";

import { type AddressOptions, formatAddress, runAddress } from "./address.js";
import { type BalanceOptions, formatBalance, runBalance } from "./balance.js";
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
import { refuse } from "./options.js";
import {
  formatPlutusTx,
  type PlutusTxOptions,
  runPlutusTx,
} from "./plutus-tx.js";
import { formatSend, runSend, type SendOptions } from "./send.js";
import { formatStatusReport, runStatus, type StatusOptions } from "./status.js";
import {
  runWithdraw,
  runWithdrawAll,
  type WithdrawAllOptions,
} from "./withdraw.js";

export const EXIT_CONFIRMED = 0;
export const EXIT_REFUSED = 1;
export const EXIT_PENDING = 75;

const collect = (value: string, previous: readonly string[]) => [
  ...previous,
  value,
];

const l1AccessOptions = (command: Command): Command =>
  command
    .addOption(
      new Option("--l1 <access>", "the L1 indexer (env L1_ACCESS)").choices([
        "kupmios",
        "blockfrost",
      ]),
    )
    .option("--kupo-url <url>", "Kupo (env L1_KUPO_URL)")
    .option("--ogmios-url <url>", "Ogmios (env L1_OGMIOS_URL)")
    .option(
      "--blockfrost-url <url>",
      "Blockfrost URL (env L1_BLOCKFROST_URL; defaults from deployment network)",
    )
    .option(
      "--blockfrost-project-id <id>",
      "Blockfrost project id (env L1_BLOCKFROST_PROJECT_ID)",
    );

const manifestOption = (command: Command): Command =>
  command.option(
    "--manifest <path>",
    "deployment manifest (env MIDGARD_DEPLOYMENT_MANIFEST)",
  );

const seedOptions = (command: Command): Command =>
  command
    .option(
      "--wallet-seed-phrase-env <name>",
      "environment variable holding the wallet seed phrase",
    )
    .option(
      "--wallet-seed-phrase-file <path>",
      "absolute path of a mode-0600 file holding the wallet seed phrase",
    );

const commonOptions = (command: Command): Command =>
  l1AccessOptions(
    manifestOption(
      command.requiredOption(
        "--submission-id <id>",
        "names this request; rerun with it",
      ),
    ),
  )
    .option(
      "--record-dir <path>",
      "submission records (env MIDGARD_USER_RECORD_DIR, default ~/.midgard/user-submissions)",
    )
    .option("--json", "print the result as JSON");

const submitOptions = (command: Command): Command =>
  seedOptions(commonOptions(command)).option(
    "--timeout-ms <ms>",
    "stop after this long; a transaction in flight stays recorded",
  );

const l2Options = (command: Command): Command =>
  seedOptions(manifestOption(command))
    .requiredOption(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .option(
      "--submit-endpoint <url>",
      "optional mg-sequencer /submit URL (defaults to --node-endpoint failover router or env MIDGARD_SEQUENCER_URL)",
    )
    .option("--json", "print the result as JSON");

const shapeHelp = FORCED_ORDER_SHAPE_NAMES.map(
  (name) =>
    `  ${name}: ${FORCED_ORDER_SHAPES[name].summary}${FORCED_ORDER_SHAPES[name].refusedAt === null ? "" : ` (refused at ${FORCED_ORDER_SHAPES[name].refusedAt})`}`,
).join("\n");

const printOutcome = (
  deps: UserCliDeps,
  submissionId: string,
  outcome: UserSubmissionOutcome,
  json: boolean | undefined,
  { depositStatus }: { readonly depositStatus?: string } = {},
) => {
  const result = {
    kind: outcome.kind,
    submissionId,
    eventId: outcome.eventId,
    admissionTxHash: outcome.admissionTxHash,
    ...(outcome.publicationTxHash === undefined
      ? {}
      : { publicationTxHash: outcome.publicationTxHash }),
    slot: outcome.slot,
    attempts: outcome.attempts,
    ...(depositStatus === undefined ? {} : { depositStatus }),
  };
  deps.stdout(
    json === true
      ? `${JSON.stringify(result)}\n`
      : `${outcome.kind} confirmed: admission ${outcome.admissionTxHash}${outcome.publicationTxHash === undefined ? "" : ` (publication ${outcome.publicationTxHash})`}, event id ${outcome.eventId}, attempt ${outcome.attempts.toString()}${depositStatus === undefined ? "" : `; the node reports it ${depositStatus}`}\n`,
  );
};

const program = (deps: UserCliDeps, setExit: (code: number) => void) => {
  const root = new Command("midgard-user")
    .description(
      "Submit your own Midgard deposits and withdrawals through your own L1 indexer.",
    )
    .exitOverride()
    .configureOutput({
      writeOut: (text) => deps.stdout(text),
      writeErr: (text) => deps.stderr(text),
    });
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
    .action(async (options: AddressOptions) => {
      const result = await runAddress(options, deps);
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(result)}\n`
          : formatAddress(result),
      );
      setExit(EXIT_CONFIRMED);
    });
  seedOptions(
    manifestOption(
      root
        .command("balance")
        .description(
          "Show L2 lovelace, native assets, and UTxO outRefs from a Midgard node.",
        )
        .exitOverride(),
    ),
  )
    .requiredOption(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .option("--address <address>", "Cardano bech32 address to query")
    .option(
      "--network <network>",
      "Cardano network (Mainnet, Preprod, Preview, Custom)",
    )
    .option("--json", "print the result as JSON")
    .action(async (options: BalanceOptions) => {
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
    .requiredOption(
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
    .action(async (options: SendOptions) => {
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
    .action(async (options: DepositOptions) => {
      const outcome = await runDeposit(options, deps);
      const depositStatus =
        options.wait === true
          ? await waitForDepositProjection(options, outcome.eventId, deps)
          : undefined;
      printOutcome(deps, options.submissionId, outcome, options.json, {
        depositStatus,
      });
      setExit(EXIT_CONFIRMED);
    });
  submitOptions(
    root
      .command("withdraw")
      .description(
        "Withdraw committed L2 outputs to L1: one by outRef, or all of the wallet's.",
      )
      .exitOverride(),
  )
    .option("--l2-out-ref <txHash#index>", "the L2 output to withdraw")
    .option(
      "--all",
      "withdraw every committed output at the wallet's address, each as <submission-id>/<txHash#index>",
    )
    .option("--max <n>", "with --all, withdraw at most this many outputs")
    .requiredOption("--l1-address <address>", "the L1 payout address")
    .option("--l1-datum <cbor>", "Plutus data CBOR for the L1 payout")
    .option(
      "--refund-address <address>",
      "where a refused withdrawal's ADA returns (default --l1-address)",
    )
    .option("--refund-datum <cbor>", "Plutus data CBOR for the refund")
    .option("--lovelace <n>", "order lovelace (quoted when omitted)")
    .requiredOption(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .action(
      async (
        options: WithdrawAllOptions & {
          readonly l2OutRef?: string;
          readonly all?: boolean;
        },
      ) => {
        if ((options.all === true) === (options.l2OutRef !== undefined))
          refuse("pass exactly one of --l2-out-ref or --all.");
        if (options.max !== undefined && options.all !== true)
          refuse("--max needs --all.");
        const withdrawn =
          options.l2OutRef === undefined
            ? await runWithdrawAll(options, deps)
            : [
                {
                  submissionId: options.submissionId,
                  outcome: await runWithdraw(
                    { ...options, l2OutRef: options.l2OutRef },
                    deps,
                  ),
                },
              ];
        if (withdrawn.length === 0 && options.json !== true)
          deps.stdout("no committed L2 output at the wallet's address\n");
        for (const { submissionId, outcome } of withdrawn)
          printOutcome(deps, submissionId, outcome, options.json);
        setExit(EXIT_CONFIRMED);
      },
    );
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
    .action(async (options: ForcedOrderOptions) => {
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
  ).action(async (options: PlutusTxOptions) => {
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
      .description("Show a submission's record and its transactions' status.")
      .exitOverride(),
  )
    .addOption(
      new Option("--kind <kind>", "the submission kind")
        .choices(["deposit", "withdrawal"])
        .makeOptionMandatory(),
    )
    .action(async (options: StatusOptions) => {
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
  try {
    await program(deps, (code) => {
      exitCode = code;
    }).parseAsync([...argv], { from: "user" });
    return exitCode;
  } catch (cause) {
    if (cause instanceof CommanderError)
      // Help and version exit 0; usage errors were already printed.
      return cause.exitCode === 0 ? EXIT_CONFIRMED : EXIT_REFUSED;
    if (cause instanceof UserSubmissionPending) {
      deps.stderr(
        `${cause.message}\n${cause.attempt === undefined ? "" : `in flight: ${cause.attempt.phase.toLowerCase()} ${cause.attempt.txHash}\n`}pending; rerun with the same --submission-id\n`,
      );
      return EXIT_PENDING;
    }
    deps.stderr(`midgard-user: ${message(cause)}\n`);
    return EXIT_REFUSED;
  }
};
