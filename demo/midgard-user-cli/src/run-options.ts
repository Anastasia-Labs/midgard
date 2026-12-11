import { type UserSubmissionOutcome } from "@al-ft/midgard-sdk/users";
import { type Command, Option } from "commander";

import {
  type ClaimPayoutOptions,
  formatClaimPayout,
  runClaimPayout,
} from "./claim-payout.js";
import {
  applyContextDefaults,
  loadUserContext,
  saveUserContext,
} from "./context.js";
import { type UserCliDeps } from "./deps.js";

export const EXIT_CONFIRMED = 0;
export const EXIT_REFUSED = 1;
export const EXIT_PENDING = 75;

export const collect = (value: string, previous: readonly string[]) => [
  ...previous,
  value,
];

export const l1AccessOptions = (command: Command): Command =>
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

export const manifestOption = (command: Command): Command =>
  command.option(
    "--manifest <path>",
    "deployment manifest (env MIDGARD_DEPLOYMENT_MANIFEST)",
  );

export const seedOptions = (command: Command): Command =>
  command
    .option(
      "--wallet-seed-phrase-env <name>",
      "environment variable holding the wallet seed phrase",
    )
    .option(
      "--wallet-seed-phrase-file <path>",
      "absolute path of a mode-0600 file holding the wallet seed phrase",
    );

export const commonOptions = (command: Command): Command =>
  l1AccessOptions(
    manifestOption(
      command.option(
        "--submission-id <id>",
        "names this request for idempotent retries (auto-generated when omitted on deposit/withdraw)",
      ),
    ),
  )
    .option(
      "--record-dir <path>",
      "submission records (env MIDGARD_USER_RECORD_DIR, default ~/.midgard/user-submissions)",
    )
    .option("--json", "print the result as JSON");

export const submitOptions = (command: Command): Command =>
  seedOptions(commonOptions(command)).option(
    "--timeout-ms <ms>",
    "stop after this long; a transaction in flight stays recorded",
  );

export const l2Options = (command: Command): Command =>
  seedOptions(manifestOption(command))
    .option(
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving this deployment",
    )
    .option(
      "--submit-endpoint <url>",
      "optional mg-sequencer /submit URL (defaults to --node-endpoint failover router or env MIDGARD_SEQUENCER_URL)",
    )
    .option("--json", "print the result as JSON");

export const printOutcome = (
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
      : `${outcome.kind} confirmed (submission-id ${submissionId}): admission ${outcome.admissionTxHash}${outcome.publicationTxHash === undefined ? "" : ` (publication ${outcome.publicationTxHash})`}, event id ${outcome.eventId}, attempt ${outcome.attempts.toString()}${depositStatus === undefined ? "" : `; the node reports it ${depositStatus}`}\n`,
  );
};

export const withContext = <T extends Record<string, unknown>>(
  root: Command,
  options: T,
  deps: UserCliDeps,
): T =>
  applyContextDefaults(
    options,
    deps,
    (root.opts() as { context?: string }).context,
  );

export const registerConfigCommands = (
  root: Command,
  deps: UserCliDeps,
  setExit: (code: number) => void,
): void => {
  const configCmd = root
    .command("config")
    .description(
      "Initialize or inspect saved non-secret user defaults (~/.midgard/user-context.json).",
    )
    .exitOverride();
  l1AccessOptions(
    seedOptions(
      manifestOption(
        configCmd
          .command("init")
          .description(
            "Save default manifest, L1 provider, mg-node URL, and wallet seed pointer.",
          )
          .exitOverride(),
      ),
    ),
  )
    .option("--network <network>", "Default Cardano network")
    .option("--node-endpoint <url>", "Default mg-node HTTP API URL")
    .option("--submit-endpoint <url>", "Default mg-sequencer /submit URL")
    .option("--record-dir <path>", "Default submission record directory")
    .option("--json", "print the saved context as JSON")
    .action(
      (
        options: Partial<
          Record<
            | "manifest"
            | "network"
            | "nodeEndpoint"
            | "submitEndpoint"
            | "l1"
            | "kupoUrl"
            | "ogmiosUrl"
            | "blockfrostUrl"
            | "blockfrostProjectId"
            | "walletSeedPhraseEnv"
            | "walletSeedPhraseFile"
            | "recordDir",
            string
          >
        > & { json?: boolean },
      ) => {
        const saved = saveUserContext(
          deps,
          {
            ...(options.manifest ? { manifest: options.manifest } : {}),
            ...(options.network ? { network: options.network } : {}),
            ...(options.nodeEndpoint
              ? { nodeEndpoint: options.nodeEndpoint }
              : {}),
            ...(options.submitEndpoint
              ? { submitEndpoint: options.submitEndpoint }
              : {}),
            ...(options.l1
              ? { l1: options.l1 as "kupmios" | "blockfrost" }
              : {}),
            ...(options.kupoUrl ? { kupoUrl: options.kupoUrl } : {}),
            ...(options.ogmiosUrl ? { ogmiosUrl: options.ogmiosUrl } : {}),
            ...(options.blockfrostUrl
              ? { blockfrostUrl: options.blockfrostUrl }
              : {}),
            ...(options.blockfrostProjectId
              ? { blockfrostProjectId: options.blockfrostProjectId }
              : {}),
            ...(options.walletSeedPhraseEnv
              ? { walletSeedPhraseEnv: options.walletSeedPhraseEnv }
              : {}),
            ...(options.walletSeedPhraseFile
              ? { walletSeedPhraseFile: options.walletSeedPhraseFile }
              : {}),
            ...(options.recordDir ? { recordDir: options.recordDir } : {}),
          },
          (root.opts() as { context?: string }).context,
        );
        deps.stdout(
          options.json === true
            ? `${JSON.stringify(saved)}\n`
            : `Saved context to ${saved.path}\n`,
        );
        setExit(EXIT_CONFIRMED);
      },
    );

  configCmd
    .command("show")
    .description("Print the currently saved user context.")
    .option("--json", "print as JSON")
    .exitOverride()
    .action((options: { json?: boolean }) => {
      const loaded = loadUserContext(
        deps,
        (root.opts() as { context?: string }).context,
      );
      deps.stdout(
        options.json === true
          ? `${JSON.stringify(loaded)}\n`
          : loaded.context === undefined
            ? `No user context saved at ${loaded.path}\n`
            : `${loaded.path}:\n${JSON.stringify(loaded.context, null, 2)}\n`,
      );
      setExit(EXIT_CONFIRMED);
    });
};

export const registerClaimPayoutCommand = (
  root: Command,
  deps: UserCliDeps,
  setExit: (code: number) => void,
): void => {
  l1AccessOptions(
    seedOptions(
      manifestOption(
        root
          .command("claim-payout")
          .description(
            "Permissionlessly settle a finalized L1 withdrawal in 1 atomic tx (with automatic deposit absorption and reserve consolidation when needed).",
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
      "--node-endpoint <url>",
      "an mg-node public HTTP API serving withdrawal MPF + MMR membership proofs",
    )
    .option(
      "--da-payload-file <path>",
      "Offline DA block envelope file (computes MPF proofs locally with zero mg-node)",
    )
    .option(
      "--committed-header <path>",
      "With --da-payload-file: the block's header CBOR, from its state-queue node on L1",
    )
    .option(
      "--header-hash <hex>",
      "With --da-payload-file: the hash --committed-header must have",
    )
    .option(
      "--proof-file <path>",
      "Offline standalone JSON proof file (verifies MPF proofs locally with zero mg-node)",
    )
    .option(
      "--dry-run",
      "Verify proofs and inspect settlement readiness / reserve deficit without submitting",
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
};
