import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { type Command } from "commander";
import { Effect, pipe } from "effect";

import {
  assertUserCliWalletIsOperationallyIsolated,
  collectStringOption,
  errorMessage,
  failCli,
  provideDatabaseTxServices,
  provideOperatorTxServices,
  runCliEffect,
  tapJson,
  ToolLucidLive,
  ToolMidgardContractServices,
} from "./commands/cli-runtime.js";
import {
  DEFAULT_WALLET_SEED_ENV,
  type ResolvedWalletSeedPhrase,
  resolveWalletSeedPhrase,
} from "./commands/command-utils.js";
import * as EventSettlementProofCommand from "./commands/event-settlement-proof.js";
import { isPublicDeploymentProfile } from "./commands/listen-public-http.js";
import * as ReserveInspectionCommand from "./commands/reserve-inspection.js";
import * as ReservePayoutCommand from "./commands/reserve-payout.js";
import * as SubmitL2Transfer from "./commands/submit-l2-transfer.js";
import * as WithdrawalStatusCommand from "./commands/withdrawal-status.js";
import * as Services from "./services/index.js";

/** User events: L2 transfers, withdrawals, the reserve and payouts. */
export const registerUserEventCommands = (program: Command): void => {
  program
    .command("submit-l2-transfer")
    .description(
      "Build, sign, and submit a Midgard-native L2 transfer from USER_WALLET by default or a provided seed phrase. With --submission-id the signed transfer is journaled before it is submitted, and a rerun with the same ID returns or resubmits that transaction instead of signing a new one; without it, every run builds and submits a new transfer",
    )
    .option(
      "--submission-id <id>",
      "Stable request ID; reuse this ID to resume an interrupted transfer",
    )
    .option(
      "--submission-journal-dir <dir>",
      `Directory holding the signed transfers of --submission-id runs (env ${SubmitL2Transfer.TRANSFER_SUBMISSION_JOURNAL_DIR_ENV}; default ~/.midgard/l2-transfer-submissions)`,
    )
    .requiredOption(
      "--l2-address <address>",
      "Destination L2 address that will receive the Midgard transfer",
    )
    .requiredOption(
      "--lovelace <amount>",
      "Amount to send, expressed as a positive integer number of lovelace",
    )
    .option(
      isPublicDeploymentProfile(SELECTED_DEPLOYMENT_PROFILE.name)
        ? "--wallet-seed-phrase-file <path>"
        : "--wallet-seed-phrase <seedPhrase>",
      isPublicDeploymentProfile(SELECTED_DEPLOYMENT_PROFILE.name)
        ? "Private mounted BIP-39 file for the user signing wallet"
        : "Seed phrase for an explicit testing profile",
    )
    .option(
      "--wallet-seed-phrase-env <envVar>",
      "Environment variable containing the seed phrase for the wallet that should sign the Midgard transfer",
      DEFAULT_WALLET_SEED_ENV,
    )
    .requiredOption(
      "--endpoint <url>",
      "Midgard HTTP endpoint for POST /submit (and /utxos, /tx-status unless --read-endpoint or MIDGARD_READ_URL is set)",
    )
    .option(
      "--read-endpoint <url>",
      "mg-node HTTP endpoint for /utxos and /tx-status (defaults to MIDGARD_READ_URL, else --endpoint)",
      process.env.MIDGARD_READ_URL,
    )
    .option(
      "--exclude-out-ref <txHash#outputIndex>",
      "Never spend this sender output, e.g. one a submitted withdrawal already names; repeatable. Part of a --submission-id's intent",
      collectStringOption,
      [],
    )
    .argument(
      "[assetSpecs...]",
      "Optional additional assets in policyId.assetName:amount form (hex policy/asset name, integer amount)",
    )
    .action(
      async (
        assetSpecs: string[],
        options: {
          readonly submissionId?: string;
          readonly submissionJournalDir?: string;
          readonly l2Address: string;
          readonly lovelace: string;
          readonly walletSeedPhrase?: string;
          readonly walletSeedPhraseFile?: string;
          readonly walletSeedPhraseEnv: string;
          readonly endpoint: string;
          readonly readEndpoint?: string;
          readonly excludeOutRef: readonly string[];
        },
      ) => {
        let transferConfig: SubmitL2Transfer.SubmitL2TransferConfig;
        let resolvedWalletSeedPhrase: ResolvedWalletSeedPhrase;
        let submission: SubmitL2Transfer.SubmitL2TransferSubmission | undefined;
        try {
          if (
            options.submissionId === undefined &&
            options.submissionJournalDir !== undefined
          ) {
            throw new Error(
              "--submission-journal-dir requires --submission-id.",
            );
          }
          submission =
            options.submissionId === undefined
              ? undefined
              : {
                  submissionId: SubmitL2Transfer.parseTransferSubmissionId(
                    options.submissionId,
                  ),
                  journalDir:
                    options.submissionJournalDir ??
                    SubmitL2Transfer.defaultTransferSubmissionJournalDir(),
                };
          transferConfig = SubmitL2Transfer.parseSubmitL2TransferConfig({
            l2Address: options.l2Address,
            lovelace: options.lovelace,
            assetSpecs,
            nodeEndpoint: options.endpoint,
            ...(options.readEndpoint === undefined
              ? {}
              : { readEndpoint: options.readEndpoint }),
            submitRequestTimeoutMs: 30_000,
            excludeOutRefs: options.excludeOutRef,
          });
          resolvedWalletSeedPhrase = resolveWalletSeedPhrase({
            walletSeedPhrase: options.walletSeedPhrase,
            walletSeedPhraseFile: options.walletSeedPhraseFile,
            walletSeedPhraseEnv: options.walletSeedPhraseEnv,
          });
        } catch (error) {
          failCli("submit-l2-transfer", error);
          return;
        }

        const mainEffect = pipe(
          Effect.gen(function* () {
            const lucidService = yield* Services.Lucid;
            const result =
              yield* SubmitL2Transfer.submitL2TransferCommandProgram({
                config: transferConfig,
                submission,
                resolvedWalletSeedPhrase,
                assertWalletAddress: (walletAddress) =>
                  assertUserCliWalletIsOperationallyIsolated({
                    commandName: "submit-l2-transfer",
                    walletAddress,
                    operatorMainAddress: lucidService.operatorMainAddress,
                    operatorMergeAddress: lucidService.operatorMergeAddress,
                    referenceScriptsAddress:
                      lucidService.referenceScriptsWalletAddress,
                  }),
              });
            return result;
          }).pipe(
            tapJson(),
            Effect.tapError((error) =>
              Effect.logError(
                `submit-l2-transfer failed: ${errorMessage(error)}`,
              ),
            ),
          ),
          Effect.provide(ToolLucidLive),
          Effect.provide(Services.NodeConfig.layer),
          Effect.provide(ToolMidgardContractServices),
        );

        runCliEffect(mainEffect);
      },
    );

  program
    .command("resolve-event-settlement-proof")
    .description(
      "Resolve a deposit, withdrawal, or tx-order event's settlement UTxO and membership proof",
    )
    .requiredOption(
      "--kind <kind>",
      'Event kind: "deposit", "withdrawal", or "tx-order"',
    )
    .requiredOption(
      "--event-id <hex>",
      "Canonical OutputReference CBOR event id",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      let lookup: EventSettlementProofCommand.EventSettlementProofLookup;
      try {
        lookup = EventSettlementProofCommand.parseEventSettlementProofLookup({
          kind: opts.kind,
          eventId: opts.eventId,
        });
      } catch (error) {
        failCli("resolve-event-settlement-proof", error);
        return;
      }

      const mainEffect = provideDatabaseTxServices(
        EventSettlementProofCommand.resolveEventSettlementProofProgram(
          lookup,
        ).pipe(
          tapJson(
            EventSettlementProofCommand.serializeEventSettlementProofResolution,
          ),
        ),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("absorb-confirmed-deposit-to-reserve")
    .description("Absorb a confirmed deposit event into the Midgard reserve")
    .requiredOption(
      "--deposit-event-id <hex>",
      "Canonical OutputReference CBOR deposit event id",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mainEffect = provideDatabaseTxServices(
        ReservePayoutCommand.absorbConfirmedDepositToReserveProgram({
          eventId: opts.depositEventId,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("initialize-payout")
    .description("Initialize payout for a valid confirmed withdrawal event")
    .requiredOption(
      "--withdrawal-event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mainEffect = provideDatabaseTxServices(
        ReservePayoutCommand.initializePayoutProgram({
          eventId: opts.withdrawalEventId,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("add-reserve-funds-to-payout")
    .description("Move reserve funds into an initialized payout accumulator")
    .requiredOption(
      "--withdrawal-event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .option(
      "--reserve-out-ref <txHash#outputIndex>",
      "Reserve UTxO to spend instead of the automatic selection",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mainEffect = provideDatabaseTxServices(
        ReservePayoutCommand.addReserveFundsToPayoutProgram({
          eventId: opts.withdrawalEventId,
          reserveOutRef: opts.reserveOutRef,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("conclude-payout")
    .description("Conclude a fully funded payout to the withdrawal target")
    .requiredOption(
      "--withdrawal-event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mainEffect = provideDatabaseTxServices(
        ReservePayoutCommand.concludePayoutProgram({
          eventId: opts.withdrawalEventId,
        }).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("withdrawal-status")
    .description("Print the local status of a withdrawal event")
    .option(
      "--event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .option("--l1-tx-hash <hex>", "Withdrawal order L1 transaction hash")
    .action(async (_args, options) => {
      const opts = options.opts();
      let lookup: WithdrawalStatusCommand.WithdrawalStatusLookup;
      try {
        lookup = WithdrawalStatusCommand.parseWithdrawalStatusLookup({
          eventId: opts.eventId,
          l1TxHash: opts.l1TxHash,
        });
      } catch (error) {
        failCli("withdrawal-status", error);
        return;
      }

      const mainEffect = provideDatabaseTxServices(
        WithdrawalStatusCommand.withdrawalStatusProgram(lookup).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("reserve-utxos")
    .description("Print typed reserve-address UTxOs and aggregate assets")
    .action(async () => {
      const mainEffect = provideOperatorTxServices(
        ReserveInspectionCommand.reserveUtxosProgram.pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });

  program
    .command("payout-status")
    .description("Print payout accumulator status for a withdrawal event")
    .requiredOption(
      "--withdrawal-event-id <hex>",
      "Canonical OutputReference CBOR withdrawal event id",
    )
    .action(async (_args, options) => {
      const opts = options.opts();
      const mainEffect = provideDatabaseTxServices(
        ReserveInspectionCommand.payoutStatusProgram(
          opts.withdrawalEventId,
        ).pipe(tapJson()),
      );

      runCliEffect(mainEffect);
    });
};
