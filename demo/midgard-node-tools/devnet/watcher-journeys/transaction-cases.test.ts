import { existsSync } from "node:fs";
import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { encodeMidgardTxOutput } from "@al-ft/midgard-core";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  buildCanonicalBlockFixture,
  outRefCbor,
} from "@al-ft/midgard-fault-proofs/test-support/canonical-block-evidence-fixture";
import {
  CANONICAL_DECODABILITY_COMPLETE_CANONICAL_REPLAY,
  COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY,
  type CompleteCanonicalReplay,
  FIELD_ITEM_WIDTH_ILLEGAL_COMPLETE_CANONICAL_REPLAY,
  FIELD_PREIMAGE_LENGTH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
  INPUT_SET_UNIQUENESS_COMPLETE_CANONICAL_REPLAY,
  INVALID_RANGE_COMPLETE_CANONICAL_REPLAY,
  INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
  MIN_ADA_COMPLETE_CANONICAL_REPLAY,
  MIN_FEE_COMPLETE_CANONICAL_REPLAY,
  MINT_AUTHORIZATION_COMPLETE_CANONICAL_REPLAY,
  MINT_DECLARED_ASSET_LIMIT_COMPLETE_CANONICAL_REPLAY,
  MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  MISSING_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  NETWORK_ID_COMPLETE_CANONICAL_REPLAY,
  OBSERVER_ORDER_INVALID_COMPLETE_CANONICAL_REPLAY,
  OBSERVERS_FORBIDDEN_ON_UNTAGGED_NETWORK_COMPLETE_CANONICAL_REPLAY,
  PROTECTED_OUTPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY,
  ZERO_INPUT_COMPLETE_CANONICAL_REPLAY,
} from "@al-ft/midgard-fault-proofs/workflow/complete-replay";
import {
  CML,
  generateEmulatorAccount,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { readPublishedDepositHistory } from "mg-challenger/tests/support/published-deposit-history";
import type { PublishedDepositTraceCheckpoint } from "mg-challenger/tests/support/published-deposit-trace";
import { beforeAll, describe, expect, it } from "vitest";

import { readJourneyArtifact } from "./artifacts.js";
import { prepareJourneyForcedTransaction } from "./forced-transaction.js";
import { readCheckpointJourneyLedgerBlock } from "./journey-checkpoint-ledger.test-support.js";
import { verifyJourneyFixture } from "./journey-classification.test-support.js";
import { classifyFullCatalogueTransactionFixture } from "./journey-classification.test-support.js";
import { checkedFixtureBlock } from "./journey-fixture-ledger.test-support.js";
import { depositEventsRetainedBlock } from "./journey-fixture-ledger.test-support.js";
import { journeyLedgerPairs } from "./journey-ledger.js";
import { stackNodeFeeSchedule } from "./stack-fee-schedule.test-support.js";
import {
  buildJourneyTransactionControl,
  buildJourneyTransactionFault,
  JOURNEY_TRANSACTION_CATEGORIES,
  type JourneyTransactionCategory,
  type JourneyTransactionInput,
} from "./transaction-cases.js";
import {
  buildJourneyForcedTransaction,
  JOURNEY_FORCED_TRANSACTION_CATEGORIES,
  type JourneyForcedTransactionCategory,
} from "./transaction-forced-cases.js";
import { prepareJourneyTransactionProof } from "./transaction-proof-material.js";
import {
  buildJourneyTransactionSourceFault,
  JOURNEY_TRANSACTION_SOURCE_CATEGORIES,
  type JourneyTransactionSourceCategory,
} from "./transaction-source-cases.js";

// A miskeyed leaf cannot be recovered from [0, tx]. It has a committee
// refusal test and an explicit membership proof, no retained-only replay.
const replayableSources = JOURNEY_TRANSACTION_SOURCE_CATEGORIES.filter(
  (category) => category !== "daHashPreimage",
);

const replayers = {
  canonicalDecodability: CANONICAL_DECODABILITY_COMPLETE_CANONICAL_REPLAY,
  committedFieldShape: COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY,
  l2TxMistag: L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY,
  mintAuthorization: MINT_AUTHORIZATION_COMPLETE_CANONICAL_REPLAY,
  zeroInput: ZERO_INPUT_COMPLETE_CANONICAL_REPLAY,
  invalidRange: INVALID_RANGE_COMPLETE_CANONICAL_REPLAY,
  invalidSignature: INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  missingSignature: MISSING_SIGNATURE_COMPLETE_CANONICAL_REPLAY,
  inputSetUniqueness: INPUT_SET_UNIQUENESS_COMPLETE_CANONICAL_REPLAY,
  networkId: NETWORK_ID_COMPLETE_CANONICAL_REPLAY,
  minFee: MIN_FEE_COMPLETE_CANONICAL_REPLAY,
  minAda: MIN_ADA_COMPLETE_CANONICAL_REPLAY,
  valueNotPreserved: VALUE_NOT_PRESERVED_COMPLETE_CANONICAL_REPLAY,
  spendInputSignerMissing: SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  protectedOutputSignerMissing:
    PROTECTED_OUTPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
  observersForbiddenOnUntaggedNetwork:
    OBSERVERS_FORBIDDEN_ON_UNTAGGED_NETWORK_COMPLETE_CANONICAL_REPLAY,
  observerOrderInvalid: OBSERVER_ORDER_INVALID_COMPLETE_CANONICAL_REPLAY,
  transactionOutputNonCanonical:
    TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  resolvedOutputNonCanonical:
    RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
  fieldPreimageLengthMismatch:
    FIELD_PREIMAGE_LENGTH_MISMATCH_COMPLETE_CANONICAL_REPLAY,
  fieldItemWidthIllegal: FIELD_ITEM_WIDTH_ILLEGAL_COMPLETE_CANONICAL_REPLAY,
  mintDeclaredAssetLimit: MINT_DECLARED_ASSET_LIMIT_COMPLETE_CANONICAL_REPLAY,
  mintItemNonCanonical: MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
} satisfies Record<
  | JourneyTransactionCategory
  | JourneyForcedTransactionCategory
  | Exclude<JourneyTransactionSourceCategory, "daHashPreimage">,
  CompleteCanonicalReplay
>;

const runDirectory = process.env.MIDGARD_WATCHER_JOURNEY_RUN_DIR;
const stagedPath =
  runDirectory === undefined
    ? undefined
    : join(runDirectory, "work/journeys/transition-trace/staged.json");

describe.skipIf(stagedPath === undefined || !existsSync(stagedPath))(
  "transaction fixtures against a retained real deposit",
  () => {
    let staged: PublishedDepositTraceCheckpoint;
    let input: JourneyTransactionInput;
    let predecessor: Awaited<ReturnType<typeof depositEventsRetainedBlock>>;
    beforeAll(async () => {
      if (runDirectory === undefined || stagedPath === undefined)
        throw new Error("Retained journey directory required");
      staged =
        await readJourneyArtifact<PublishedDepositTraceCheckpoint>(stagedPath);
      const accounts: { operator: { seedPhrase: string } } = JSON.parse(
        await readFile(
          join(runDirectory, "secrets/journey-accounts.json"),
          "utf8",
        ),
      );
      const deposit = readPublishedDepositHistory(
        staged.depositHistory,
        staged.depositMetadata,
      );
      predecessor = await depositEventsRetainedBlock({
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        operatorVkey: staged.current.header.operatorVkey,
        startTime: staged.predecessor.header.endTime,
        endTime: staged.current.header.endTime,
        blockSlot: staged.current.header.blockSlot,
        prevHeaderHash: staged.predecessor.headerHash,
        prevUtxosRoot: staged.predecessor.header.utxosRoot,
        priorLedger: journeyLedgerPairs(
          (
            await readCheckpointJourneyLedgerBlock(
              runDirectory!,
              staged.predecessor,
            )
          ).ledgerEntries,
        ),
        events: [
          {
            event: deposit.event,
            originalAssets: deposit.originalAssets,
            honest: true,
          },
        ],
      });
      input = {
        predecessor,
        ledgerOwnerSeedPhrase: accounts.operator.seedPhrase,
        operatorVkey: staged.current.header.operatorVkey,
        endTime: predecessor.header.endTime + 40_000n,
        blockSlot: predecessor.header.blockSlot + 40n,
      };
    });

    const verify = async (
      category: keyof typeof replayers,
      block: Parameters<typeof verifyJourneyFixture>[0]["block"],
      expected: "fault" | "healthy",
    ) =>
      verifyJourneyFixture({
        category,
        replayer: replayers[category],
        block,
        predecessor,
        history: [staged.predecessor],
        expected,
      });

    it.each(JOURNEY_TRANSACTION_CATEGORIES)(
      "classifies %s exactly and accepts its signed valid control",
      async (category) => {
        const block = await buildJourneyTransactionFault({
          ...input,
          category,
        });
        expect(block.replay.trace.verdict).toBe("rejected");
        expect(block.header.prevUtxosRoot).toBe(predecessor.header.utxosRoot);
        const verified = await verify(category, block, "fault");
        expect(
          await prepareJourneyTransactionProof({
            category,
            block,
            verified,
            predecessor,
          }),
        ).toBeDefined();
        const control = await buildJourneyTransactionControl({
          ...input,
          category,
        });
        expect(control.replay.trace.verdict).toBe("accepted");
        await verify(category, control, "healthy");
      },
    );

    it.each(JOURNEY_FORCED_TRANSACTION_CATEGORIES)(
      "classifies wrongful %s rejection and accepts the same forced transaction",
      async (category) => {
        // Diagnostic local order identity only. Live staging must use the confirmed
        // real order output; this test is never counted as live journey evidence.
        const forcedInput = {
          ...input,
          category,
          orderKey: { transactionId: "52".repeat(32), outputIndex: 0n },
        };
        const fault = await buildJourneyForcedTransaction(forcedInput);
        expect(fault.replay.trace.verdict).toBe("accepted");
        const verified = await verify(category, fault, "fault");
        expect(
          await prepareJourneyTransactionProof({
            category,
            block: fault,
            verified,
            predecessor,
          }),
        ).toBeDefined();
        const control = await buildJourneyForcedTransaction({
          ...forcedInput,
          honest: true,
        });
        expect(control.replay.trace.verdict).toBe("accepted");
        await verify(category, control, "healthy");
      },
    );
    it.each(replayableSources)(
      "routes exact %s source bytes and accepts original control",
      async (category) => {
        const fault = await buildJourneyTransactionSourceFault({
          ...input,
          category,
        });
        const verified = await verify(category, fault, "fault");
        expect(
          await prepareJourneyTransactionProof({
            category,
            block: fault,
            verified,
            predecessor,
          }),
        ).toBeDefined();
        expect(fault.control.replay.trace.verdict).toBe("accepted");
        await verify(category, fault.control, "healthy");
      },
    );
    it.each(JOURNEY_TRANSACTION_CATEGORIES)(
      "installed catalogue selects %s",
      async (category) => {
        const block = await buildJourneyTransactionFault({
          ...input,
          category,
        });
        const { decision } = await classifyFullCatalogueTransactionFixture({
          block,
          predecessor,
          history: [staged.predecessor],
        });
        expect(decision).toMatchObject({
          decision: "fault_detected",
          category,
        });
        const control = await buildJourneyTransactionControl({
          ...input,
          category,
        });
        const healthy = await classifyFullCatalogueTransactionFixture({
          block: control,
          predecessor,
          history: [staged.predecessor],
        });
        expect(healthy.decision).toMatchObject({
          decision: "healthy",
          headerHash: control.headerHash,
        });
      },
    );
    it.each(JOURNEY_FORCED_TRANSACTION_CATEGORIES)(
      "installed catalogue selects wrongful %s",
      async (category) => {
        const orderKey = { transactionId: "52".repeat(32), outputIndex: 0n };
        const block = await buildJourneyForcedTransaction({
          ...input,
          category,
          orderKey,
        });
        const { decision } = await classifyFullCatalogueTransactionFixture({
          block,
          predecessor,
          history: [staged.predecessor],
          forced: {
            transaction: prepareJourneyForcedTransaction(input).transaction,
            orderKey,
          },
        });
        expect(decision).toMatchObject({
          decision: "fault_detected",
          category,
        });
        const control = await buildJourneyForcedTransaction({
          ...input,
          category,
          orderKey,
          honest: true,
        });
        const healthy = await classifyFullCatalogueTransactionFixture({
          block: control,
          predecessor,
          history: [staged.predecessor],
          forced: {
            transaction: prepareJourneyForcedTransaction(input).transaction,
            orderKey,
          },
        });
        expect(healthy.decision).toMatchObject({
          decision: "healthy",
          headerHash: control.headerHash,
        });
      },
    );
    it.each(replayableSources)(
      "installed catalogue selects raw %s",
      async (category) => {
        const block = await buildJourneyTransactionSourceFault({
          ...input,
          category,
        });
        const { decision } = await classifyFullCatalogueTransactionFixture({
          block,
          predecessor,
          history: [staged.predecessor],
          originTransaction: prepareJourneyForcedTransaction(input).transaction,
        });
        expect(decision).toMatchObject({
          decision: "fault_detected",
          category,
        });
        const healthy = await classifyFullCatalogueTransactionFixture({
          block: block.control,
          predecessor,
          history: [staged.predecessor],
        });
        expect(healthy.decision).toMatchObject({
          decision: "healthy",
          headerHash: block.control.headerHash,
        });
      },
    );
  },
);

it.each([0n, 44n])(
  "builds an accepted event-bearing recovery transaction under minFeeA=%s",
  async (minFeeA) => {
    const account = generateEmulatorAccount({ lovelace: 100_000_000n });
    const wallet = walletFromSeed(account.seedPhrase, { network: "Custom" });
    const owner = CML.PrivateKey.from_bech32(wallet.paymentKey)
      .to_public()
      .hash()
      .to_raw_bytes();
    const predecessor = await checkedFixtureBlock(
      await buildCanonicalBlockFixture({
        transactions: [],
        minFeeA,
        minFeeB: 155_381n,
        utxos: [
          {
            key: outRefCbor(0x81, 0n),
            value: encodeMidgardTxOutput({
              address: Buffer.concat([Buffer.from([0x60]), Buffer.from(owner)]),
              value: { lovelace: 100_000_000n, assets: new Map() },
            }),
          },
        ],
      }),
    );
    const block = await buildJourneyTransactionControl({
      predecessor,
      ledgerOwnerSeedPhrase: account.seedPhrase,
      operatorVkey: "82".repeat(28),
      endTime: predecessor.header.endTime + 40_000n,
      blockSlot: predecessor.header.blockSlot + 40n,
    });
    expect(block.replay.trace.verdict).toBe("accepted");
    expect(block.header.totalEventCount).toBe(1n);
    expect(block.view.transaction_preimages).toHaveLength(1);
  },
);

describe("transaction fault fixtures on a predecessor with a Preprod stack's fee schedule", () => {
  const account = generateEmulatorAccount({ lovelace: 100_000_000n });
  const owner = CML.PrivateKey.from_bech32(
    walletFromSeed(account.seedPhrase, { network: "Custom" }).paymentKey,
  )
    .to_public()
    .hash()
    .to_raw_bytes();
  let input: JourneyTransactionInput;
  beforeAll(async () => {
    const predecessor = await checkedFixtureBlock(
      await buildCanonicalBlockFixture({
        transactions: [],
        ...(await stackNodeFeeSchedule()),
        utxos: [
          {
            key: outRefCbor(0x81, 0n),
            value: encodeMidgardTxOutput({
              address: Buffer.concat([Buffer.from([0x60]), Buffer.from(owner)]),
              value: { lovelace: 100_000_000n, assets: new Map() },
            }),
          },
        ],
      }),
    );
    input = {
      predecessor,
      ledgerOwnerSeedPhrase: account.seedPhrase,
      operatorVkey: "82".repeat(28),
      endTime: predecessor.header.endTime + 40_000n,
      blockSlot: predecessor.header.blockSlot + 40n,
    };
  });

  it.each(JOURNEY_TRANSACTION_CATEGORIES)(
    "the installed catalogue proves %s as its own family and finds its control healthy",
    async (category) => {
      const classify = async (
        block: Awaited<ReturnType<typeof buildJourneyTransactionControl>>,
      ) =>
        (
          await classifyFullCatalogueTransactionFixture({
            block,
            predecessor: input.predecessor,
            history: [],
          })
        ).decision;
      expect(
        await classify(
          await buildJourneyTransactionFault({ ...input, category }),
        ),
      ).toMatchObject({ decision: "fault_detected", category });
      expect(
        await classify(
          await buildJourneyTransactionControl({ ...input, category }),
        ),
      ).toMatchObject({ decision: "healthy" });
    },
    120_000,
  );
});
