import {
  decodeMidgardNativeTxFullFromCanonicalCbor,
  encodeMidgardForcedTxCanonical,
  submittedForcedTransactionFromNative,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  committedDepositKeyBytes,
  committedDepositValueBytes,
  committedWithdrawalKeyBytes,
  committedWithdrawalValueBytes,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  deriveTxOrderMaterial,
  type EventHistoryPayload,
} from "@al-ft/midgard-sdk/users";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { LedgerEntry } from "../../src/ledger-at.js";
import type { BlockReplayMaterial } from "../../src/replayed-ledger.js";
import { forcedVerdictForRejection } from "../../src/workflow/forced-rejection-reason.js";
import { buildCanonicalBlockFixture } from "../helpers/canonical-block-evidence-fixture.js";
import { outRef } from "../helpers/event-ledger-seeded-blocks.js";
import {
  CHRONOLOGY_OWNER_KEY_HASH,
  CHRONOLOGY_SEED_VALUE,
  chronologyDeposit,
  chronologyDepositEntry,
  signChronologyWithdrawal,
  signedChronologyTransaction,
} from "../helpers/input-existence-chronology-seed.js";
import { oracleLedgerRoot } from "./ledger-root-oracle.js";

export const blockTimeMs = 1_750_000_000_999;

/** Commit the expected ledger after each step independently of native replay. */
export const buildReplayPair = async ({
  prior,
  steps,
  ...source
}: Pick<
  Parameters<typeof buildCanonicalBlockFixture>[0],
  "l1" | "transactions" | "minFeeB"
> & {
  prior: LedgerEntry[];
  steps: [SDK.TransitionPhase, SDK.EventKey, LedgerEntry[]][];
}) => {
  const utxos = (entries: LedgerEntry[]) =>
    entries.map(({ outRef: key, output: value }) => ({ key, value }));
  const predecessor = await buildCanonicalBlockFixture({
    transactions: [],
    utxos: utxos(prior),
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    endTime: BigInt(blockTimeMs - 60_000),
  });
  const expected = steps.at(-1)![2];
  const roots = [
    predecessor.header.utxosRoot,
    ...(await Promise.all(
      steps.map(([, , entries]) => oracleLedgerRoot(entries)),
    )),
  ];
  const block = await buildCanonicalBlockFixture({
    ...source,
    prevHeaderHash: predecessor.headerHash,
    prevUtxosRoot: predecessor.header.utxosRoot,
    utxos: utxos(expected),
    startTime: predecessor.header.endTime,
    endTime: BigInt(blockTimeMs),
    transitionSteps: steps.map(([phase, event_key], index) => ({
      schema_version: 1n,
      step_index: BigInt(index),
      event_key,
      phase,
      pre_utxos_root: roots[index]!,
      post_utxos_root: roots[index + 1]!,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    })),
  });
  return { block, predecessor, expected };
};

const mixedScenarios = [
  "accepted forced order followed by a spend of its output",
  "rejected forced order followed by a spend of its second input",
  "wrong forced rejection index",
  "wrong deposit",
  "fabricated deposit",
  "fabricated withdrawal",
  "invalid withdrawal signature",
  "withdrawal with map keys of different lengths",
  "unconfirmed order",
] as const;
type MixedScenario = (typeof mixedScenarios)[number];
export const isMixed = (name: string): name is MixedScenario =>
  mixedScenarios.some((scenario) => scenario === name);

/** The withdrawal removes input 0. The order can spend input 1 alone or
 * correctly reject a spend of both. In either case a normal payment spends
 * what remains and a new L1 deposit closes the block. */
export const mixedReplayBlock = async (scenario: MixedScenario) => {
  const first = chronologyDeposit(81);
  const withdrawn = chronologyDepositEntry(first);
  const retained = chronologyDepositEntry(chronologyDeposit(82));
  const prior = [withdrawn, retained];
  const body: SDK.WithdrawalBody = {
    l2_outref: first.event.id,
    l2_owner: CHRONOLOGY_OWNER_KEY_HASH,
    l2_value: new Map([["", new Map([["", CHRONOLOGY_SEED_VALUE]])]]),
    l1_address: first.event.info.l2_address,
    // The payload hash commits to L1's pair order, which is by key bytes.
    // Canonical CBOR would put the shorter key first.
    l1_datum:
      scenario === "withdrawal with map keys of different lengths"
        ? {
            InlineDatum: {
              data: new Map([
                ["aabb", 1n],
                ["bb", 2n],
              ]),
            },
          }
        : "NoDatum",
  };
  const otherAddress: SDK.AddressData = {
    paymentCredential: { PublicKeyCredential: ["b2".repeat(28)] },
    stakeCredential: null,
  };
  const otherPayout = { ...body, l1_address: otherAddress };
  const withdrawal: SDK.WithdrawalEvent = {
    id: { transactionId: "a1".repeat(32), outputIndex: 0n },
    info: {
      body,
      signature: signChronologyWithdrawal(
        scenario === "invalid withdrawal signature" ? otherPayout : body,
      ),
      validity: "WithdrawalIsValid",
    },
  };
  const deposit = chronologyDeposit(84);
  const inserted = chronologyDepositEntry(deposit);
  // Fabrication changes only the authenticated L1 recipient. The
  // follower still agrees with DA and both payout signatures are valid.
  const originalWithdrawal =
    scenario === "fabricated withdrawal"
      ? {
          ...withdrawal,
          info: {
            ...withdrawal.info,
            body: otherPayout,
            signature: signChronologyWithdrawal(otherPayout),
          },
        }
      : withdrawal;
  const originalDeposit =
    scenario === "fabricated deposit"
      ? {
          ...deposit.event,
          info: { ...deposit.event.info, l2_address: otherAddress },
        }
      : deposit.event;
  const historyOrders: { payload: EventHistoryPayload; lovelace: bigint }[] = [
    {
      payload: {
        WithdrawalPayload: {
          event: originalWithdrawal,
          refund_address: body.l1_address,
          refund_datum: "NoDatum",
        },
      },
      lovelace: 3_000_000n,
    },
    {
      payload: { DepositPayload: { event: originalDeposit } },
      // Only the original value on L1 differs. The follower and DA agree.
      lovelace:
        deposit.originalAssets.lovelace +
        (scenario === "wrong deposit" ? 1n : 0n),
    },
  ];

  const wrongIndex = scenario === "wrong forced rejection index";
  const rejected =
    scenario ===
      "rejected forced order followed by a spend of its second input" ||
    wrongIndex;
  const inputs = rejected ? prior : [retained];
  const transaction = signedChronologyTransaction({
    networkId: 0n,
    fee: 0n,
    spendInputs: inputs.map(({ outRef }) => outRef),
    outputs: inputs.map(({ output }) => output),
  });
  const orderKey = { transactionId: "a2".repeat(32), outputIndex: 0n };
  const forced = submittedForcedTransactionFromNative(
    decodeMidgardNativeTxFullFromCanonicalCbor(transaction.canonicalCbor),
  );
  const bytes = encodeMidgardForcedTxCanonical(forced);
  const submitted = deriveTxOrderMaterial({
    submittedTxCbor: bytes,
    owner: Buffer.from(CHRONOLOGY_OWNER_KEY_HASH, "hex"),
  });
  const reason = {
    InputNotFound: { source_kind: 0n, input_index: wrongIndex ? 1n : 0n },
  };
  const leaf: SDK.ForcedInclusionTxV1 = {
    tx_id: submitted.transactionId,
    submitted_source: submitted.submitted_source,
    verdict: rejected ? { ForcedTxInvalid: { reason } } : "ForcedTxValid",
  };
  const available = rejected
    ? retained
    : { outRef: outRef(transaction.txId), output: retained.output };
  const normal = signedChronologyTransaction({
    networkId: 0n,
    fee: 0n,
    spendInputs: [available.outRef],
    outputs: [available.output],
  });
  const paid = { outRef: outRef(normal.txId), output: available.output };
  const withdrawalKey = committedWithdrawalKeyBytes(withdrawal.id);
  const depositKey = committedDepositKeyBytes(deposit.event.id);
  const forcedKey = Data.to(orderKey, SDK.OutputReference);
  const { block, predecessor, expected } = await buildReplayPair({
    prior,
    transactions: [normal],
    steps: [
      [
        "Withdrawal",
        { WithdrawalEventKey: { withdrawal_id: withdrawal.id } },
        [retained],
      ],
      [
        "ForcedTransaction",
        { ForcedTransactionEventKey: { tx_order_id: orderKey } },
        [available],
      ],
      [
        "L2Transaction",
        { L2TransactionEventKey: { tx_id: normal.txId } },
        [paid],
      ],
      [
        "Deposit",
        { DepositEventKey: { deposit_id: deposit.event.id } },
        [paid, inserted],
      ],
    ],
    l1: {
      withdrawals: [
        [withdrawalKey, committedWithdrawalValueBytes(withdrawal.info)],
      ],
      forcedTransactions: [
        {
          key: forcedKey,
          value: Data.to(leaf, SDK.ForcedInclusionTxV1),
          tx: bytes.toString("hex"),
        },
      ],
      deposits: [[depositKey, committedDepositValueBytes(deposit.event.info)]],
    },
  });

  // The follower projects the signed fixtures independently of the DA view.
  const material: BlockReplayMaterial = {
    blockTimeMs,
    replayUserEvent: ({ source }) => {
      if (source[0] === withdrawalKey)
        return Effect.succeed([
          { key: withdrawn.outRef.toString("hex"), output: null },
        ]);
      if (source[0] === depositKey)
        return Effect.succeed([
          { key: inserted.outRef.toString("hex"), output: inserted.output },
        ]);
      return Effect.die("unknown user event");
    },
    verifyForcedSource: ({ source, canonicalTransactionCbor, rejection }) =>
      Effect.sync(() => {
        const verdict = rejection
          ? forcedVerdictForRejection(rejection)
          : "ForcedTxValid";
        if (
          scenario === "unconfirmed order" ||
          source[0] !== forcedKey ||
          !bytes.equals(canonicalTransactionCbor) ||
          source[1] !== Data.to({ ...leaf, verdict }, SDK.ForcedInclusionTxV1)
        )
          throw new Error("Follower cannot confirm this order");
      }),
  };
  return {
    fixture: { block, predecessor, transaction, orderKey, historyOrders },
    prior,
    expected,
    material,
  };
};
