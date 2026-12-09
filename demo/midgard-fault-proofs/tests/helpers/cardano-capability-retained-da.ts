import {
  computeMidgardNativeTxId,
  computeMidgardNativeTxProofCommitment,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSourceFromCanonicalCbor,
} from "@al-ft/midgard-core/codec";
import {
  computeMidgardForcedTxProofCommitment,
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
  materializeMidgardForcedTxFromCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { fixtureValidationTrace } from "../../../da-committee-node/tests/helpers.validation-trace.js";
import { keyValuePhasRootWithCount } from "../../src/transition-trace/phas.js";
import { countedEntriesRoot } from "./canonical-block-evidence-fixture.js";

const hash28 = (byte: number): string =>
  byte.toString(16).padStart(2, "0").repeat(28);

const encodedEntry = <K, V>({
  key,
  keySchema,
  value,
  valueSchema,
}: {
  readonly key: K;
  readonly keySchema: Parameters<typeof Data.Nullable>[0];
  readonly value: V;
  readonly valueSchema: Parameters<typeof Data.Nullable>[0];
}): SDKDa.DaPayloadEntry => [
  Data.to(key as never, keySchema as never),
  Data.to(value as never, valueSchema as never),
];

const sorted = (
  entries: readonly SDKDa.DaPayloadEntry[],
): SDKDa.DaPayloadEntry[] =>
  [...entries].sort(([left], [right]) =>
    left < right ? -1 : left > right ? 1 : 0,
  );

export type StrictRetainedDaPairFixture = {
  readonly payload: SDKDa.DaPayload;
  readonly payloadEnvelopeCbor: Buffer;
  readonly header: SDK.Header;
  readonly headerHash: string;
  readonly transactionIdHex: string;
  readonly transactionCommitmentHex: string;
  readonly forcedTransactionCommitmentHex: string;
  /** The ledger the header's UTxO roots commit to; the payload does not carry it. */
  readonly ledger: readonly SDKDa.DaPayloadEntry[];
};

export const buildStrictRetainedDaPairFixture = async ({
  canonicalTransactionCbor,
  resolvedReferenceUtxos,
  withForcedTwin = true,
}: {
  readonly canonicalTransactionCbor: Uint8Array;
  readonly resolvedReferenceUtxos?: readonly SDKDa.DaPayloadEntry[];
  /**
   * Also commit the transaction as a valid forced transaction ahead of the
   * normal one. A block replayed in order cannot apply one transaction twice,
   * so a fixture that must replay as a ledger sequence leaves it out.
   */
  readonly withForcedTwin?: boolean;
}): Promise<StrictRetainedDaPairFixture> => {
  const canonicalCbor = Buffer.from(canonicalTransactionCbor);
  const transaction = decodeMidgardNativeTxFullFromCanonicalCbor(canonicalCbor);
  const transactionIdHex =
    computeMidgardNativeTxId(transaction).toString("hex");
  const proofSource =
    deriveMidgardNativeTxProofSourceFromCanonicalCbor(canonicalCbor);
  const transactionCommitmentHex =
    computeMidgardNativeTxProofCommitment(proofSource).toString("hex");
  const source: SDK.L2TransactionSource = {
    tx_id: transactionIdHex,
    source: {
      compact_cbor: proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        proofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
  };
  const forcedOrder: SDK.OutputReference = {
    transactionId: transactionIdHex,
    outputIndex: 0n,
  };
  const forcedOrderIdHex = Data.to(forcedOrder, SDK.OutputReference);
  const forced = materializeMidgardForcedTxFromCanonical(transaction);
  const forcedProofSource = deriveMidgardForcedTxProofSource(forced);
  const forcedSource: SDK.ForcedInclusionTxV1 = {
    tx_id: transactionIdHex,
    submitted_source: {
      compact_cbor: forcedProofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        forcedProofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        forcedProofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
    verdict: "ForcedTxValid",
  };
  const forcedEventKey: SDK.EventKey = {
    ForcedTransactionEventKey: {
      tx_order_id: forcedOrder,
    },
  };
  const normalEventKey: SDK.EventKey = {
    L2TransactionEventKey: {
      tx_id: transactionIdHex,
    },
  };
  const utxos = sorted(resolvedReferenceUtxos ?? []);
  const utxoRoot = await keyValuePhasRootWithCount(
    utxos.map(([outRefHex, outputHex]) => ({
      key: Buffer.from(outRefHex, "hex"),
      value: buildCanonicalMidgardLedgerEntryOutputMaterial({
        outRef: Buffer.from(outRefHex, "hex"),
        outputCbor: Buffer.from(outputHex, "hex"),
      }).descriptorCbor,
    })),
  );
  const txFee = transaction.body.fee;
  const steps: readonly SDK.TransitionStep[] = [
    ...(withForcedTwin
      ? [
          {
            schema_version: 1n,
            step_index: 0n,
            event_key: forcedEventKey,
            phase: "ForcedTransaction",
            pre_utxos_root: utxoRoot.root,
            post_utxos_root: utxoRoot.root,
            pre_fees_collected: 0n,
            post_fees_collected: txFee,
          } satisfies SDK.TransitionStep,
        ]
      : []),
    {
      schema_version: 1n,
      step_index: withForcedTwin ? 1n : 0n,
      event_key: normalEventKey,
      phase: "L2Transaction",
      pre_utxos_root: utxoRoot.root,
      post_utxos_root: utxoRoot.root,
      pre_fees_collected: withForcedTwin ? txFee : 0n,
      post_fees_collected: withForcedTwin ? txFee + txFee : txFee,
    },
  ];
  const forcedTransactions = (withForcedTwin ? [forcedOrder] : []).map((key) =>
    encodedEntry({
      key,
      keySchema: SDK.OutputReference as never,
      value: forcedSource,
      valueSchema: SDK.ForcedInclusionTxV1Schema,
    }),
  );
  const transactions: SDKDa.DaPayloadEntry[] = [
    [transactionIdHex, Data.to(source as never, SDK.L2TransactionSourceSchema)],
  ];
  const transitionTrace = steps.map(
    (step): SDKDa.DaPayloadEntry =>
      encodedEntry({
        key: step.step_index,
        keySchema: Data.Integer() as never,
        value: step,
        valueSchema: SDK.TransitionStepSchema,
      }),
  );
  const normalStepIndex = withForcedTwin ? 1n : 0n;
  const eventToStep: readonly SDKDa.DaPayloadEntry[] = [
    ...(withForcedTwin
      ? [
          encodedEntry({
            key: forcedEventKey,
            keySchema: SDK.EventKeySchema,
            value: {
              step_index: 0n,
              phase: "ForcedTransaction",
            } satisfies SDK.EventToStepValue,
            valueSchema: SDK.EventToStepValueSchema,
          }),
        ]
      : []),
    encodedEntry({
      key: normalEventKey,
      keySchema: SDK.EventKeySchema,
      value: {
        step_index: normalStepIndex,
        phase: "L2Transaction",
      } satisfies SDK.EventToStepValue,
      valueSchema: SDK.EventToStepValueSchema,
    }),
  ];
  const validationTraceMembers = [
    ...(withForcedTwin
      ? [fixtureValidationTrace(forcedEventKey, transactionIdHex)]
      : []),
    fixtureValidationTrace(normalEventKey, transactionIdHex),
  ];
  const validationTraces = validationTraceMembers.map(({ entry }) => entry);
  const roots = {
    withdrawals: await countedEntriesRoot(SDK.ROOT_DOMAINS.withdrawals, []),
    forcedTransactions: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      forcedTransactions,
    ),
    transactions: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      transactions,
    ),
    deposits: await countedEntriesRoot(SDK.ROOT_DOMAINS.deposits, []),
    transitionTrace: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      transitionTrace,
    ),
    eventToStep: await countedEntriesRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      eventToStep,
    ),
  };
  const counts: SDKDa.DaPayloadCounts = {
    withdrawalCount: 0n,
    forcedTransactionCount: withForcedTwin ? 1n : 0n,
    l2TransactionCount: 1n,
    depositCount: 0n,
    totalEventCount: withForcedTwin ? 2n : 1n,
    transitionStepCount: withForcedTwin ? 2n : 1n,
    validationTraceCount: withForcedTwin ? 2n : 1n,
  };
  const header: SDK.Header = {
    prevUtxosRoot: utxoRoot.root,
    utxosRoot: utxoRoot.root,
    withdrawalsRoot: roots.withdrawals,
    forcedTransactionsRoot: roots.forcedTransactions,
    transactionsRoot: roots.transactions,
    depositsRoot: roots.deposits,
    transitionTraceRoot: roots.transitionTrace,
    eventToStepRoot: roots.eventToStep,
    ...counts,
    // The header pins the validation-trace pair to the empty tree; the body
    // keeps the built members and their count.
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    startTime: 0n,
    endTime: 1n,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: steps.at(-1)?.post_fees_collected ?? 0n,
    prevHeaderHash: hash28(0xe0),
    operatorVkey: hash28(0xe1),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload: SDKDa.DaPayload = {
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      withdrawals: [],
      forced_transactions: sorted(forcedTransactions),
      transactions: sorted(transactions),
      transaction_preimages: [
        [transactionIdHex, canonicalCbor.toString("hex")],
      ],
      forced_transaction_preimages: withForcedTwin
        ? [
            [
              forcedOrderIdHex,
              encodeMidgardForcedTxCanonical(forced).toString("hex"),
            ],
          ]
        : [],
      deposits: [],
      transition_trace: sorted(transitionTrace),
      event_to_step: sorted(eventToStep),
      validation_traces: sorted(validationTraces),
      validation_trace_witnesses: [],
      counts,
    },
  };
  return {
    payload,
    payloadEnvelopeCbor: await wrapDaPayload(SDKDa.encodeDaPayload(payload), {
      mode: "identity",
    }),
    header,
    headerHash,
    transactionIdHex,
    transactionCommitmentHex,
    forcedTransactionCommitmentHex:
      computeMidgardForcedTxProofCommitment(forcedProofSource).toString("hex"),
    ledger: utxos,
  };
};
