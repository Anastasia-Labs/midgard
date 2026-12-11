import { Proof as MpfProof } from "@aiken-lang/merkle-patricia-forestry";
import { computeMidgardForcedTxProofCommitment } from "@al-ft/midgard-core/codec/forced";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  daBlockEnvelope,
  type DaBlockTransaction,
  daBlockTransactionLeaf,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  detectAuthenticatedFieldPreimageLengthEvidence,
  inDomainFieldPreimageLengthEvidence,
} from "../src/field-preimage-length-mismatch/evidence.js";
import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import type { TransitionTraceReconstruction } from "../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { recordFixtureLedger } from "./support/fixture-ledger.js";
import {
  canonicalPreimageByCommitment,
  encodedEntry,
  sorted,
  traceEntry,
  utxoRootWithDescriptors,
} from "./transition-trace-challenger.native-material.js";

type PayloadFixtureInput = {
  readonly prevHeaderHash?: string;
  readonly prevUtxosRoot?: string;
  readonly totalFees?: bigint;
  readonly validationDescriptors?: readonly SDKDa.DaPayloadEntry[];
  readonly utxos?: readonly SDKDa.DaPayloadEntry[];
  readonly withdrawals?: readonly SDKDa.DaPayloadEntry[];
  readonly forcedTransactions?: readonly SDKDa.DaPayloadEntry[];
  readonly transactions?: readonly DaBlockTransaction[];
  readonly deposits?: readonly SDKDa.DaPayloadEntry[];
  readonly steps?: readonly SDK.TransitionStep[];
  readonly transitionTraceEntries?: readonly SDKDa.DaPayloadEntry[];
  readonly eventToStep?: readonly SDKDa.DaPayloadEntry[];
};

export const buildPayloadFixture = async ({
  prevHeaderHash = h28(90),
  prevUtxosRoot = SDK.EMPTY_MERKLE_TREE_ROOT,
  totalFees,
  validationDescriptors,
  utxos = [],
  withdrawals = [],
  forcedTransactions = [],
  transactions = [],
  deposits = [],
  steps = [],
  transitionTraceEntries = steps.map(traceEntry),
  eventToStep = [],
}: PayloadFixtureInput): Promise<{
  readonly block: DaBlock;
  readonly payloadEnvelopeCbor: Buffer;
  readonly view: SDKDa.DaBlockView;
  readonly header: SDK.Header;
  readonly headerHash: string;
}> => {
  const transactionLeaves = transactions.map(
    ({ id, tx }): SDKDa.DaPayloadEntry => [id, daBlockTransactionLeaf(tx)],
  );
  const forcedTransactionPreimages = forcedTransactions.map(
    ([key, value], index): SDKDa.DaPayloadEntry => {
      const forced = Data.from(
        value,
        SDK.ForcedInclusionTxV1,
      ) as SDK.ForcedInclusionTxV1;
      const preimage = canonicalPreimageByCommitment.get(
        computeMidgardForcedTxProofCommitment({
          compactCbor: Buffer.from(forced.submitted_source.compact_cbor, "hex"),
          witnessSetCompactCbor: Buffer.from(
            forced.submitted_source.witness_set_compact_cbor,
            "hex",
          ),
          fieldPreimageLengthsCbor: Buffer.from(
            forced.submitted_source.field_preimage_lengths_cbor,
            "hex",
          ),
        }).toString("hex"),
      );
      if (preimage === undefined) {
        throw new Error(
          `missing forced transaction preimage ${index.toString()}`,
        );
      }
      return [key, preimage.toString("hex")];
    },
  );
  const validationEventKeys: SDK.EventKey[] = [
    ...forcedTransactions.map(([key]) => ({
      ForcedTransactionEventKey: {
        tx_order_id: Data.from(key, SDK.OutputReference),
      },
    })),
    ...transactions.map(({ id }) => ({
      L2TransactionEventKey: { tx_id: id },
    })),
  ];
  const validationTraces =
    validationDescriptors ??
    validationEventKeys.map(
      (eventKey, index): SDKDa.DaPayloadEntry =>
        encodedEntry({
          key: eventKey,
          keySchema: SDK.EventKeySchema,
          value: {
            schema_version: 1n,
            machine_version: 1n,
            trace_root: h32(140 + index),
            step_count: 1n,
            initial_state_hash: h32(150 + index),
            terminal_state_hash: h32(160 + index),
            verdict: "Accepted",
            rejection_code_hash: "00".repeat(32),
          } satisfies SDK.ValidationTraceDescriptor,
          valueSchema: SDK.ValidationTraceDescriptorSchema,
        }),
    );
  const utxoRoot = await utxoRootWithDescriptors(utxos);
  const roots = {
    withdrawals: await buildCountedRoot(
      SDK.ROOT_DOMAINS.withdrawals,
      withdrawals.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
    forcedTransactions: await buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      forcedTransactions.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
    transactions: await buildCountedRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      transactionLeaves.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
    deposits: await buildCountedRoot(
      SDK.ROOT_DOMAINS.deposits,
      deposits.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
    transitionTrace: await buildCountedRoot(
      SDK.ROOT_DOMAINS.transitionTrace,
      transitionTraceEntries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
    eventToStep: await buildCountedRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      eventToStep.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    ),
  };
  const counts = {
    withdrawalCount: BigInt(withdrawals.length),
    forcedTransactionCount: BigInt(forcedTransactions.length),
    l2TransactionCount: BigInt(transactions.length),
    depositCount: BigInt(deposits.length),
    totalEventCount:
      BigInt(withdrawals.length) +
      BigInt(forcedTransactions.length) +
      BigInt(transactions.length) +
      BigInt(deposits.length),
    transitionStepCount: BigInt(transitionTraceEntries.length),
    validationTraceCount: BigInt(validationTraces.length),
  };
  recordFixtureLedger(utxoRoot.root, utxos);
  const header: SDK.Header = {
    prevUtxosRoot,
    utxosRoot: utxoRoot.root,
    withdrawalsRoot: roots.withdrawals.root,
    forcedTransactionsRoot: roots.forcedTransactions.root,
    transactionsRoot: roots.transactions.root,
    depositsRoot: roots.deposits.root,
    transitionTraceRoot: roots.transitionTrace.root,
    eventToStepRoot: roots.eventToStep.root,
    ...counts,
    // The header pins the validation-trace pair; the body keeps its traces.
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    startTime: 10n,
    endTime: 20n,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    totalFees: totalFees ?? steps.at(-1)?.post_fees_collected ?? 0n,
    prevHeaderHash,
    operatorVkey: h28(91),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const forcedTx = new Map(forcedTransactionPreimages);
  const block: DaBlock = {
    header,
    transactions: [...transactions].sort(({ id: left }, { id: right }) =>
      left < right ? -1 : left > right ? 1 : 0,
    ),
    withdrawals: sorted(withdrawals),
    deposits: sorted(deposits),
    forcedTransactions: sorted(forcedTransactions).map(([key, value]) => ({
      key,
      value,
      tx: forcedTx.get(key)!,
    })),
    transitionTrace: sorted(transitionTraceEntries),
    eventToStep: sorted(eventToStep),
    validationTraces: sorted(validationTraces),
  };
  const payloadEnvelopeCbor = await daBlockEnvelope(block);
  return {
    block,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
    header,
    headerHash,
  };
};

/** What the reading helpers below take of a fixture: its bytes and header. */
type PayloadFixtureBytes = Pick<
  Awaited<ReturnType<typeof buildPayloadFixture>>,
  "payloadEnvelopeCbor" | "header" | "headerHash"
>;

export const reconstruct = async (
  fixture: PayloadFixtureBytes,
): Promise<TransitionTraceReconstruction> =>
  await reconstructDaPayload({
    payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
    expectedHeaderHash: fixture.headerHash,
    committedHeader: fixture.header,
  });

export const authenticatedObservation = (
  fixture: PayloadFixtureBytes,
): SDKFraudProof.AuthenticatedStateQueueHeaderObservation => ({
  schemaVersion: SDKFraudProof.CANONICAL_EVIDENCE_SOURCE_SCHEMA_VERSION,
  sourceMode: "local_node",
  provenance: {
    trustClass: "authenticated_cardano_l1",
    sourceId: "local-kupmios",
    grade: "security",
  },
  chainPoint: { slot: 42n, blockHash: h32(42) },
  confirmationDepth: 30,
  headerHash: fixture.headerHash,
  header: fixture.header,
});

export const retainedSource = (fixture: PayloadFixtureBytes) => ({
  sourceId: "public-da",
  fetchPayloadByHeaderHash: async () => ({
    ok: true as const,
    provenance: {
      trustClass: "public_or_permissionless_da" as const,
      sourceId: "public-da/peer-1",
      grade: "security" as const,
    },
    sourceId: "public-da",
    sourcePeerId: "peer-1",
    payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
    attempts: [],
  }),
});

/** Detects the fixture's field-length finding, refusing one outside the layout. */
export const detectInDomainFieldPreimageLength = async (
  fixture: PayloadFixtureBytes,
) => {
  const evidence = await detectAuthenticatedFieldPreimageLengthEvidence({
    observation: authenticatedObservation(fixture),
    sources: [retainedSource(fixture)],
  });
  if (!inDomainFieldPreimageLengthEvidence(evidence))
    throw new Error("expected an in-domain field-length finding");
  return evidence;
};

export const forcedEventKey = (id: SDK.OutputReference): SDK.EventKey => ({
  ForcedTransactionEventKey: { tx_order_id: id },
});

export const depositEventKey = (id: SDK.OutputReference): SDK.EventKey => ({
  DepositEventKey: { deposit_id: id },
});

export const withdrawalEventKey = (id: SDK.OutputReference): SDK.EventKey => ({
  WithdrawalEventKey: { withdrawal_id: id },
});

export const sdkProof = (proof: MpfProof): SDK.Proof =>
  Data.from(proof.toCBOR().toString("hex"), SDK.Proof) as SDK.Proof;

export type L2ReplayFixture = {
  readonly reconstruction: TransitionTraceReconstruction;
  readonly evidence: {
    readonly stepIndex: bigint;
    readonly spentUtxos: readonly SDKFraudProof.LedgerDeleteWitness[];
    readonly producedUtxos: readonly SDKFraudProof.LedgerInsertWitness[];
  };
  readonly replayedPostRoot: string;
};
