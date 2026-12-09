/**
 * Deterministic canonical-block fixture for the evidence-source tests.
 *
 * By default it builds a `DaPayload` exactly the way the production node
 * does: the header's `transactions_root` is the counted root over
 * `(tx_id -> Data(L2TransactionSource))` leaves, which is what
 * `encodeTransactionRootValue` (src/block-replay.encoding.ts)
 * commits and what `reconstructDaPayloadV1` re-derives.  The native-compact
 * root mode is a test-only fixture for exercising the proof builder against
 * the on-chain inclusion convention; its root is still derived from the
 * actual compact CBOR leaves produced for each transaction.
 */
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSourceFromCanonicalCbor,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardNativeTxCanonical,
  encodeMidgardSpendInputItem,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  type MidgardNativeTxCanonical,
} from "@al-ft/midgard-core/codec";
import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { h28, h32, h32ForOrdinal } from "@al-ft/midgard-test-support/hex";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildCountedRoot,
  keyValuePhasRootWithCount,
} from "../../src/transition-trace/phas.js";
import { encodeData } from "../../src/transition-trace/reconstruct.transition-trace-reconstruction.js";
import { fixtureBlockSlot } from "../support/emulator/header-fixtures.js";
import { recordFixtureLedger } from "../support/fixture-ledger.js";

export { h28, h32 };

export const outRefCbor = (txIdByte: number, index: bigint): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(h32(txIdByte), "hex"),
    outputIndex: Number(index),
  });

export type FixtureTransactionInput = {
  readonly validity?: MidgardNativeTxCanonical["validity"];
  readonly spendInputs: readonly Buffer[];
  readonly referenceInputs?: readonly Buffer[];
  readonly outputs?: readonly Buffer[];
  readonly requiredObservers?: readonly Buffer[];
  readonly mintPolicyItems?: readonly Buffer[];
  readonly fee: bigint;
  readonly networkId?: bigint;
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  readonly scriptIntegrityHash?: Buffer;
  readonly requiredSigners?: readonly Buffer[];
  readonly scriptWitnesses?: readonly Buffer[];
  readonly redeemerWitnesses?: readonly Buffer[];
  readonly addressWitnesses?: readonly SDK.MidgardAddressWitness[];
};

export type FixtureTransaction = {
  readonly txId: string;
  readonly fee?: bigint;
  readonly canonicalCbor: Buffer;
  readonly compactCbor: Buffer;
  readonly source: SDK.L2TransactionSource;
  readonly sourceValueBytes: Buffer;
};

export const buildFixtureTransaction = ({
  validity = "TxIsValid",
  spendInputs,
  referenceInputs = [],
  outputs = [],
  requiredObservers = [],
  mintPolicyItems = [],
  fee,
  networkId = MIDGARD_NATIVE_NETWORK_ID_NONE,
  validityIntervalStart = MIDGARD_POSIX_TIME_NONE,
  validityIntervalEnd = MIDGARD_POSIX_TIME_NONE,
  addressWitnesses = [],
  scriptIntegrityHash = EMPTY_NULL_ROOT,
  requiredSigners = [],
  scriptWitnesses = [],
  redeemerWitnesses = [],
}: FixtureTransactionInput): FixtureTransaction => {
  const canonical: MidgardNativeTxCanonical = {
    version: MIDGARD_NATIVE_TX_VERSION,
    validity,
    body: {
      spendInputsPreimageCbor: encodeCbor([...spendInputs]),
      referenceInputsPreimageCbor: encodeCbor([...referenceInputs]),
      outputsPreimageCbor: encodeCbor([...outputs]),
      fee,
      validityIntervalStart,
      validityIntervalEnd,
      requiredObserversPreimageCbor: encodeCbor([...requiredObservers]),
      requiredSignersPreimageCbor: encodeCbor([...requiredSigners]),
      mintPreimageCbor: encodeCbor([...mintPolicyItems]),
      scriptIntegrityHash,
      auxiliaryDataHash: EMPTY_NULL_ROOT,
      networkId,
    },
    witnessSet: {
      addrTxWitsPreimageCbor: encodeCbor(
        addressWitnesses.map((witness) =>
          SDKFraudProof.encodeMidgardAddressWitnessCanonical(witness),
        ),
      ),
      scriptTxWitsPreimageCbor: encodeCbor([...scriptWitnesses]),
      redeemerTxWitsPreimageCbor: encodeCbor([...redeemerWitnesses]),
    },
  };
  const full = materializeMidgardNativeTxFromCanonical(canonical);
  return fixtureTransactionFromCanonicalCbor({
    txId: computeMidgardNativeTxId(full).toString("hex"),
    canonicalCbor: encodeMidgardNativeTxCanonical(full),
  });
};

/** Carry an already-encoded canonical transaction into the DA fixture. */
export const fixtureTransactionFromCanonicalCbor = ({
  txId,
  canonicalCbor,
}: {
  readonly txId: string;
  readonly canonicalCbor: Buffer;
}): FixtureTransaction => {
  const proofSource =
    deriveMidgardNativeTxProofSourceFromCanonicalCbor(canonicalCbor);
  const source: SDK.L2TransactionSource = {
    tx_id: txId,
    source: {
      compact_cbor: proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        proofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
  };
  let fee = 0n;
  try {
    fee = decodeMidgardNativeTxFullFromCanonicalCbor(canonicalCbor).body.fee;
  } catch {
    fee = 0n;
  }
  return {
    txId: source.tx_id,
    fee,
    canonicalCbor,
    compactCbor: Buffer.from(proofSource.compactCbor),
    source,
    sourceValueBytes: encodeData(source, SDK.L2TransactionSourceSchema),
  };
};

const sortEntries = (
  entries: readonly SDKDa.DaPayloadEntry[],
): SDKDa.DaPayloadEntry[] =>
  [...entries].sort(([left], [right]) =>
    left < right ? -1 : left > right ? 1 : 0,
  );

export type CanonicalBlockFixture = {
  readonly payload: SDKDa.DaPayload;
  readonly payloadEnvelopeCbor: Buffer;
  readonly header: SDK.Header;
  readonly headerHash: string;
  readonly transactionsRootMode: CanonicalTransactionsRootMode;
  readonly payloadSourceTransactionsRoot: string;
  readonly transactions: readonly FixtureTransaction[];
};

export type CanonicalTransactionsRootMode = "payloadSource" | "nativeCompact";

const bufferEntries = (
  entries: readonly SDKDa.DaPayloadEntry[],
): readonly { readonly key: Buffer; readonly value: Buffer }[] =>
  entries.map(([key, value]) => ({
    key: Buffer.from(key, "hex"),
    value: Buffer.from(value, "hex"),
  }));

/** The counted root over hex `[key, value]` entries. */
export const countedEntriesRoot = async (
  domain: SDK.RootDomain,
  entries: readonly SDKDa.DaPayloadEntry[],
): Promise<string> =>
  (await buildCountedRoot(domain, bufferEntries(entries))).root;

export const buildCanonicalBlockFixture = async ({
  transactions,
  utxos = [],
  startTime = 10n,
  endTime = 20n,
  minFeeA = 0n,
  minFeeB = 0n,
  totalFees,
  transactionsRootMode = "payloadSource",
  prevHeaderHash = h28(90),
  prevUtxosRoot = SDK.EMPTY_MERKLE_TREE_ROOT,
  transitionSteps = [],
  ledgerDescriptor = (entry) =>
    buildCanonicalMidgardLedgerEntryOutputMaterial(entry).descriptorCbor,
}: {
  readonly transactions: readonly FixtureTransaction[];
  readonly utxos?: readonly Readonly<{
    key: Uint8Array;
    value: Uint8Array;
  }>[];
  readonly startTime?: bigint;
  readonly endTime?: bigint;
  readonly minFeeA?: bigint;
  readonly minFeeB?: bigint;
  readonly totalFees?: bigint;
  readonly transactionsRootMode?: CanonicalTransactionsRootMode;
  readonly prevHeaderHash?: string;
  readonly prevUtxosRoot?: string;
  readonly transitionSteps?: readonly SDK.TransitionStep[];
  /**
   * A ledger entry's descriptor. A caller rebuilding one growing ledger passes
   * one `createCanonicalMidgardLedgerDescriptorResolver()` for every build, so
   * an unchanged entry's descriptor is derived once.
   */
  readonly ledgerDescriptor?: (
    entry: Readonly<{ outRef: Uint8Array; outputCbor: Uint8Array }>,
  ) => Buffer;
}): Promise<CanonicalBlockFixture> => {
  const transactionEntries: SDKDa.DaPayloadEntry[] = transactions.map((tx) => [
    tx.txId,
    tx.sourceValueBytes.toString("hex"),
  ]);
  const preimageEntries: SDKDa.DaPayloadEntry[] = transactions.map((tx) => [
    tx.txId,
    tx.canonicalCbor.toString("hex"),
  ]);
  const eventToStepEntries: SDKDa.DaPayloadEntry[] = transactions.map(
    (tx, index) => [
      encodeData(
        { L2TransactionEventKey: { tx_id: tx.txId } } satisfies SDK.EventKey,
        SDK.EventKeySchema,
      ).toString("hex"),
      encodeData(
        {
          step_index: BigInt(index),
          phase: "L2Transaction",
        } satisfies SDK.EventToStepValue,
        SDK.EventToStepValueSchema,
      ).toString("hex"),
    ],
  );
  const validationTraceEntries: SDKDa.DaPayloadEntry[] = transactions.map(
    (tx, index) => [
      encodeData(
        { L2TransactionEventKey: { tx_id: tx.txId } } satisfies SDK.EventKey,
        SDK.EventKeySchema,
      ).toString("hex"),
      encodeData(
        {
          schema_version: 1n,
          machine_version: 1n,
          trace_root: h32ForOrdinal(140 + index),
          step_count: 1n,
          initial_state_hash: h32ForOrdinal(150 + index),
          terminal_state_hash: h32ForOrdinal(160 + index),
          verdict: "Accepted",
          rejection_code_hash: "00".repeat(32),
        } satisfies SDK.ValidationTraceDescriptor,
        SDK.ValidationTraceDescriptorSchema,
      ).toString("hex"),
    ],
  );

  const payloadSourceTransactionsRoot = await buildCountedRoot(
    SDK.ROOT_DOMAINS.transactionsV1,
    bufferEntries(transactionEntries),
  );
  const transactionsRoot =
    transactionsRootMode === "nativeCompact"
      ? await buildCountedRoot(
          SDK.ROOT_DOMAINS.transactionsV1,
          bufferEntries(
            transactions.map((tx) => [tx.txId, tx.compactCbor.toString("hex")]),
          ),
        )
      : payloadSourceTransactionsRoot;
  const emptyRoot = async (domain: SDK.RootDomain) =>
    await buildCountedRoot(domain, []);
  const withdrawalsRoot = await emptyRoot(SDK.ROOT_DOMAINS.withdrawals);
  const forcedTransactionsRoot = await emptyRoot(
    SDK.ROOT_DOMAINS.forcedTransactionsV1,
  );
  const depositsRoot = await emptyRoot(SDK.ROOT_DOMAINS.deposits);
  const transitionTraceEntries: SDKDa.DaPayloadEntry[] = transitionSteps.map(
    (step) => [
      encodeData(step.step_index, Data.Integer()).toString("hex"),
      encodeData(step, SDK.TransitionStepSchema).toString("hex"),
    ],
  );
  const transitionTraceRoot = await buildCountedRoot(
    SDK.ROOT_DOMAINS.transitionTrace,
    bufferEntries(transitionTraceEntries),
  );
  const eventToStepRoot = await buildCountedRoot(
    SDK.ROOT_DOMAINS.eventToStep,
    bufferEntries(eventToStepEntries),
  );
  const utxosRoot = await keyValuePhasRootWithCount(
    utxos.map(({ key, value }) => ({
      key: Buffer.from(key),
      value: ledgerDescriptor({ outRef: key, outputCbor: value }),
    })),
  );

  const counts = {
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: BigInt(transactions.length),
    depositCount: 0n,
    totalEventCount: BigInt(transactions.length),
    transitionStepCount: BigInt(transitionSteps.length),
    validationTraceCount: BigInt(transactions.length),
  };

  recordFixtureLedger(utxosRoot.root, utxos);

  const header: SDK.Header = {
    prevUtxosRoot,
    utxosRoot: utxosRoot.root,
    withdrawalsRoot: withdrawalsRoot.root,
    forcedTransactionsRoot: forcedTransactionsRoot.root,
    transactionsRoot: transactionsRoot.root,
    depositsRoot: depositsRoot.root,
    transitionTraceRoot: transitionTraceRoot.root,
    eventToStepRoot: eventToStepRoot.root,
    ...counts,
    // The header pins the validation-trace pair; the body keeps its traces.
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    startTime,
    endTime,
    blockSlot: fixtureBlockSlot(endTime),
    expectedNetworkId: 0n,
    minFeeA,
    minFeeB,
    totalFees: totalFees ?? transitionSteps.at(-1)?.post_fees_collected ?? 0n,
    prevHeaderHash,
    operatorVkey: h28(91),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload: SDKDa.DaPayload = {
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      withdrawals: [],
      forced_transactions: [],
      transactions: sortEntries(transactionEntries),
      deposits: [],
      transition_trace: sortEntries(transitionTraceEntries),
      event_to_step: sortEntries(eventToStepEntries),
      transaction_preimages: sortEntries(preimageEntries),
      forced_transaction_preimages: [],
      validation_traces: sortEntries(validationTraceEntries),
      validation_trace_witnesses: [],
      counts,
    },
  };
  return {
    payload,
    payloadEnvelopeCbor: await reencodeFixturePayload(payload),
    header,
    headerHash,
    transactionsRootMode,
    payloadSourceTransactionsRoot: payloadSourceTransactionsRoot.root,
    transactions,
  };
};

/** Commit-compatible transition commitments for the supplied L2 source rows. */
export const buildCanonicalL2BlockFixture = async (
  transactions: readonly FixtureTransaction[],
  genesis: SDK.ConfirmedState,
): Promise<CanonicalBlockFixture> => {
  const emptyUtxosRoot = (await keyValuePhasRootWithCount([])).root;
  let runningFees = 0n;
  const transitionSteps: SDK.TransitionStep[] = transactions.map(
    (tx, index) => {
      const preFees = runningFees;
      runningFees += tx.fee ?? 0n;
      return {
        schema_version: 1n,
        step_index: BigInt(index),
        event_key: { L2TransactionEventKey: { tx_id: tx.txId } },
        phase: "L2Transaction",
        pre_utxos_root: index === 0 ? genesis.utxoRoot : emptyUtxosRoot,
        post_utxos_root: emptyUtxosRoot,
        pre_fees_collected: preFees,
        post_fees_collected: runningFees,
      };
    },
  );
  return await buildCanonicalBlockFixture({
    transactions,
    prevHeaderHash: genesis.headerHash,
    prevUtxosRoot: genesis.utxoRoot,
    transitionSteps,
  });
};

export const authenticatedHeaderObservation = <
  Fixture extends Pick<CanonicalBlockFixture, "header" | "headerHash">,
>(
  fixture: Fixture,
  overrides: Partial<SDKFraudProof.AuthenticatedStateQueueHeaderObservation> = {},
): SDKFraudProof.AuthenticatedStateQueueHeaderObservation => ({
  schemaVersion: SDKFraudProof.CANONICAL_EVIDENCE_SOURCE_SCHEMA_VERSION,
  sourceMode: "local_node",
  provenance: {
    trustClass: "authenticated_cardano_l1",
    sourceId: "watcher-local-node",
    grade: "security",
  },
  chainPoint: { slot: 4242n, blockHash: h32(7) },
  confirmationDepth: 30,
  headerHash: fixture.headerHash,
  header: fixture.header,
  ...overrides,
});

/** Re-encodes the fixture payload after an arbitrary block-body mutation. */
export const reencodeFixturePayload = async (
  payload: SDKDa.DaPayload,
): Promise<Buffer> =>
  await wrapDaPayload(SDKDa.encodeDaPayload(payload), { mode: "identity" });
