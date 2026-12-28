/**
 * Deterministic canonical-block fixture for the evidence-source tests.
 *
 * By default its header commits the block the way the production node does:
 * `transactions_root` is the counted root over the leaves each transaction's
 * bytes derive (`daBlockTransactionLeaf`), which is what
 * `encodeTransactionRootValue` (src/block-replay.encoding.ts) commits and what
 * `reconstructDaPayload` re-derives. The native-compact root mode is a
 * test-only fixture for exercising the proof builder against the on-chain
 * inclusion convention; its root is still derived from the actual compact CBOR
 * leaves produced for each transaction.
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
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  type DaBlock,
  type DaBlockEntry,
  daBlockEnvelope,
  type DaBlockTransaction,
  daBlockTransactionLeaf,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { h28, h32 } from "@al-ft/midgard-test-support/hex";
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

const byKey = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

const sortEntries = (entries: readonly DaBlockEntry[]): DaBlockEntry[] =>
  [...entries].sort(([left], [right]) => byKey(left, right));

export type CanonicalBlockFixture = {
  readonly block: DaBlock;
  readonly view: SDKDa.DaBlockView;
  readonly payloadEnvelopeCbor: Buffer;
  readonly header: SDK.Header;
  readonly protocolFees: SDK.ProtocolFees;
  readonly headerHash: string;
  readonly transactionsRootMode: CanonicalTransactionsRootMode;
  readonly payloadSourceTransactionsRoot: string;
  readonly transactions: readonly FixtureTransaction[];
};

export type CanonicalTransactionsRootMode = "payloadSource" | "nativeCompact";

const bufferEntries = (
  entries: readonly DaBlockEntry[],
): readonly { readonly key: Buffer; readonly value: Buffer }[] =>
  entries.map(([key, value]) => ({
    key: Buffer.from(key, "hex"),
    value: Buffer.from(value, "hex"),
  }));

/** The counted root over hex `[key, value]` entries. */
export const countedEntriesRoot = async (
  domain: SDK.RootDomain,
  entries: readonly DaBlockEntry[],
): Promise<string> =>
  (await buildCountedRoot(domain, bufferEntries(entries))).root;

export const buildCanonicalBlockFixture = async ({
  transactions,
  l1,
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
  /** Mixed blocks use the supplied transition order for all event indices. */
  readonly l1?: Pick<
    DaBlock,
    "deposits" | "withdrawals" | "forcedTransactions"
  >;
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
  const blockTransactions: DaBlockTransaction[] = transactions
    .map((tx) => ({ id: tx.txId, tx: tx.canonicalCbor.toString("hex") }))
    .sort((left, right) => byKey(left.id, right.id));
  const transactionLeaves: DaBlockEntry[] = blockTransactions.map(
    ({ id, tx }) => [id, daBlockTransactionLeaf(tx)],
  );
  const events = l1
    ? transitionSteps
    : transactions.map((tx, index) => ({
        event_key: { L2TransactionEventKey: { tx_id: tx.txId } },
        step_index: BigInt(index),
        phase: "L2Transaction" as const,
      }));
  const eventToStepEntries: DaBlockEntry[] = events.map(
    ({ event_key, step_index, phase }) => [
      encodeData(event_key, SDK.EventKeySchema).toString("hex"),
      encodeData({ step_index, phase }, SDK.EventToStepValueSchema).toString(
        "hex",
      ),
    ],
  );
  const payloadSourceTransactionsRoot = await buildCountedRoot(
    SDK.ROOT_DOMAINS.transactionsV1,
    bufferEntries(transactionLeaves),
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
  const { deposits = [], withdrawals = [], forcedTransactions = [] } = l1 ?? {};
  const withdrawalsRoot = await countedEntriesRoot(
    SDK.ROOT_DOMAINS.withdrawals,
    withdrawals,
  );
  const forcedTransactionsRoot = await countedEntriesRoot(
    SDK.ROOT_DOMAINS.forcedTransactionsV1,
    forcedTransactions.map(({ key, value }) => [key, value]),
  );
  const depositsRoot = await countedEntriesRoot(
    SDK.ROOT_DOMAINS.deposits,
    deposits,
  );
  const transitionTraceEntries: DaBlockEntry[] = transitionSteps.map((step) => [
    encodeData(step.step_index, Data.Integer()).toString("hex"),
    encodeData(step, SDK.TransitionStepSchema).toString("hex"),
  ]);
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
    withdrawalCount: BigInt(withdrawals.length),
    forcedTransactionCount: BigInt(forcedTransactions.length),
    l2TransactionCount: BigInt(transactions.length),
    depositCount: BigInt(deposits.length),
    totalEventCount: BigInt(
      transactions.length +
        withdrawals.length +
        forcedTransactions.length +
        deposits.length,
    ),
    transitionStepCount: BigInt(transitionSteps.length),
  };

  recordFixtureLedger(utxosRoot.root, utxos);

  const header: SDK.Header = {
    prevUtxosRoot,
    utxosRoot: utxosRoot.root,
    withdrawalsRoot,
    forcedTransactionsRoot,
    transactionsRoot: transactionsRoot.root,
    depositsRoot,
    transitionTraceRoot: transitionTraceRoot.root,
    eventToStepRoot: eventToStepRoot.root,
    ...counts,
    // The header pins the validation-trace pair to the empty tree.
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    startTime,
    endTime,
    blockSlot: fixtureBlockSlot(endTime),
    totalFees: totalFees ?? transitionSteps.at(-1)?.post_fees_collected ?? 0n,
    prevHeaderHash,
    operatorVkey: h28(91),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const block: DaBlock = {
    header,
    ...l1,
    transactions: blockTransactions,
    transitionTrace: sortEntries(transitionTraceEntries),
    eventToStep: sortEntries(eventToStepEntries),
  };
  const payloadEnvelopeCbor = await daBlockEnvelope(block);
  return {
    block,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
    payloadEnvelopeCbor,
    header,
    headerHash,
    protocolFees: { minFeeA, minFeeB },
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
  Fixture extends Pick<CanonicalBlockFixture, "header" | "headerHash"> &
    Partial<Pick<CanonicalBlockFixture, "protocolFees">>,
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
  protocolFees: fixture.protocolFees ?? { minFeeA: 0n, minFeeB: 0n },
  ...overrides,
});
