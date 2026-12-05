import { createHash } from "node:crypto";

import {
  computeMidgardNativeTxId,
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
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

export const h28 = (byte: number): string =>
  byte.toString(16).padStart(2, "0").repeat(28);

export const h32 = (byte: number): string =>
  byte.toString(16).padStart(2, "0").repeat(32);

const encodeNativeDoubleSpendTx = (sharedInput: Buffer, fee: bigint) => {
  const canonical: MidgardNativeTxCanonical = {
    version: MIDGARD_NATIVE_TX_VERSION,
    validity: "TxIsValid",
    body: {
      spendInputsPreimageCbor: encodeCbor([sharedInput]),
      referenceInputsPreimageCbor: encodeCbor([]),
      outputsPreimageCbor: encodeCbor([]),
      fee,
      validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
      validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
      requiredObserversPreimageCbor: encodeCbor([]),
      requiredSignersPreimageCbor: encodeCbor([]),
      mintPreimageCbor: encodeCbor([]),
      scriptIntegrityHash: EMPTY_NULL_ROOT,
      auxiliaryDataHash: EMPTY_NULL_ROOT,
      networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
    },
    witnessSet: {
      addrTxWitsPreimageCbor: encodeCbor([]),
      scriptTxWitsPreimageCbor: encodeCbor([]),
      redeemerTxWitsPreimageCbor: encodeCbor([]),
    },
  };
  const nativeTx = materializeMidgardNativeTxFromCanonical(canonical);
  const canonicalCbor = Buffer.from(encodeMidgardNativeTxCanonical(nativeTx));
  const txId = computeMidgardNativeTxId(nativeTx).toString("hex");
  const proof =
    deriveMidgardNativeTxProofSourceFromCanonicalCbor(canonicalCbor);
  const source: SDK.L2TransactionSource = {
    tx_id: txId,
    source: {
      compact_cbor: proof.compactCbor.toString("hex"),
      witness_set_compact_cbor: proof.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        proof.fieldPreimageLengthsCbor.toString("hex"),
    },
  };
  return {
    txId,
    canonicalCbor,
    sourceValueBytes: Buffer.from(
      Data.to(source, SDK.L2TransactionSource),
      "hex",
    ),
  };
};

export type CanonicalFaultMaterial = {
  readonly header: SDK.Header;
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
  readonly daCommitment: string;
};

export const buildCanonicalDoubleSpendBlock = async (
  ordinal: number,
): Promise<CanonicalFaultMaterial> => {
  const sharedInput = encodeMidgardSpendInputItem({
    txId: Buffer.from(h32(100 + ordinal), "hex"),
    outputIndex: 0,
  });
  const txs = [
    encodeNativeDoubleSpendTx(sharedInput, 1n),
    encodeNativeDoubleSpendTx(sharedInput, 2n),
  ];
  const sortEntries = (entries: SDKDa.DaPayloadEntry[]) =>
    [...entries].sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
  const bufferEntries = (entries: readonly SDKDa.DaPayloadEntry[]) =>
    entries.map(([key, value]) => ({
      key: Buffer.from(key, "hex"),
      value: Buffer.from(value, "hex"),
    }));
  const transactionEntries: SDKDa.DaPayloadEntry[] = txs.map((tx) => [
    tx.txId,
    tx.sourceValueBytes.toString("hex"),
  ]);
  const preimageEntries: SDKDa.DaPayloadEntry[] = txs.map((tx) => [
    tx.txId,
    tx.canonicalCbor.toString("hex"),
  ]);
  const eventToStepEntries: SDKDa.DaPayloadEntry[] = txs.map((tx, index) => [
    Data.to({ L2TransactionEventKey: { tx_id: tx.txId } }, SDK.EventKey),
    Data.to(
      {
        step_index: BigInt(index),
        phase: "L2Transaction",
      },
      SDK.EventToStepValue,
    ),
  ]);
  const [
    transactionsRoot,
    withdrawalsRoot,
    forcedTransactionsRoot,
    depositsRoot,
    transitionTraceRoot,
    eventToStepRoot,
  ] = await Promise.all([
    buildCountedRoot(
      SDK.ROOT_DOMAINS.transactionsV1,
      bufferEntries(transactionEntries),
    ),
    buildCountedRoot(SDK.ROOT_DOMAINS.withdrawals, []),
    buildCountedRoot(SDK.ROOT_DOMAINS.forcedTransactionsV1, []),
    buildCountedRoot(SDK.ROOT_DOMAINS.deposits, []),
    buildCountedRoot(SDK.ROOT_DOMAINS.transitionTrace, []),
    buildCountedRoot(
      SDK.ROOT_DOMAINS.eventToStep,
      bufferEntries(eventToStepEntries),
    ),
  ]);
  const startTime = BigInt(Date.now() - 10_000 + ordinal * 1_000);
  const endTime = startTime + 5_000n;
  const header: SDK.Header = {
    prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: withdrawalsRoot.root,
    forcedTransactionsRoot: forcedTransactionsRoot.root,
    transactionsRoot: transactionsRoot.root,
    depositsRoot: depositsRoot.root,
    transitionTraceRoot: transitionTraceRoot.root,
    eventToStepRoot: eventToStepRoot.root,
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: BigInt(txs.length),
    depositCount: 0n,
    totalEventCount: BigInt(txs.length),
    transitionStepCount: 0n,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    startTime,
    endTime,
    blockSlot: 100n + BigInt(ordinal),
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: h28(90),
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
      transition_trace: [],
      event_to_step: sortEntries(eventToStepEntries),
      transaction_preimages: sortEntries(preimageEntries),
      forced_transaction_preimages: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        withdrawalCount: 0n,
        forcedTransactionCount: 0n,
        l2TransactionCount: BigInt(txs.length),
        depositCount: 0n,
        totalEventCount: BigInt(txs.length),
        transitionStepCount: 0n,
        validationTraceCount: 0n,
      },
    },
  };
  const payloadEnvelopeCbor = Buffer.from(
    await wrapDaPayload(Buffer.from(SDKDa.encodeDaPayload(payload)), {
      mode: "identity",
    }),
  );
  const daCommitment = createHash("sha256")
    .update(payloadEnvelopeCbor)
    .digest("hex");
  return { header, headerHash, payloadEnvelopeCbor, daCommitment };
};
