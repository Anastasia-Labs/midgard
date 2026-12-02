import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  deriveMidgardNativeTxProofSource,
  encodeMidgardSpendInputItem,
  type MidgardNativeTxFull,
  type MidgardNativeTxProofSource,
  verifyMidgardNativeTxProofSource,
} from "@al-ft/midgard-core";
import {
  type L2TransactionSource,
  L2TransactionSourceSchema,
  type NativeTxCompact as NativeTxCompactData,
  type OutputReference as OutputReferenceData,
} from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { parseHex } from "./json-file.js";

export type NodeTransactionPayload = {
  readonly nodeTxId: string;
  readonly txCbor: string;
  /** Exact source leaf when supplied by retained DA; derivation must agree. */
  readonly l2TransactionSourceCbor?: string;
};

export const deriveL2TransactionSourceCbor = (
  canonicalTxCbor: Uint8Array,
): string => {
  const tx = decodeMidgardNativeTxFullFromCanonicalCbor(canonicalTxCbor);
  return encodeL2TransactionSourceValue({
    txId: computeMidgardNativeTxId(tx).toString("hex"),
    proofSource: deriveMidgardNativeTxProofSource(tx),
  });
};

export const encodeL2TransactionSourceValue = ({
  txId,
  proofSource,
}: {
  readonly txId: string;
  readonly proofSource: MidgardNativeTxProofSource;
}): string => {
  const normalizedTxId = parseHex(txId, "transaction source tx id", 32);
  verifyMidgardNativeTxProofSource({
    transactionId: Buffer.from(normalizedTxId, "hex"),
    source: proofSource,
  });
  const sourceValue: L2TransactionSource = {
    tx_id: normalizedTxId,
    source: {
      compact_cbor: proofSource.compactCbor.toString("hex"),
      witness_set_compact_cbor:
        proofSource.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        proofSource.fieldPreimageLengthsCbor.toString("hex"),
    },
  };
  return Data.to(sourceValue as never, L2TransactionSourceSchema as never);
};

export type PreparedTxInclusionJson = {
  readonly nativeTxId: string;
  readonly nativeTx: NativeTxCompactData;
  readonly nativeTxCompactCbor: string;
  /** Canonical Data(L2TransactionSource) bytes opened by membership. */
  readonly l2TransactionSourceCbor: string;
  // Raw transactions MPF root the membership proof opens; authenticated on-chain
  // against the header's counted `transactions_root`.
  readonly transactionsPhasRoot: string;
  readonly txMembershipProofCbor: string;
};

export type PreparedDoubleSpendTx = {
  readonly nodeTxId: string;
  readonly nativeTx: NativeTxCompactData;
  readonly nativeTxCompactCbor: string;
  readonly txInclusion: PreparedTxInclusionJson;
  readonly inputs: readonly OutputReferenceData[];
  readonly spendInputCbors: readonly string[];
  readonly doubleSpentInputIndex: number;
};

export type PreparedDoubleSpendOutput = {
  readonly headerHash: string;
  readonly txCount: number;
  readonly doubleSpentInput: OutputReferenceData;
  readonly commitmentEncodings: {
    readonly nativeNode: {
      readonly transactionsRoot: string;
    };
    readonly expectedTransactionsRoot?: {
      readonly value: string;
    };
  };
  readonly tx1: PreparedDoubleSpendTx;
  readonly tx2: PreparedDoubleSpendTx;
  readonly files?: {
    readonly tx1InclusionPath: string;
    readonly tx2InclusionPath: string;
    readonly tx1InputsPath: string;
    readonly tx2InputsPath: string;
    readonly planPath: string;
  };
};

export type DecodedTransactionMaterial = {
  readonly nodeTxId: string;
  readonly txCbor: string;
  readonly nativeTx: MidgardNativeTxFull;
  readonly nativeTxCompact: NativeTxCompactData;
  readonly inputs: readonly OutputReferenceData[];
  readonly referenceInputs: readonly OutputReferenceData[];
  readonly spendInputCbors: readonly string[];
  readonly nativeCompactCbor: string;
  readonly l2TransactionSourceCbor: string;
};

export type TrieView = {
  readonly root: string;
  readonly proofCborByKeyHex: ReadonlyMap<string, string>;
};

export const bytesHex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

/**
 * The §5.3 field-0/1 item encoding — `82 ‖ 58 20 tx_id(32) ‖ 19 index_be16`,
 * a fixed 38 bytes — matching on-chain `ledger_outref_key` /
 * `encode_midgard_tx_input`, not CML's minimal-index `TransactionInput` CBOR.
 */
export const transactionInputCbor = (
  txHash: string,
  outputIndex: bigint,
): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.from(txHash, "hex"),
    outputIndex: Number(outputIndex),
  });
