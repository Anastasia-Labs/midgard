import {
  type MidgardNativeTxFull,
  type MidgardNativeTxProofSource,
  verifyMidgardNativeTxProofSource,
} from "@al-ft/midgard-core";
import {
  decodeCanonicalTransactionLeaf,
  encodeL2TransactionSource,
  type NativeTxCompact as NativeTxCompactData,
  type OutputReference as OutputReferenceData,
} from "@al-ft/midgard-sdk/core";

import { parseHex } from "./json-file.js";

export type NodeTransactionPayload = {
  readonly nodeTxId: string;
  readonly txCbor: string;
  /** Exact source leaf when supplied by retained DA; derivation must agree. */
  readonly l2TransactionSourceCbor?: string;
};

export const deriveL2TransactionSourceCbor = (
  canonicalTxCbor: Uint8Array,
): string =>
  decodeCanonicalTransactionLeaf(canonicalTxCbor).value.toString("hex");

export const encodeL2TransactionSourceValue = ({
  txId,
  proofSource,
}: {
  readonly txId: string;
  readonly proofSource: MidgardNativeTxProofSource;
}): string => {
  const transactionId = Buffer.from(
    parseHex(txId, "transaction source tx id", 32),
    "hex",
  );
  verifyMidgardNativeTxProofSource({ transactionId, source: proofSource });
  return encodeL2TransactionSource(transactionId, proofSource).toString("hex");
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
