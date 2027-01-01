import {
  decodeMidgardNativeByteListPreimage,
  deriveMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import {
  type MidgardAddressWitness,
  type NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";

import { type SubmitStep01TxInclusion } from "../step-support.js";
import { type WorkflowJsonObject } from "./identity.js";
import {
  canonicalHex,
  EVEN_HEX,
  HEX_28,
  HEX_32,
} from "./native-index-artifact.js";
import { exactKeys, naturalNumber, plainRecord } from "./plain-record.js";

export const MISSING_SIGNATURE_ARTIFACT =
  "midgard-production-missing-signature-artifact-v1" as const;

type MissingSignatureArtifactTransaction = Readonly<{
  nodeTxId: string;
  txCbor: string;
  l2TransactionSourceCbor: string;
}>;

export type MissingSignatureArtifact = WorkflowJsonObject & {
  readonly schemaVersion: typeof MISSING_SIGNATURE_ARTIFACT;
  readonly headerHash: string;
  readonly committedTransactionsRoot: string;
  readonly selectedTransactionIndex: number;
  readonly accusedRequiredSignerIndex: number;
  readonly accusedRequiredSignerHash: string;
  readonly transactions: readonly MissingSignatureArtifactTransaction[];
};

export type AdmittedMissingSignatureArtifact = Readonly<{
  artifact: MissingSignatureArtifact;
  txInclusion: SubmitStep01TxInclusion;
  nativeTxCompactCbor: string;
  requiredSignerHashes: readonly string[];
  addrTxWits: readonly MidgardAddressWitness[];
  witnessSetCompact: NativeTxWitnessSetCompact;
  accusedRequiredSignerIndex: bigint;
}>;

export const parseArtifact = (value: unknown): MissingSignatureArtifact => {
  const artifact = plainRecord(value, "missing-signature artifact");
  exactKeys(
    artifact,
    [
      "schemaVersion",
      "headerHash",
      "committedTransactionsRoot",
      "selectedTransactionIndex",
      "accusedRequiredSignerIndex",
      "accusedRequiredSignerHash",
      "transactions",
    ],
    "missing-signature artifact",
  );
  if (artifact.schemaVersion !== MISSING_SIGNATURE_ARTIFACT) {
    throw new Error("missing-signature artifact version changed");
  }
  if (
    !Array.isArray(artifact.transactions) ||
    artifact.transactions.length === 0
  ) {
    throw new Error("missing-signature artifact has no committed transactions");
  }
  const transactions = Object.freeze(
    artifact.transactions.map((value, index) => {
      const transaction = plainRecord(
        value,
        `missing-signature transaction ${index.toString()}`,
      );
      exactKeys(
        transaction,
        ["nodeTxId", "txCbor", "l2TransactionSourceCbor"],
        `missing-signature transaction ${index.toString()}`,
      );
      return Object.freeze({
        nodeTxId: canonicalHex(
          transaction.nodeTxId,
          HEX_32,
          `missing-signature transaction ${index.toString()} id`,
        ),
        txCbor: canonicalHex(
          transaction.txCbor,
          EVEN_HEX,
          `missing-signature transaction ${index.toString()} CBOR`,
        ),
        l2TransactionSourceCbor: canonicalHex(
          transaction.l2TransactionSourceCbor,
          EVEN_HEX,
          `missing-signature transaction ${index.toString()} source`,
        ),
      });
    }),
  );
  return Object.freeze({
    schemaVersion: MISSING_SIGNATURE_ARTIFACT,
    headerHash: canonicalHex(
      artifact.headerHash,
      HEX_28,
      "missing-signature header",
    ),
    committedTransactionsRoot: canonicalHex(
      artifact.committedTransactionsRoot,
      HEX_32,
      "missing-signature transactions root",
    ),
    selectedTransactionIndex: naturalNumber(
      artifact.selectedTransactionIndex,
      "missing-signature selected transaction index",
    ),
    accusedRequiredSignerIndex: naturalNumber(
      artifact.accusedRequiredSignerIndex,
      "missing-signature accused signer index",
    ),
    accusedRequiredSignerHash: canonicalHex(
      artifact.accusedRequiredSignerHash,
      HEX_28,
      "missing-signature accused signer hash",
    ),
    transactions,
  });
};

export const signerHashes = (
  preimageCbor: Uint8Array,
  label: string,
): readonly string[] =>
  decodeMidgardNativeByteListPreimage(preimageCbor, label).map(
    (bytes, index) => {
      if (bytes.length !== 28) {
        throw new Error(
          `${label}[${index.toString()}] is not a 28-byte signer hash`,
        );
      }
      return Buffer.from(bytes).toString("hex");
    },
  );

export const witnessSetCompact = (
  witnessSet: Parameters<typeof deriveMidgardNativeTxWitnessSetCompact>[0],
): NativeTxWitnessSetCompact => {
  const compact = deriveMidgardNativeTxWitnessSetCompact(witnessSet);
  return {
    addr_tx_wits_hash: compact.addrTxWitsHash.toString("hex"),
    script_tx_wits_hash: compact.scriptTxWitsHash.toString("hex"),
    redeemer_tx_wits_hash: compact.redeemerTxWitsHash.toString("hex"),
  };
};
