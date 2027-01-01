/**
 * The transactions-root leaf value of a normal transaction. It is a pure
 * function of the transaction's full canonical bytes, so the block builder,
 * the DA committee and every reader derive the same leaf from the same bytes.
 */
import {
  computeMidgardNativeTxId,
  decodeMidgardNativeTxWithProofSource,
  deriveMidgardNativeTxFaultEvidenceIdentity,
  deriveMidgardNativeTxProofSource,
  type MidgardNativeTxFaultEvidenceMaterial,
  midgardNativeTxFieldPreimages,
  type MidgardNativeTxFull,
  type MidgardNativeTxProofSource,
} from "@al-ft/midgard-core/codec";
import { validateMidgardConsensusTx } from "@al-ft/midgard-core/consensus-validation";
import { plutusByteStringParts } from "@al-ft/midgard-core/plutus-data-cbor";

// L2TransactionSource and its nested NativeTxProofSource are both
// constructor zero with nonempty fields. Emit exactly the Plutus Data
// encoding, using the same 64-byte chunks as the general data encoder.
// This avoids a round trip through hex, Lucid schema casts and a CBOR
// parse per transaction on every member. The SDK goldens pin the bytes.
const CONSTR_ZERO = Buffer.from([0xd8, 0x79, 0x9f]);
const END_SOURCES = Buffer.from([0xff, 0xff]);
/** Encode a derived or verified proof source as the exact Plutus Data leaf. */
export const encodeL2TransactionSource = (
  txId: Buffer,
  source: MidgardNativeTxProofSource,
): Buffer =>
  Buffer.concat([
    CONSTR_ZERO,
    ...plutusByteStringParts(txId),
    CONSTR_ZERO,
    ...plutusByteStringParts(source.compactCbor),
    ...plutusByteStringParts(source.witnessSetCompactCbor),
    ...plutusByteStringParts(source.fieldPreimageLengthsCbor),
    END_SOURCES,
  ]);

/**
 * Read the outer envelope without accepting the nine inner fields. A reader
 * must still be able to open the authenticated leaf of a defective field.
 */
export const transactionLeafForEvidence = (
  bytes: Uint8Array,
  retain?: (
    leaf: [string, string],
    material: MidgardNativeTxFaultEvidenceMaterial,
  ) => void,
): [txId: string, value: string] => {
  const material = deriveMidgardNativeTxFaultEvidenceIdentity(bytes);
  const leaf: [string, string] = [
    material.transactionId.toString("hex"),
    encodeL2TransactionSource(
      material.transactionId,
      material.proofSource,
    ).toString("hex"),
  ];
  if (retain) {
    Object.freeze(leaf);
    retain(leaf, {
      ...material,
      fieldPreimages: midgardNativeTxFieldPreimages(material.canonical),
    });
  }
  return leaf;
};

/**
 * The transaction-root value of `tx`, which must be the canonical decode of
 * transaction bytes that `validateMidgardConsensusTx` accepted under the V1
 * profile; `encodeTransactionRootValue` is that path from the bytes.
 */
export const encodeValidatedTransactionRootValue = (
  tx: MidgardNativeTxFull,
): Buffer =>
  encodeL2TransactionSource(
    computeMidgardNativeTxId(tx),
    deriveMidgardNativeTxProofSource(tx),
  );

/** Decode the retained bytes and build both transaction-trie fields once.
 * The caller checks the consensus limits on this same transaction. */
export const decodeCanonicalTransactionLeaf = (bytes: Uint8Array) => {
  const { tx, proofSource } = decodeMidgardNativeTxWithProofSource(bytes);
  const key = computeMidgardNativeTxId(tx);
  return {
    tx,
    key,
    proofSource,
    value: encodeL2TransactionSource(key, proofSource),
  };
};

export const encodeTransactionRootValue = (txCanonicalCbor: Buffer): Buffer => {
  const { tx, value } = decodeCanonicalTransactionLeaf(txCanonicalCbor);
  const violation = validateMidgardConsensusTx(tx, txCanonicalCbor.length);
  if (violation !== null) {
    throw new Error(
      `Refusing transaction outside the exact canonical V1 consensus profile: ${violation.code} ${violation.featureId} ${violation.detail}`,
    );
  }
  return value;
};
