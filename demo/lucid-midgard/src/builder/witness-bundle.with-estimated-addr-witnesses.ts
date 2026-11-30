import {
  computeMidgardNativeTxId,
  deriveMidgardNativeTxCompact,
  type MidgardNativeTxFull,
} from "@al-ft/midgard-core/codec";

import { makeVKeyWitness } from "../wallet.js";
import {
  decodeAddrWitnesses,
  encodeAddrWitnesses,
} from "./witness-bundle.decode-import-addr-witnesses.js";
import { dummyWitnessPrivateKey } from "./witness-bundle.normalize-partial-witness-bundle.js";

// Each canonical CML Vkeywitness CBOR is [bstr(32), bstr(64)] = 101 bytes,
// encoded as a CBOR bstr item inside addrTxWitsPreimageCbor: 2 + 101 = 103 bytes.
const ENCODED_VKEY_WITNESS_ITEM_BYTES = 103;

const cborUintBytes = (value: number | bigint): number => {
  const n = typeof value === "bigint" ? value : BigInt(value);
  if (n < 24n) return 1;
  if (n < 0x100n) return 2;
  if (n < 0x1_0000n) return 3;
  if (n < 0x1_0000_0000n) return 5;
  return 9;
};

const cborIntBytes = (value: bigint): number =>
  cborUintBytes(value >= 0n ? value : -1n - value);

const cborBstrBytes = (length: number): number =>
  cborUintBytes(length) + length;

const cborArrayLength = (bytes: Buffer): number => {
  const info = bytes[0]! & 0x1f;
  if (info < 24) return info;
  if (info === 24) return bytes[1]!;
  if (info === 25) return bytes.readUInt16BE(1);
  if (info === 26) return bytes.readUInt32BE(1);
  return Number(bytes.readBigUInt64BE(1));
};

export const withEstimatedAddrWitnesses = (
  tx: MidgardNativeTxFull,
  expectedWitnessCount: number,
): MidgardNativeTxFull => {
  if (expectedWitnessCount === 0) {
    return tx;
  }
  const witnesses = decodeAddrWitnesses(tx.witnessSet.addrTxWitsPreimageCbor);
  if (witnesses.length >= expectedWitnessCount) {
    return tx;
  }
  const txId = computeMidgardNativeTxId(tx);
  const estimatedWitnesses = [...witnesses];
  for (let index = witnesses.length; index < expectedWitnessCount; index += 1) {
    estimatedWitnesses.push(
      makeVKeyWitness(txId, dummyWitnessPrivateKey(index)),
    );
  }
  const witnessSet = {
    ...tx.witnessSet,
    addrTxWitsPreimageCbor: encodeAddrWitnesses(estimatedWitnesses),
  };
  return {
    ...tx,
    witnessSet,
    compact: deriveMidgardNativeTxCompact(
      tx.body,
      witnessSet,
      tx.validity,
      tx.version,
    ),
  };
};

export const estimatedSignedTxByteLength = (
  tx: MidgardNativeTxFull,
  expectedWitnessCount: number,
): number => {
  const currentCount = cborArrayLength(tx.witnessSet.addrTxWitsPreimageCbor);
  const estimatedAddrPreimageLen =
    expectedWitnessCount <= currentCount
      ? tx.witnessSet.addrTxWitsPreimageCbor.length
      : cborUintBytes(expectedWitnessCount) +
        expectedWitnessCount * ENCODED_VKEY_WITNESS_ITEM_BYTES;
  const { body, witnessSet } = tx;
  // Outer 4-tuple (1) + version=1 (1) + body 12-tuple (1) +
  // 2x 32-byte hashes (68) + witnessSet 3-tuple (1) + validity (1) = 73 bytes.
  return (
    73 +
    cborBstrBytes(body.spendInputsPreimageCbor.length) +
    cborBstrBytes(body.referenceInputsPreimageCbor.length) +
    cborBstrBytes(body.outputsPreimageCbor.length) +
    cborIntBytes(body.fee) +
    cborIntBytes(body.validityIntervalStart) +
    cborIntBytes(body.validityIntervalEnd) +
    cborBstrBytes(body.requiredObserversPreimageCbor.length) +
    cborBstrBytes(body.requiredSignersPreimageCbor.length) +
    cborBstrBytes(body.mintPreimageCbor.length) +
    cborIntBytes(body.networkId) +
    cborBstrBytes(estimatedAddrPreimageLen) +
    cborBstrBytes(witnessSet.scriptTxWitsPreimageCbor.length) +
    cborBstrBytes(witnessSet.redeemerTxWitsPreimageCbor.length)
  );
};
