import { Proof as MpfProof } from "@aiken-lang/merkle-patricia-forestry";
import { decodeMidgardNativeTxCompact } from "@al-ft/midgard-core";
import {
  type MidgardTxInput,
  type NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";
import {
  encodeMidgardTxOutputCanonical,
  type MidgardTxOutput,
} from "@al-ft/midgard-sdk/fraud-proof";

import { proofSteps } from "../mpf-proof-steps.js";
import { midgardTxOutputFromCanonicalCbor } from "../prepare-input-no-idx.midgard-tx-output-from-canonical-cbor.js";
import {
  nativeTxFromCoreCompact,
  parseSubmitStep01TxInclusion,
} from "../step-support.js";
import { exactArtifactRecord } from "./plain-record.js";

export { exactArtifactRecord } from "./plain-record.js";

export const HEX_28 = /^[0-9a-f]{56}$/u;
export const HEX_32 = /^[0-9a-f]{64}$/u;
export const EVEN_HEX = /^(?:[0-9a-f]{2})+$/u;
export const NATURAL_DECIMAL = /^(?:0|[1-9][0-9]*)$/u;

export type NativeInclusionArtifact = Readonly<{
  nativeTxId: string;
  nativeTxCompactCbor: string;
  l2TransactionSourceCbor: string;
  transactionsPhasRoot: string;
  txMembershipProofCbor: string;
}>;

export const canonicalHex = (
  value: unknown,
  pattern: RegExp,
  label: string,
): string => {
  if (typeof value !== "string" || !pattern.test(value)) {
    throw new Error(`${label} is not canonical lowercase hex`);
  }
  return value;
};

export const canonicalHexList = (
  value: unknown,
  label: string,
): readonly string[] => {
  if (!Array.isArray(value)) throw new Error(`${label} must be an array`);
  return Object.freeze(
    value.map((item, index) =>
      canonicalHex(item, EVEN_HEX, `${label}[${index.toString()}]`),
    ),
  );
};

export const canonicalNaturalString = (
  value: unknown,
  label: string,
): string => {
  if (typeof value !== "string" || !NATURAL_DECIMAL.test(value)) {
    throw new Error(`${label} is not a canonical natural decimal`);
  }
  return value;
};

export const safeNaturalNumber = (value: unknown, label: string): number => {
  if (!Number.isSafeInteger(value) || (value as number) < 0) {
    throw new Error(`${label} must be a non-negative safe integer`);
  }
  return value as number;
};

export const parseWitnessSet = (
  value: unknown,
  label: string,
): NativeTxWitnessSetCompact => {
  const parsed = exactArtifactRecord(
    value,
    ["addr_tx_wits_hash", "script_tx_wits_hash", "redeemer_tx_wits_hash"],
    label,
  );
  return Object.freeze({
    addr_tx_wits_hash: canonicalHex(
      parsed.addr_tx_wits_hash,
      HEX_32,
      "address-witness hash",
    ),
    script_tx_wits_hash: canonicalHex(
      parsed.script_tx_wits_hash,
      HEX_32,
      "script-witness hash",
    ),
    redeemer_tx_wits_hash: canonicalHex(
      parsed.redeemer_tx_wits_hash,
      HEX_32,
      "redeemer-witness hash",
    ),
  });
};

export const admitNativeInclusionArtifact = (
  value: unknown,
  label: string,
): Readonly<{
  artifact: NativeInclusionArtifact;
  inclusion: ReturnType<typeof parseSubmitStep01TxInclusion>;
}> => {
  const parsed = exactArtifactRecord(
    value,
    [
      "nativeTxId",
      "nativeTxCompactCbor",
      "l2TransactionSourceCbor",
      "transactionsPhasRoot",
      "txMembershipProofCbor",
    ],
    label,
  );
  const artifact = Object.freeze({
    nativeTxId: canonicalHex(parsed.nativeTxId, HEX_32, `${label} tx id`),
    nativeTxCompactCbor: canonicalHex(
      parsed.nativeTxCompactCbor,
      EVEN_HEX,
      `${label} compact transaction`,
    ),
    l2TransactionSourceCbor: canonicalHex(
      parsed.l2TransactionSourceCbor,
      EVEN_HEX,
      `${label} transaction source`,
    ),
    transactionsPhasRoot: canonicalHex(
      parsed.transactionsPhasRoot,
      HEX_32,
      `${label} PHAS root`,
    ),
    txMembershipProofCbor: canonicalHex(
      parsed.txMembershipProofCbor,
      EVEN_HEX,
      `${label} membership proof`,
    ),
  });
  const inclusion = parseSubmitStep01TxInclusion({
    nativeTxId: artifact.nativeTxId,
    nativeTx: nativeTxFromCoreCompact(
      decodeMidgardNativeTxCompact(
        Buffer.from(artifact.nativeTxCompactCbor, "hex"),
      ),
    ),
    nativeTxCompactCbor: artifact.nativeTxCompactCbor,
    l2TransactionSourceCbor: artifact.l2TransactionSourceCbor,
    transactionsPhasRoot: artifact.transactionsPhasRoot,
    txMembershipProofCbor: artifact.txMembershipProofCbor,
  });
  let openedRoot: Buffer | null;
  try {
    openedRoot = MpfProof.fromJSON(
      Buffer.from(artifact.nativeTxId, "hex"),
      Buffer.from(artifact.l2TransactionSourceCbor, "hex"),
      proofSteps(inclusion.txMembershipProof),
    ).verify(true);
  } catch {
    throw new Error(`${label} membership proof cannot be replayed`);
  }
  if (
    openedRoot === null ||
    openedRoot.toString("hex") !== artifact.transactionsPhasRoot
  ) {
    throw new Error(`${label} membership proof does not open its PHAS root`);
  }
  return Object.freeze({ artifact, inclusion });
};

export const admitTxInputList = (
  value: unknown,
  label: string,
): Readonly<{
  json: readonly Readonly<{ tx_id: string; output_index: string }>[];
  inputs: readonly MidgardTxInput[];
}> => {
  if (!Array.isArray(value)) {
    throw new Error(`${label} must be an array`);
  }
  const json = Object.freeze(
    value.map((entry, index) => {
      const parsed = exactArtifactRecord(
        entry,
        ["tx_id", "output_index"],
        `${label}[${index.toString()}]`,
      );
      return Object.freeze({
        tx_id: canonicalHex(
          parsed.tx_id,
          HEX_32,
          `${label}[${index.toString()}].tx_id`,
        ),
        output_index: canonicalNaturalString(
          parsed.output_index,
          `${label}[${index.toString()}].output_index`,
        ),
      });
    }),
  );
  return Object.freeze({
    json,
    inputs: Object.freeze(
      json.map((input) => ({
        tx_id: input.tx_id,
        output_index: BigInt(input.output_index),
      })),
    ),
  });
};

export const admitOutputCborList = (
  value: unknown,
  label: string,
): Readonly<{
  json: readonly string[];
  outputs: readonly MidgardTxOutput[];
}> => {
  if (!Array.isArray(value)) {
    throw new Error(`${label} must be an array`);
  }
  const json = Object.freeze(
    value.map((item, index) =>
      canonicalHex(item, EVEN_HEX, `${label}[${index.toString()}]`),
    ),
  );
  const outputs = Object.freeze(
    json.map((item, index) => {
      const bytes = Buffer.from(item, "hex");
      const output = midgardTxOutputFromCanonicalCbor(bytes);
      if (!encodeMidgardTxOutputCanonical(output).equals(bytes)) {
        throw new Error(`${label}[${index.toString()}] is not canonical`);
      }
      return output;
    }),
  );
  return Object.freeze({ json, outputs });
};
