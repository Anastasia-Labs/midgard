import { encodeMidgardNativeTxWitnessSetCompact } from "@al-ft/midgard-core";
import {
  type MidgardAddressWitness,
  type NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";

import { type FaultProofFieldOpeningPlan } from "../field-opening.js";
import { parseSubmitStep01TxInclusion } from "../step-support.js";
import { type WorkflowJsonObject } from "./identity.js";
import {
  canonicalHex,
  exactArtifactRecord,
  HEX_32,
} from "./native-index-artifact.js";

export const INVALID_SIGNATURE_ARTIFACT =
  "midgard-production-invalid-signature-artifact-v1" as const;

export type InvalidSignatureArtifact = WorkflowJsonObject &
  Readonly<{
    schemaVersion: typeof INVALID_SIGNATURE_ARTIFACT;
    headerHash: string;
    detectionId: string;
    position: number;
    nativeTxId: string;
    nativeTxCompactCbor: string;
    l2TransactionSourceCbor: string;
    transactionsPhasRoot: string;
    txMembershipProofCbor: string;
    witnessSet: Readonly<{
      addr_tx_wits_hash: string;
      script_tx_wits_hash: string;
      redeemer_tx_wits_hash: string;
    }>;
    addressWitnesses: readonly Readonly<{
      verification_key: string;
      signature: string;
    }>[];
    badWitnessIndex: number;
  }>;

export type AdmittedArtifact = Readonly<{
  artifact: InvalidSignatureArtifact;
  inclusion: ReturnType<typeof parseSubmitStep01TxInclusion>;
  witnessSet: NativeTxWitnessSetCompact;
  addressWitnesses: readonly MidgardAddressWitness[];
  fieldPlan: FaultProofFieldOpeningPlan;
}>;

const HEX_64 = /^[0-9a-f]{128}$/u;

export const record = (
  value: unknown,
  label: string,
): Readonly<Record<string, unknown>> => {
  if (
    typeof value !== "object" ||
    value === null ||
    Array.isArray(value) ||
    Object.getPrototypeOf(value) !== Object.prototype ||
    Reflect.ownKeys(value).length !== Object.keys(value).length
  ) {
    throw new Error(`${label} must be a plain string-keyed object`);
  }
  return value as Readonly<Record<string, unknown>>;
};

export const parseWitnessSet = (value: unknown): NativeTxWitnessSetCompact => {
  const parsed = exactArtifactRecord(
    value,
    ["addr_tx_wits_hash", "script_tx_wits_hash", "redeemer_tx_wits_hash"],
    "invalid-signature witness set",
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

export const parseAddressWitnesses = (
  value: unknown,
): readonly MidgardAddressWitness[] => {
  if (!Array.isArray(value)) {
    throw new Error("invalid-signature address witnesses must be an array");
  }
  return Object.freeze(
    value.map((item, index) => {
      const parsed = exactArtifactRecord(
        item,
        ["verification_key", "signature"],
        `invalid-signature address witness ${index.toString()}`,
      );
      return Object.freeze({
        verification_key: canonicalHex(
          parsed.verification_key,
          HEX_32,
          `address witness ${index.toString()} verification key`,
        ),
        signature: canonicalHex(
          parsed.signature,
          HEX_64,
          `address witness ${index.toString()} signature`,
        ),
      });
    }),
  );
};

export const witnessSetCbor = (witnessSet: NativeTxWitnessSetCompact): string =>
  encodeMidgardNativeTxWitnessSetCompact({
    addrTxWitsHash: Buffer.from(witnessSet.addr_tx_wits_hash, "hex"),
    scriptTxWitsHash: Buffer.from(witnessSet.script_tx_wits_hash, "hex"),
    redeemerTxWitsHash: Buffer.from(witnessSet.redeemer_tx_wits_hash, "hex"),
  }).toString("hex");
