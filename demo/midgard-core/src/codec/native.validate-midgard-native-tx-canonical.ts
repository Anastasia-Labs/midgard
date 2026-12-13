import { asBytes, decodeSingleCbor, encodeCbor } from "./cbor.js";
import { MidgardTxCodecError, MidgardTxCodecErrorCodes } from "./errors.js";
import { computeHash32, ensureHash32, type Hash32 } from "./hash.js";
import {
  decodeNativeTxBodyCompactValue,
  deriveMidgardNativeTxBodyCompact,
  encodeNativeTxBodyCompactValue,
} from "./native-body.js";
import { MIDGARD_NATIVE_TX_VERSION } from "./native-constants.js";
import { decodeMidgardFieldPreimage } from "./native-tx-field-access.js";
import {
  asFixedArray,
  decodeValidityCode,
  decodeVersion,
  encodeValidityCode,
  type MidgardTxValidity,
} from "./native-validation.js";
import {
  deriveMidgardNativeTxWitnessSetCompact,
  encodeMidgardNativeTxWitnessSetCompact,
} from "./native-witness.js";

export type MidgardNativeTxCompact = {
  readonly version: bigint;
  readonly transactionBody: MidgardNativeTxBodyCompact;
  readonly transactionWitnessSetHash: Hash32;
  readonly validity: MidgardTxValidity;
};

export type MidgardNativeTxBodyCompact = {
  readonly spendInputsHash: Hash32;
  readonly referenceInputsHash: Hash32;
  readonly outputsHash: Hash32;
  readonly fee: bigint;
  readonly validityIntervalStart: bigint;
  readonly validityIntervalEnd: bigint;
  readonly requiredObserversHash: Hash32;
  readonly requiredSignersHash: Hash32;
  readonly mintHash: Hash32;
  readonly scriptIntegrityHash: Hash32;
  readonly auxiliaryDataHash: Hash32;
  readonly networkId: bigint;
};

export type MidgardNativeTxWitnessSetCompact = {
  readonly addrTxWitsHash: Hash32;
  readonly scriptTxWitsHash: Hash32;
  readonly redeemerTxWitsHash: Hash32;
};

export type MidgardNativeTxBodyCanonical = {
  readonly spendInputsPreimageCbor: Buffer;
  readonly referenceInputsPreimageCbor: Buffer;
  readonly outputsPreimageCbor: Buffer;
  readonly fee: bigint;
  readonly validityIntervalStart: bigint;
  readonly validityIntervalEnd: bigint;
  readonly requiredObserversPreimageCbor: Buffer;
  readonly requiredSignersPreimageCbor: Buffer;
  readonly mintPreimageCbor: Buffer;
  readonly scriptIntegrityHash: Hash32;
  readonly auxiliaryDataHash: Hash32;
  readonly networkId: bigint;
};

export type MidgardNativeTxWitnessSetCanonical = {
  readonly addrTxWitsPreimageCbor: Buffer;
  readonly scriptTxWitsPreimageCbor: Buffer;
  readonly redeemerTxWitsPreimageCbor: Buffer;
};

export type MidgardNativeTxCanonical = {
  readonly version: bigint;
  readonly validity: MidgardTxValidity;
  readonly body: MidgardNativeTxBodyCanonical;
  readonly witnessSet: MidgardNativeTxWitnessSetCanonical;
};

export type MidgardNativeTxFull = MidgardNativeTxCanonical & {
  readonly compact: MidgardNativeTxCompact;
};

/**
 * Compact L1 source for the canonical V1 transaction proof.
 *
 * The compact transaction commits all six body-field preimages and the hash
 * of the compact witness set. The compact witness set commits the remaining
 * three witness-field preimages. Neither source member contains the aggregate
 * canonical transaction, so membership proofs remain bounded when the full
 * transaction is larger than one L1 proof envelope.
 */
export type MidgardNativeTxProofSource = {
  readonly compactCbor: Buffer;
  readonly witnessSetCompactCbor: Buffer;
  readonly fieldPreimageLengthsCbor: Buffer;
};

export const requireNativeTxVersion = (
  value: unknown,
  fieldName: string,
): typeof MIDGARD_NATIVE_TX_VERSION => {
  const version = decodeVersion(value, fieldName);
  if (version !== MIDGARD_NATIVE_TX_VERSION) {
    throw new MidgardTxCodecError(
      MidgardTxCodecErrorCodes.SchemaMismatch,
      `${fieldName} must equal ${MIDGARD_NATIVE_TX_VERSION.toString()}`,
      `actual=${version.toString()}`,
    );
  }
  return MIDGARD_NATIVE_TX_VERSION;
};

const encodeNativeTxCompactValue = (
  tx: MidgardNativeTxCompact,
): readonly [
  bigint,
  ReturnType<typeof encodeNativeTxBodyCompactValue>,
  Hash32,
  bigint,
] => [
  requireNativeTxVersion(tx.version, "transaction_compact.version"),
  encodeNativeTxBodyCompactValue(tx.transactionBody),
  ensureHash32(
    tx.transactionWitnessSetHash,
    "transaction_compact.transaction_witness_set",
  ),
  encodeValidityCode(tx.validity),
];

const decodeNativeTxCompactValue = (
  value: unknown,
  fieldName: string,
): MidgardNativeTxCompact => {
  const v = asFixedArray(value, 4, fieldName);
  return {
    version: requireNativeTxVersion(v[0], `${fieldName}[0]`),
    transactionBody: decodeNativeTxBodyCompactValue(v[1], `${fieldName}[1]`),
    transactionWitnessSetHash: ensureHash32(
      asBytes(v[2], `${fieldName}[2]`),
      `${fieldName}[2]`,
    ),
    validity: decodeValidityCode(v[3], `${fieldName}[3]`),
  };
};

/** Keep the exact witness bytes whose hash goes into the compact transaction.
 * A proof source needs those same bytes, including the wire field order. */
export const deriveNativeTxCommitments = (
  body: MidgardNativeTxBodyCanonical,
  witnessSet: MidgardNativeTxWitnessSetCanonical,
  validity: MidgardTxValidity,
  version = MIDGARD_NATIVE_TX_VERSION,
) => {
  requireNativeTxVersion(version, "transaction_compact.version");
  const transactionBody = deriveMidgardNativeTxBodyCompact(body);
  const witnessSetCompactCbor = encodeMidgardNativeTxWitnessSetCompact(
    deriveMidgardNativeTxWitnessSetCompact(witnessSet),
  );
  const compact: MidgardNativeTxCompact = {
    version,
    transactionBody,
    transactionWitnessSetHash: computeHash32(witnessSetCompactCbor),
    validity,
  };
  return { compact, witnessSetCompactCbor };
};

export const deriveMidgardNativeTxCompact = (
  body: MidgardNativeTxBodyCanonical,
  witnessSet: MidgardNativeTxWitnessSetCanonical,
  validity: MidgardTxValidity,
  version = MIDGARD_NATIVE_TX_VERSION,
): MidgardNativeTxCompact =>
  deriveNativeTxCommitments(body, witnessSet, validity, version).compact;

export const materializeMidgardNativeTxFromCanonical = (
  canonical: MidgardNativeTxCanonical,
): MidgardNativeTxFull => {
  validateMidgardNativeTxCanonical(canonical);
  const compact = deriveMidgardNativeTxCompact(
    canonical.body,
    canonical.witnessSet,
    canonical.validity,
    canonical.version,
  );
  return {
    version: compact.version,
    validity: canonical.validity,
    compact,
    body: canonical.body,
    witnessSet: canonical.witnessSet,
  };
};

export const encodeMidgardNativeTxCompact = (
  tx: MidgardNativeTxCompact,
): Buffer => encodeCbor(encodeNativeTxCompactValue(tx));

export const decodeMidgardNativeTxCompact = (
  bytes: Uint8Array,
): MidgardNativeTxCompact =>
  decodeNativeTxCompactValue(decodeSingleCbor(bytes), "transaction_compact");

/** The nine §2.5 fields in commitment order. The buffers belong to the
 * transaction. Script witnesses precede address witnesses in this order. */
export const midgardNativeTxFieldPreimages = ({
  body,
  witnessSet,
}: Pick<MidgardNativeTxCanonical, "body" | "witnessSet">): Buffer[] => [
  body.spendInputsPreimageCbor,
  body.referenceInputsPreimageCbor,
  body.outputsPreimageCbor,
  body.requiredObserversPreimageCbor,
  body.requiredSignersPreimageCbor,
  body.mintPreimageCbor,
  witnessSet.scriptTxWitsPreimageCbor,
  witnessSet.addrTxWitsPreimageCbor,
  witnessSet.redeemerTxWitsPreimageCbor,
];

const fieldNames = [
  "spend_inputs",
  "reference_inputs",
  "outputs",
  "required_observers",
  "required_signers",
  "mint",
  "script_tx_wits",
  "addr_tx_wits",
  "redeemer_tx_wits",
] as const;

/**
 * §5.1's fail-closed check over all nine field preimages: wrapper/length
 * mismatch, a non-minimal header, an item count disagreeing with the walked
 * content, and trailing bytes after item `N-1` all reject.
 *
 * This is the canonical form's only structural validator, and it is deliberately
 * **not** inside {@link deriveMidgardNativeTxBodyCompact}. §4 defines a field commitment
 * over bytes, so the hash must not depend on a parse, and the Aiken twins keep
 * the two apart for the same reason (`field_commitment` first, then an in-place
 * walk). It runs where given bytes become a committed transaction — the encoder,
 * the canonical decoder, and materialisation — so a caller cannot obtain a
 * commitment for a preimage no decoder would accept, while a caller that already
 * holds producer-built bytes pays only for the hash. §4 hashing alone never
 * splits a preimage into items, so the check is stated here explicitly.
 */
const walkCanonicalFields = (
  tx: Pick<MidgardNativeTxCanonical, "body" | "witnessSet">,
  items?: (readonly Buffer[])[],
): void => {
  const fields = midgardNativeTxFieldPreimages(tx);
  for (const [index, preimage] of fields.entries()) {
    try {
      const decoded = decodeMidgardFieldPreimage(preimage);
      items?.push(decoded);
    } catch (error) {
      throw new MidgardTxCodecError(
        MidgardTxCodecErrorCodes.CborDecode,
        `transaction_canonical.${fieldNames[index]!} is not a canonical §5.1 field preimage`,
        String(error),
      );
    }
  }
};

export const validateMidgardNativeTxCanonical = (
  tx: Pick<MidgardNativeTxCanonical, "body" | "witnessSet">,
): void => walkCanonicalFields(tx);

/** Retain the items validated by the canonical walk in commitment order. */
export const decodeMidgardNativeTxCanonicalFields = (
  tx: Pick<MidgardNativeTxCanonical, "body" | "witnessSet">,
): readonly (readonly Buffer[])[] => {
  const items: (readonly Buffer[])[] = [];
  walkCanonicalFields(tx, items);
  return items;
};
