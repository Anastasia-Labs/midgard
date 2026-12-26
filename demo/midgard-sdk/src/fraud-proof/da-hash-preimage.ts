/**
 * `da-hash-preimage` fault-proof family.
 *
 * A `transactions_root` leaf is `(key, Data(L2TransactionSource))`. This
 * module is the total TypeScript twin of
 * `onchain/plutarch/src/Midgard/FaultProof/DaHashPreimage.hs`: malformed
 * source envelopes are evidence, not decoder preconditions.
 */
import {
  advanceMidgardBlake2b256Trace,
  computeHash32,
  computeMidgardNativeTxId,
  decodeMidgardNativeTxCompact,
  decodeMidgardNativeTxProofFieldLengthsExact,
  decodeMidgardNativeTxWitnessSetCompact,
  EMPTY_NULL_ROOT,
  encodeMidgardNativeTxCompact,
  encodeMidgardNativeTxProofFieldLengthsExact,
  encodeMidgardNativeTxWitnessSetCompact,
  initialMidgardBlake2b256TraceControl,
  MIDGARD_BLAKE2B_256_BLOCK_BYTES,
  MIDGARD_BLAKE2B_256_ROUNDS,
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
  type MidgardBlake2b256TraceControl,
  MidgardBlake2b256TraceStages,
} from "@al-ft/midgard-core";
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { L2TransactionSource } from "../ledger-state.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  MembershipCarriageSchema,
  NativeTxInclusionArgsSchema,
} from "./native.js";

/** Catalogue violation identifier adjudicated by this family. */
export const DA_HASH_PREIMAGE_VIOLATION_ID = "da-hash-preimage" as const;

/** Upper bound on any valid canonical `L2TransactionSourceV1` leaf (Plutarch `maxValidSourceLeafBytes`). */
export const DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES = 592;

/** Maximum oversized leaf byte length proved in a single Arm 1 (`OversizedLeafChunks`) hop. */
export const DA_HASH_PREIMAGE_MAX_CHUNKS_LEAF_BYTES = 60_000;

/** Safe default per-hop byte batch for Arm 2 (`OversizedLeafBlake2b`) multi-block compression. */
export const DA_HASH_PREIMAGE_BLAKE2B_DEFAULT_BATCH_BYTES = 256;

export type DaHashPreimageStep01Route =
  | "inline"
  | "oversizedChunks"
  | "oversizedBlake2b";

/** Selects the `da_hash_preimage/step_01` Continue arm by committed leaf byte length. */
export const selectDaHashPreimageStep01Route = (
  leafByteLength: number,
): DaHashPreimageStep01Route => {
  if (!Number.isSafeInteger(leafByteLength) || leafByteLength < 0) {
    throw new Error(
      `Invalid committed leaf byte length: ${String(leafByteLength)}`,
    );
  }
  if (leafByteLength <= DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES) {
    return "inline";
  }
  if (leafByteLength <= DA_HASH_PREIMAGE_MAX_CHUNKS_LEAF_BYTES) {
    return "oversizedChunks";
  }
  return "oversizedBlake2b";
};

/** Parameter-mixed initial 64-byte Blake2b-256 chaining value matching `Midgard.Lib.Blake2bTrace.initialChaining256`. */
export const initialBlake2b256ChainingValue = (): Buffer =>
  Buffer.from(initialMidgardBlake2b256TraceControl(1).chainingValue);

/**
 * Multi-block resumable Blake2b-256 compression matching Plutarch
 * `Midgard.Lib.Blake2bTrace.pblake2b256CompressBlocks`.
 */
export const compressBlake2b256Blocks = ({
  chainingValue,
  cursor,
  totalLength,
  batchBytes,
}: {
  readonly chainingValue: Uint8Array;
  readonly cursor: number;
  readonly totalLength: number;
  readonly batchBytes: Uint8Array;
}): Readonly<{
  chainingValue: Buffer;
  cursor: number;
  digest: Buffer | null;
}> => {
  const step = (
    c: MidgardBlake2b256TraceControl,
    block?: Uint8Array,
  ): MidgardBlake2b256TraceControl => {
    const next = advanceMidgardBlake2b256Trace(
      block === undefined ? { control: c } : { control: c, block },
    );
    if (next === null) throw new Error("Failed Blake2b-256 trace step");
    return next;
  };
  if (
    chainingValue.length !== 64 ||
    !Number.isSafeInteger(cursor) ||
    !Number.isSafeInteger(totalLength) ||
    cursor < 0 ||
    cursor >= totalLength ||
    cursor % MIDGARD_BLAKE2B_256_BLOCK_BYTES !== 0 ||
    batchBytes.length <= 0 ||
    cursor + batchBytes.length > totalLength
  ) {
    throw new Error("Invalid Blake2b-256 multi-block compression parameters");
  }
  let control: MidgardBlake2b256TraceControl = {
    version: 1,
    stage: MidgardBlake2b256TraceStages.Ready,
    cursor,
    totalLength,
    chainingValue: Buffer.from(chainingValue),
    activeBlock: Buffer.alloc(0),
    activeBlockLength: 0,
    workingValue: Buffer.alloc(0),
    round: 0,
  };
  let offset = 0;
  while (offset < batchBytes.length) {
    const nextFull = control.cursor + MIDGARD_BLAKE2B_256_BLOCK_BYTES;
    let block: Uint8Array;
    if (nextFull < totalLength) {
      if (batchBytes.length - offset < MIDGARD_BLAKE2B_256_BLOCK_BYTES) {
        throw new Error("Non-final Blake2b-256 batch must be 128-byte aligned");
      }
      block = batchBytes.subarray(
        offset,
        offset + MIDGARD_BLAKE2B_256_BLOCK_BYTES,
      );
      offset += MIDGARD_BLAKE2B_256_BLOCK_BYTES;
    } else {
      const remaining = batchBytes.length - offset;
      if (control.cursor + remaining !== totalLength) {
        throw new Error(
          "Final Blake2b-256 batch must reach totalLength exactly",
        );
      }
      block = batchBytes.subarray(offset);
      offset = batchBytes.length;
    }
    control = step(control, block);
    for (let round = 0; round < MIDGARD_BLAKE2B_256_ROUNDS; round += 1) {
      control = step(control);
    }
    control = step(control);
  }
  return Object.freeze({
    chainingValue: Buffer.from(control.chainingValue),
    cursor: control.cursor,
    digest:
      control.cursor === totalLength
        ? Buffer.from(control.chainingValue.subarray(0, 32))
        : null,
  });
};

/** Exact constructor order of Aiken `VerdictV1`. */
export const DaHashPreimageVerdictSchema = Data.Enum([
  Data.Literal("MalformedSource"),
  Data.Literal("KeyMismatch"),
  Data.Literal("MalformedProofSource"),
  Data.Literal("DerivedIdMismatch"),
  Data.Literal("NoViolation"),
]);
export type DaHashPreimageVerdict = Data.Static<
  typeof DaHashPreimageVerdictSchema
>;
export const DaHashPreimageVerdict = asDataType<DaHashPreimageVerdict>(
  DaHashPreimageVerdictSchema,
);

export type DaHashPreimageAdjudication = {
  readonly verdict: DaHashPreimageVerdict;
  readonly embeddedTxId: string | null;
  readonly derivedTxId: string | null;
};

const exactBytes = (
  encoded: Uint8Array,
  decode: (bytes: Uint8Array) => unknown,
  encode: (value: never) => Uint8Array,
): unknown => {
  const decoded = decode(encoded);
  if (!Buffer.from(encode(decoded as never)).equals(Buffer.from(encoded))) {
    throw new Error("non-canonical proof-source component");
  }
  return decoded;
};

/**
 * Totally adjudicates one authenticated raw transactions-root value.
 *
 * The ordering is consensus-significant and matches Aiken: malformed outer
 * source, key mismatch, malformed/internal proof-source mismatch, body-id
 * mismatch, then the valid negative. No malformed accusation escapes as an
 * exception.
 */
export const adjudicateCommittedSourceLeaf = ({
  committedTxId,
  committedLeafValue,
}: {
  readonly committedTxId: string;
  readonly committedLeafValue: Uint8Array;
}): DaHashPreimageAdjudication => {
  if (
    committedLeafValue.length > DA_HASH_PREIMAGE_MAX_VALID_SOURCE_LEAF_BYTES
  ) {
    return {
      verdict: "MalformedSource",
      embeddedTxId: null,
      derivedTxId: null,
    };
  }
  const sourceCbor = Buffer.from(committedLeafValue).toString("hex");
  let source: L2TransactionSource;
  try {
    source = Data.from(sourceCbor, L2TransactionSource);
    if (Data.to(source, L2TransactionSource) !== sourceCbor) {
      return {
        verdict: "MalformedSource",
        embeddedTxId: null,
        derivedTxId: null,
      };
    }
  } catch {
    return {
      verdict: "MalformedSource",
      embeddedTxId: null,
      derivedTxId: null,
    };
  }

  const embeddedTxId = source.tx_id.toLowerCase();
  if (embeddedTxId !== committedTxId.toLowerCase()) {
    return { verdict: "KeyMismatch", embeddedTxId, derivedTxId: null };
  }

  let compact: ReturnType<typeof decodeMidgardNativeTxCompact>;
  try {
    const compactCbor = Buffer.from(source.source.compact_cbor, "hex");
    compact = exactBytes(
      compactCbor,
      decodeMidgardNativeTxCompact,
      encodeMidgardNativeTxCompact,
    ) as ReturnType<typeof decodeMidgardNativeTxCompact>;
    if (!compact.transactionBody.auxiliaryDataHash.equals(EMPTY_NULL_ROOT)) {
      throw new Error("forbidden auxiliary_data_hash");
    }

    const witnessCbor = Buffer.from(
      source.source.witness_set_compact_cbor,
      "hex",
    );
    exactBytes(
      witnessCbor,
      decodeMidgardNativeTxWitnessSetCompact,
      encodeMidgardNativeTxWitnessSetCompact,
    );
    if (!computeHash32(witnessCbor).equals(compact.transactionWitnessSetHash)) {
      throw new Error("witness-set hash mismatch");
    }

    const lengthsCbor = Buffer.from(
      source.source.field_preimage_lengths_cbor,
      "hex",
    );
    const fieldLengths = exactBytes(
      lengthsCbor,
      decodeMidgardNativeTxProofFieldLengthsExact,
      encodeMidgardNativeTxProofFieldLengthsExact,
    ) as readonly bigint[];
    if (
      fieldLengths.some(
        (length) =>
          length > BigInt(MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES),
      )
    ) {
      throw new Error("field length exceeds maximum aggregate field bytes");
    }
  } catch {
    return {
      verdict: "MalformedProofSource",
      embeddedTxId,
      derivedTxId: null,
    };
  }

  const derivedTxId = computeMidgardNativeTxId(compact).toString("hex");
  return derivedTxId === embeddedTxId
    ? { verdict: "NoViolation", embeddedTxId, derivedTxId }
    : { verdict: "DerivedIdMismatch", embeddedTxId, derivedTxId };
};

export const isDaHashPreimageViolation = (
  verdict: DaHashPreimageVerdict,
): boolean => verdict !== "NoViolation";

/** Evidence record derived from the authenticated raw committed leaf. */
export type DaHashPreimageEvidence = {
  readonly violationId: typeof DA_HASH_PREIMAGE_VIOLATION_ID;
  readonly committedTxId: string;
  readonly committedLeafValueCbor: string;
  readonly verdict: DaHashPreimageVerdict;
  readonly embeddedTxId: string | null;
  readonly derivedTxId: string | null;
  readonly isViolation: boolean;
};

export const daHashPreimageEvidenceFromCommittedLeaf = ({
  committedTxId,
  committedLeafValue,
}: {
  readonly committedTxId: string;
  readonly committedLeafValue: Uint8Array;
}): DaHashPreimageEvidence => {
  const normalizedCommittedTxId = committedTxId.toLowerCase();
  const adjudication = adjudicateCommittedSourceLeaf({
    committedTxId: normalizedCommittedTxId,
    committedLeafValue,
  });
  return Object.freeze({
    violationId: DA_HASH_PREIMAGE_VIOLATION_ID,
    committedTxId: normalizedCommittedTxId,
    committedLeafValueCbor: Buffer.from(committedLeafValue).toString("hex"),
    ...adjudication,
    isViolation: isDaHashPreimageViolation(adjudication.verdict),
  });
};

// ## On-chain schemas (positional agreement with Plutarch step modules)

const indexedConstructorObject = <T extends ReturnType<typeof Data.Object>>(
  index: number,
  schema: T,
): T =>
  ({
    ...schema,
    anyOf: [
      { ...(schema.anyOf as readonly Record<string, unknown>[])[0], index },
    ],
  }) as unknown as T;

const oversizedStep01CommonFields = {
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  state_queue_node_ref_input_index: Data.Integer(),
  native_tx_id: H32Schema,
  value_hash: H32Schema,
  transactions_phas_root: H32Schema,
  membership_by_hash: MembershipCarriageSchema,
};

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_01/Args` Arm 1 (`OversizedLeafChunks`). */
export const DaHashPreimageStep01OversizedLeafChunksArgsSchema = Data.Object({
  ...oversizedStep01CommonFields,
  chunk_ref_indices: Data.Array(Data.Integer()),
});

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_01/Args` Arm 2 (`OversizedLeafBlake2b` Start). */
export const DaHashPreimageStep01OversizedLeafBlake2bStartArgsSchema =
  Data.Object({
    ...oversizedStep01CommonFields,
    total_length: Data.Integer(),
    batch_bytes: Data.Bytes(),
  });

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_01/Args` (Arms 0, 1, 2 Start). */
export const DaHashPreimageStep01ArgsSchema = Data.Enum([
  Data.Object({ NativeTxInclusionArgs: NativeTxInclusionArgsSchema }),
  Data.Object({
    OversizedLeafChunks: DaHashPreimageStep01OversizedLeafChunksArgsSchema,
  }),
  Data.Object({
    OversizedLeafBlake2b:
      DaHashPreimageStep01OversizedLeafBlake2bStartArgsSchema,
  }),
]);
export type DaHashPreimageStep01Args = Data.Static<
  typeof DaHashPreimageStep01ArgsSchema
>;
export const DaHashPreimageStep01Args = asDataType<DaHashPreimageStep01Args>(
  DaHashPreimageStep01ArgsSchema,
);

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_01/OversizedLeafBlake2bStep` (Constr 2, 3 fields). */
export const DaHashPreimageStep01OversizedLeafBlake2bStepArgsSchema =
  indexedConstructorObject(
    2,
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type DaHashPreimageStep01OversizedLeafBlake2bStepArgs = Data.Static<
  typeof DaHashPreimageStep01OversizedLeafBlake2bStepArgsSchema
>;

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_01/OversizedBlake2bState` (Constr 1, 4 fields). */
export const DaHashPreimageStep01OversizedBlake2bStateSchema =
  indexedConstructorObject(
    1,
    Data.Object({
      value_hash: H32Schema,
      chaining_value: Data.Bytes({ minLength: 64, maxLength: 64 }),
      cursor: Data.Integer(),
      total_length: Data.Integer(),
    }),
  );
export type DaHashPreimageStep01OversizedBlake2bState = Data.Static<
  typeof DaHashPreimageStep01OversizedBlake2bStateSchema
>;

export const DaHashPreimageStep01OversizedBlake2bDatumSchema =
  faultProofStepDatumSchema(DaHashPreimageStep01OversizedBlake2bStateSchema);
export type DaHashPreimageStep01OversizedBlake2bDatum = Data.Static<
  typeof DaHashPreimageStep01OversizedBlake2bDatumSchema
>;
export const DaHashPreimageStep01OversizedBlake2bDatum =
  asDataType<DaHashPreimageStep01OversizedBlake2bDatum>(
    DaHashPreimageStep01OversizedBlake2bDatumSchema,
  );

export const DaHashPreimageStep01OversizedBlake2bStepSpendRedeemerSchema =
  faultProofStepRedeemerSchema(
    DaHashPreimageStep01OversizedLeafBlake2bStepArgsSchema,
  );
export type DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer = Data.Static<
  typeof DaHashPreimageStep01OversizedBlake2bStepSpendRedeemerSchema
>;
export const DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer =
  asDataType<DaHashPreimageStep01OversizedBlake2bStepSpendRedeemer>(
    DaHashPreimageStep01OversizedBlake2bStepSpendRedeemerSchema,
  );

export const DaHashPreimageStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(DaHashPreimageStep01ArgsSchema);
export type DaHashPreimageStep01SpendRedeemer = Data.Static<
  typeof DaHashPreimageStep01SpendRedeemerSchema
>;
export const DaHashPreimageStep01SpendRedeemer =
  asDataType<DaHashPreimageStep01SpendRedeemer>(
    DaHashPreimageStep01SpendRedeemerSchema,
  );

/** Mirrors `midgard/fraud_proofs/da_hash_preimage/step_02.State`. */
export const DaHashPreimageStep02StateSchema = Data.Object({
  verdict: DaHashPreimageVerdictSchema,
});
export type DaHashPreimageStep02State = Data.Static<
  typeof DaHashPreimageStep02StateSchema
>;
export const DaHashPreimageStep02State = asDataType<DaHashPreimageStep02State>(
  DaHashPreimageStep02StateSchema,
);

export const DaHashPreimageStep02DatumSchema = faultProofStepDatumSchema(
  DaHashPreimageStep02StateSchema,
);
export type DaHashPreimageStep02Datum = Data.Static<
  typeof DaHashPreimageStep02DatumSchema
>;
export const DaHashPreimageStep02Datum = asDataType<DaHashPreimageStep02Datum>(
  DaHashPreimageStep02DatumSchema,
);

export const DaHashPreimageStep02ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
});

export const DaHashPreimageStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(DaHashPreimageStep02ArgsSchema);
export type DaHashPreimageStep02SpendRedeemer = Data.Static<
  typeof DaHashPreimageStep02SpendRedeemerSchema
>;
export const DaHashPreimageStep02SpendRedeemer =
  asDataType<DaHashPreimageStep02SpendRedeemer>(
    DaHashPreimageStep02SpendRedeemerSchema,
  );

export * from "./da-hash-preimage.counted-root.js";
