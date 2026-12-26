/**
 * Arm 3 (`MalformedCountedRootLeaf`) schemas and total TypeScript adjudicator
 * for `da_hash_preimage/step_01` (NIFP-08 + malformed `OperatorVerdictV1`
 * shape in `forced_transactions_root`).
 *
 * Mirrors `onchain/plutarch/src/Midgard/FaultProof/DaHashPreimage.hs`
 * (`pcountedDomainInfo`, `pisValidCountedRootLeaf`, Arm 3 `subArm 0/1/2`).
 */
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Constr, Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import {
  faultProofStepRedeemerSchema,
  MembershipCarriageSchema,
} from "./native.js";

/** Arm-3 `domainTag` mapping for the 5 non-`transactions_root` counted header tries. */
export const DA_HASH_PREIMAGE_COUNTED_ROOT_DOMAINS = Object.freeze({
  deposits: 0,
  withdrawals: 1,
  forced: 2,
  transitionTrace: 3,
  eventToStep: 4,
} as const);

export type DaHashPreimageCountedRootDomainTag = 0 | 1 | 2 | 3 | 4;

/**
 * Maximum valid canonical serialized byte length per Arm-3 `domainTag` (0..4):
 * - 0 (`deposits`): 16,384 B (hard Cardano L1 maxTxSize bound)
 * - 1 (`withdrawals`): 16,384 B (hard Cardano L1 maxTxSize bound)
 * - 2 (`forced`): 1,024 B
 * - 3 (`transitionTrace`): 512 B
 * - 4 (`eventToStep`): 64 B
 */
export const DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES = Object.freeze([
  16_384, 16_384, 1_024, 512, 64,
] as const);

/** Exact field arity of each of the 49 `RejectionReasonV1` constructors (0..48). */
export const DA_HASH_PREIMAGE_REJECTION_REASON_ARITY: readonly number[] =
  Object.freeze(
    Array.from({ length: 49 }, (_, r) => {
      if (
        r === 2 ||
        r === 4 ||
        r === 5 ||
        r === 6 ||
        r === 14 ||
        r === 15 ||
        r === 17 ||
        r === 39 ||
        r === 46
      ) {
        return 0;
      }
      if (
        r === 1 ||
        (r >= 18 && r <= 22) ||
        r === 31 ||
        r === 32 ||
        (r >= 35 && r <= 38) ||
        (r >= 40 && r <= 43)
      ) {
        return 2;
      }
      if (r === 3) return 4;
      if (r === 48) return 3;
      return 1;
    }),
  );

const isBytes = (value: unknown): value is string => typeof value === "string";
const isBytesLen = (value: unknown, bytes: number): value is string =>
  typeof value === "string" && value.length === bytes * 2;
const isInt = (value: unknown): value is bigint => typeof value === "bigint";
const isNonNegInt = (value: unknown): value is bigint =>
  typeof value === "bigint" && value >= 0n;
const isConstr = (value: unknown): value is Constr<Data> =>
  value instanceof Constr;
const isConstrOf = (value: unknown, index: number, arity?: number): boolean =>
  isConstr(value) &&
  value.index === index &&
  (arity === undefined || value.fields.length === arity);

/**
 * Total minimal canonical outer schema check for the 5 non-`transactions_root`
 * counted header tries (`domainTag` 0..4), mirroring `pisValidCountedRootLeaf`
 * in `DaHashPreimage.hs`. Never throws on malformed Plutus Data.
 */
export const isValidCountedRootLeafData = (
  domainTag: DaHashPreimageCountedRootDomainTag,
  value: Data,
): boolean => {
  if (!isConstr(value) || value.index !== 0) return false;
  const fs = value.fields;
  switch (domainTag) {
    case 0: {
      // DepositInfo = Constr 0 [l2_address, l2_network_id, l2_datum]
      if (fs.length !== 3) return false;
      const [addrD, netD, datD] = fs;
      return (
        isConstrOf(addrD, 0, 2) &&
        (netD === 0n || netD === 1n) &&
        (isConstrOf(datD, 0, 1) || isConstrOf(datD, 1, 0))
      );
    }
    case 1: {
      // WithdrawalInfo = Constr 0 [body, signature, validity]
      if (fs.length !== 3) return false;
      const [bodyD, sigD, valD] = fs;
      if (
        !isConstrOf(bodyD, 0, 5) ||
        !Array.isArray(sigD) ||
        sigD.length !== 2 ||
        !isBytes(sigD[0]) ||
        !isBytes(sigD[1]) ||
        !isConstr(valD)
      ) {
        return false;
      }
      if (valD.index < 0 || valD.index > 7) return false;
      if (valD.index === 2) {
        return valD.fields.length === 1 && isBytesLen(valD.fields[0], 32);
      }
      return valD.fields.length === 0;
    }
    case 2: {
      // ForcedInclusionTxV1 = Constr 0 [B(32), Constr 0 [B, B, B], OperatorVerdictV1]
      if (fs.length !== 3) return false;
      const [txD, srcD, verD] = fs;
      if (!isBytesLen(txD, 32)) return false;
      if (!isConstrOf(srcD, 0, 3)) return false;
      const srcFs = (srcD as Constr<Data>).fields;
      if (!isBytes(srcFs[0]) || !isBytes(srcFs[1]) || !isBytes(srcFs[2])) {
        return false;
      }
      if (!isConstr(verD)) return false;
      if (verD.index === 0) return verD.fields.length === 0;
      if (verD.index !== 1 || verD.fields.length !== 1) return false;
      const reasonD = verD.fields[0];
      if (!isConstr(reasonD) || reasonD.index < 0 || reasonD.index > 48) {
        return false;
      }
      const expectedArity =
        DA_HASH_PREIMAGE_REJECTION_REASON_ARITY[reasonD.index]!;
      if (reasonD.fields.length !== expectedArity) return false;
      if (!reasonD.fields.every((field) => isInt(field))) return false;
      if (reasonD.index === 48) {
        const itemKind = reasonD.fields[0];
        return itemKind === 0n || itemKind === 1n;
      }
      return true;
    }
    case 3: {
      // TransitionStepV1 = Constr 0 [I 1, I stepIdx, eventKey, phase, B(32), B(32), I preFees, I postFees]
      if (fs.length !== 8) return false;
      const [verD, idxD, evKeyD, phaseD, preD, postD, preFD, postFD] = fs;
      if (verD !== 1n || !isNonNegInt(idxD)) return false;
      if (!isConstr(evKeyD) || evKeyD.index < 0 || evKeyD.index > 3) {
        return false;
      }
      if (evKeyD.fields.length !== 1) return false;
      const kf = evKeyD.fields[0];
      const keyOk =
        evKeyD.index === 2 ? isBytesLen(kf, 32) : isConstrOf(kf, 0, 2);
      return (
        keyOk &&
        isConstrOf(phaseD, evKeyD.index, 0) &&
        isBytesLen(preD, 32) &&
        isBytesLen(postD, 32) &&
        isNonNegInt(preFD) &&
        isNonNegInt(postFD)
      );
    }
    case 4: {
      // EventToStepValue = Constr 0 [I stepIdx, phase]
      if (fs.length !== 2) return false;
      const [idxD, phaseD] = fs;
      return (
        isNonNegInt(idxD) &&
        isConstr(phaseD) &&
        phaseD.index >= 0 &&
        phaseD.index <= 3 &&
        phaseD.fields.length === 0
      );
    }
    default:
      return false;
  }
};

export type DaHashPreimageCountedRootFaultReason =
  | "OversizedLeaf"
  | "UndecodableData"
  | "NonCanonicalDataCbor"
  | "MalformedLeafSchema";

export type DaHashPreimageCountedRootAdjudication = Readonly<{
  domainTag: DaHashPreimageCountedRootDomainTag;
  isViolation: boolean;
  reason: DaHashPreimageCountedRootFaultReason | null;
  verdict: "MalformedSource" | "NoViolation";
}>;

/**
 * Total TypeScript adjudicator for Arm 3 (`MalformedCountedRootLeaf`), matching
 * `DaHashPreimage.hs` Arm 3 (`subArm 0/1/2`).
 */
export const adjudicateCountedRootLeaf = ({
  domainTag,
  leafBytes,
}: {
  readonly domainTag: DaHashPreimageCountedRootDomainTag;
  readonly leafBytes: Uint8Array;
}): DaHashPreimageCountedRootAdjudication => {
  const maxValid = DA_HASH_PREIMAGE_COUNTED_ROOT_MAX_BYTES[domainTag];
  if (leafBytes.length > maxValid) {
    return Object.freeze({
      domainTag,
      isViolation: true,
      reason: "OversizedLeaf",
      verdict: "MalformedSource",
    });
  }
  const leafHex = Buffer.from(leafBytes).toString("hex");
  let decoded: Data;
  try {
    decoded = Data.from(leafHex);
  } catch {
    return Object.freeze({
      domainTag,
      isViolation: true,
      reason: "UndecodableData",
      verdict: "MalformedSource",
    });
  }
  if (Data.to(decoded) !== leafHex) {
    return Object.freeze({
      domainTag,
      isViolation: true,
      reason: "NonCanonicalDataCbor",
      verdict: "MalformedSource",
    });
  }
  if (!isValidCountedRootLeafData(domainTag, decoded)) {
    return Object.freeze({
      domainTag,
      isViolation: true,
      reason: "MalformedLeafSchema",
      verdict: "MalformedSource",
    });
  }
  return Object.freeze({
    domainTag,
    isViolation: false,
    reason: null,
    verdict: "NoViolation",
  });
};

// ## Arm 3 (`Constr 3`) on-chain redeemer schemas (positional agreement with `DaHashPreimage.hs`)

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

const countedRootCommonFields = {
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  sub_arm: Data.Integer(),
  domain_tag: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  state_queue_node_ref_input_index: Data.Integer(),
  key: Data.Bytes(),
  value_hash: H32Schema,
  phas_root: H32Schema,
  membership_by_hash: MembershipCarriageSchema,
};

/** Arm 3 `subArm 0`: bounded/chunked leaf (`Constr 3`, 11 fields, `sub_arm = 0n`). */
export const DaHashPreimageStep01CountedRootChunksArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      ...countedRootCommonFields,
      chunk_ref_indices: Data.Array(Data.Integer()),
    }),
  );
export type DaHashPreimageStep01CountedRootChunksArgs = Data.Static<
  typeof DaHashPreimageStep01CountedRootChunksArgsSchema
>;
export const DaHashPreimageStep01CountedRootChunksSpendRedeemerSchema =
  faultProofStepRedeemerSchema(DaHashPreimageStep01CountedRootChunksArgsSchema);
export type DaHashPreimageStep01CountedRootChunksSpendRedeemer = Data.Static<
  typeof DaHashPreimageStep01CountedRootChunksSpendRedeemerSchema
>;
export const DaHashPreimageStep01CountedRootChunksSpendRedeemer =
  asDataType<DaHashPreimageStep01CountedRootChunksSpendRedeemer>(
    DaHashPreimageStep01CountedRootChunksSpendRedeemerSchema,
  );

/** Arm 3 `subArm 1` Start: streaming Blake2b-256 oversized leaf (`Constr 3`, 12 fields, `sub_arm = 1n`). */
export const DaHashPreimageStep01CountedRootBlake2bStartArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      ...countedRootCommonFields,
      total_length: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type DaHashPreimageStep01CountedRootBlake2bStartArgs = Data.Static<
  typeof DaHashPreimageStep01CountedRootBlake2bStartArgsSchema
>;
export const DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemerSchema =
  faultProofStepRedeemerSchema(
    DaHashPreimageStep01CountedRootBlake2bStartArgsSchema,
  );
export type DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer =
  Data.Static<
    typeof DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemerSchema
  >;
export const DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer =
  asDataType<DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemer>(
    DaHashPreimageStep01CountedRootBlake2bStartSpendRedeemerSchema,
  );

/** Arm 3 `subArm 1` Step: streaming Blake2b-256 continuation (`Constr 3`, 4 fields, `sub_arm = 1n`). */
export const DaHashPreimageStep01CountedRootBlake2bStepArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      sub_arm: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type DaHashPreimageStep01CountedRootBlake2bStepArgs = Data.Static<
  typeof DaHashPreimageStep01CountedRootBlake2bStepArgsSchema
>;
export const DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemerSchema =
  faultProofStepRedeemerSchema(
    DaHashPreimageStep01CountedRootBlake2bStepArgsSchema,
  );
export type DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer =
  Data.Static<
    typeof DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemerSchema
  >;
export const DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer =
  asDataType<DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemer>(
    DaHashPreimageStep01CountedRootBlake2bStepSpendRedeemerSchema,
  );

/** Arm 3 `subArm 2`: ref-input inline Data leaf (`Constr 3`, 11 fields, `sub_arm = 2n`). */
export const DaHashPreimageStep01CountedRootInlineDataArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      ...countedRootCommonFields,
      data_ref_input_index: Data.Integer(),
    }),
  );
export type DaHashPreimageStep01CountedRootInlineDataArgs = Data.Static<
  typeof DaHashPreimageStep01CountedRootInlineDataArgsSchema
>;
export const DaHashPreimageStep01CountedRootInlineDataSpendRedeemerSchema =
  faultProofStepRedeemerSchema(
    DaHashPreimageStep01CountedRootInlineDataArgsSchema,
  );
export type DaHashPreimageStep01CountedRootInlineDataSpendRedeemer =
  Data.Static<
    typeof DaHashPreimageStep01CountedRootInlineDataSpendRedeemerSchema
  >;
export const DaHashPreimageStep01CountedRootInlineDataSpendRedeemer =
  asDataType<DaHashPreimageStep01CountedRootInlineDataSpendRedeemer>(
    DaHashPreimageStep01CountedRootInlineDataSpendRedeemerSchema,
  );
