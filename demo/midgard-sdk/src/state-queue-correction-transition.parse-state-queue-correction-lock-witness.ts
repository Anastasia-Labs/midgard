import { CML, Data } from "@lucid-evolution/lucid";

import { MAX_COMMIT_BLOCKS } from "./da-commit-proof.js";
import {
  StateQueueRedeemer,
  type StateQueueRedeemer as StateQueueRedeemerType,
} from "./state-queue.js";
import {
  type DeriveStateQueueCorrectionTransitionInput,
  exactRecord,
  HEX_28,
  OUT_REF,
  parseCorrectionIdentity,
  parseStateQueueCorrectionLockDatum,
  type StateQueueCorrectionLockWitness,
  type StateQueueDeltaNode,
  type StateQueueTransitionDelta,
} from "./state-queue-correction-transition.state-queue-correction-lock-witness.js";

export const parseStateQueueCorrectionLockWitness = (
  value: unknown,
): StateQueueCorrectionLockWitness | null => {
  const kind =
    typeof value === "object" && value !== null && !Array.isArray(value)
      ? (value as { kind?: unknown }).kind
      : undefined;
  if (kind === "none") {
    return exactRecord(value, ["kind"]) === null ? null : { kind };
  }
  if (kind === "genesis") {
    const record = exactRecord(value, ["kind", "producedOutRef", "nextDatum"]);
    const nextDatum = parseStateQueueCorrectionLockDatum(record?.nextDatum);
    return record !== null &&
      typeof record.producedOutRef === "string" &&
      OUT_REF.test(record.producedOutRef) &&
      nextDatum !== null
      ? { kind, producedOutRef: record.producedOutRef, nextDatum }
      : null;
  }
  if (kind === "deinit") {
    const record = exactRecord(value, [
      "kind",
      "consumedOutRef",
      "previousDatum",
    ]);
    const previousDatum = parseStateQueueCorrectionLockDatum(
      record?.previousDatum,
    );
    return record !== null &&
      typeof record.consumedOutRef === "string" &&
      OUT_REF.test(record.consumedOutRef) &&
      previousDatum !== null
      ? { kind, consumedOutRef: record.consumedOutRef, previousDatum }
      : null;
  }
  if (kind === "idle_reference") {
    const record = exactRecord(value, ["kind", "referenceOutRef", "datum"]);
    const datum = parseStateQueueCorrectionLockDatum(record?.datum);
    return record !== null &&
      typeof record.referenceOutRef === "string" &&
      OUT_REF.test(record.referenceOutRef) &&
      datum !== null
      ? { kind, referenceOutRef: record.referenceOutRef, datum }
      : null;
  }
  if (kind === "correction_transition") {
    const record = exactRecord(value, [
      "kind",
      "consumedOutRef",
      "continuedOutRef",
      "targetHeaderHash",
      "correctionIdentity",
      "previousDatum",
      "nextDatum",
    ]);
    const correctionIdentity = parseCorrectionIdentity(
      record?.correctionIdentity,
    );
    const previousDatum = parseStateQueueCorrectionLockDatum(
      record?.previousDatum,
    );
    const nextDatum = parseStateQueueCorrectionLockDatum(record?.nextDatum);
    return record !== null &&
      typeof record.consumedOutRef === "string" &&
      OUT_REF.test(record.consumedOutRef) &&
      typeof record.continuedOutRef === "string" &&
      OUT_REF.test(record.continuedOutRef) &&
      typeof record.targetHeaderHash === "string" &&
      HEX_28.test(record.targetHeaderHash) &&
      correctionIdentity !== null &&
      previousDatum !== null &&
      nextDatum !== null
      ? {
          kind,
          consumedOutRef: record.consumedOutRef,
          continuedOutRef: record.continuedOutRef,
          targetHeaderHash: record.targetHeaderHash,
          correctionIdentity,
          previousDatum,
          nextDatum,
        }
      : null;
  }
  return null;
};

const parseDeltaNode = (value: unknown): StateQueueDeltaNode | null => {
  const node = exactRecord(value, ["headerHash", "outRef", "nextHeaderHash"]);
  if (
    node === null ||
    !(
      node.headerHash === null ||
      (typeof node.headerHash === "string" && HEX_28.test(node.headerHash))
    ) ||
    typeof node.outRef !== "string" ||
    !OUT_REF.test(node.outRef) ||
    !(
      node.nextHeaderHash === null ||
      (typeof node.nextHeaderHash === "string" &&
        HEX_28.test(node.nextHeaderHash))
    )
  ) {
    return null;
  }
  return Object.freeze({
    headerHash: node.headerHash as string | null,
    outRef: node.outRef,
    nextHeaderHash: node.nextHeaderHash as string | null,
  });
};

const parseDeltaNodeList = (
  value: unknown,
  limit: number,
): readonly StateQueueDeltaNode[] | null => {
  if (!Array.isArray(value) || value.length > limit) return null;
  const parsed: StateQueueDeltaNode[] = [];
  const seenRefs = new Set<string>();
  const seenKeys = new Set<string | null>();
  for (const candidate of value) {
    const node = parseDeltaNode(candidate);
    if (node === null) return null;
    const previous = parsed.at(-1);
    if (
      previous !== undefined &&
      (node.headerHash === null ||
        previous.nextHeaderHash !== node.headerHash ||
        seenRefs.has(node.outRef) ||
        seenKeys.has(node.headerHash))
    )
      return null;
    seenRefs.add(node.outRef);
    seenKeys.add(node.headerHash);
    parsed.push(node);
  }
  return Object.freeze(parsed);
};

export const parseStateQueueTransitionDelta = (
  value: unknown,
): StateQueueTransitionDelta | null => {
  const record = exactRecord(value, [
    "previousLength",
    "nextLength",
    "consumedNodes",
    "producedNodes",
  ]);
  if (
    record === null ||
    typeof record.previousLength !== "number" ||
    !Number.isSafeInteger(record.previousLength) ||
    record.previousLength < 0 ||
    typeof record.nextLength !== "number" ||
    !Number.isSafeInteger(record.nextLength) ||
    record.nextLength < 0
  ) {
    return null;
  }
  const consumedNodes = parseDeltaNodeList(record.consumedNodes, 257);
  const producedNodes = parseDeltaNodeList(
    record.producedNodes,
    MAX_COMMIT_BLOCKS + 1,
  );
  if (consumedNodes === null || producedNodes === null) return null;
  if (
    record.nextLength !==
    record.previousLength - consumedNodes.length + producedNodes.length
  ) {
    return null;
  }
  return Object.freeze({
    previousLength: record.previousLength,
    nextLength: record.nextLength,
    consumedNodes,
    producedNodes,
  });
};

/**
 * Checks whether `cborHex` is a canonical encoding of `decoded` (either
 * Lucid's Plutus encoding or Cardano's canonical CBOR encoding), freeing the
 * temporary `CML.PlutusData` WASM handle when the fallback runs.
 */
export const isCanonicalStateQueueRedeemerCbor = (
  cborHex: string,
  decoded: StateQueueRedeemerType,
): boolean => {
  if (Data.to(decoded, StateQueueRedeemer) === cborHex) return true;
  const plutusData = CML.PlutusData.from_cbor_hex(cborHex);
  try {
    return plutusData.to_canonical_cbor_hex() === cborHex;
  } finally {
    plutusData.free();
  }
};

export const decodeStateQueueMintRedeemer = (
  input: DeriveStateQueueCorrectionTransitionInput,
): StateQueueRedeemerType | null => {
  const canonicalPolicies = [...input.mintPolicyIds].sort();
  if (
    canonicalPolicies.length !== input.mintPolicyIds.length ||
    !canonicalPolicies.every(
      (policyId, index) =>
        HEX_28.test(policyId) && policyId === input.mintPolicyIds[index],
    ) ||
    new Set(canonicalPolicies).size !== canonicalPolicies.length
  ) {
    return null;
  }
  const policyIndex = canonicalPolicies.indexOf(input.stateQueuePolicyId);
  const matches = input.redeemers.filter(
    (redeemer) =>
      redeemer.purpose === "mint" && redeemer.index === policyIndex.toString(),
  );
  if (policyIndex < 0 || matches.length !== 1) {
    return null;
  }
  try {
    const decoded = Data.from(
      matches[0]!.cborHex,
      StateQueueRedeemer,
    ) as StateQueueRedeemerType;
    return isCanonicalStateQueueRedeemerCbor(matches[0]!.cborHex, decoded)
      ? decoded
      : null;
  } catch {
    return null;
  }
};

/** Normalizes `RemoveUnavailableBlockAfterTimeout` removal approaches (valid anywhere in the queue). */
export const timeoutRemoval = (decoded: StateQueueRedeemerType) => {
  if (typeof decoded !== "object" || decoded === null) return null;
  if ("RemoveUnavailableBlockAfterTimeout" in decoded) {
    const timeout = decoded.RemoveUnavailableBlockAfterTimeout;
    const approach = timeout.removal_approach;
    return "PruneUnavailableBlockDescendant" in approach
      ? {
          target: timeout.unavailable_header_hash,
          name: "PruneUnavailableBlockDescendant" as const,
          prune: true,
          anchor:
            approach.PruneUnavailableBlockDescendant
              .unavailable_node_input_outref,
          outputIndex:
            approach.PruneUnavailableBlockDescendant
              .unavailable_node_output_index,
        }
      : {
          target: timeout.unavailable_header_hash,
          name: "RemoveLastUnavailableBlock" as const,
          prune: false,
          anchor: approach.RemoveLastUnavailableBlock.predecessor_input_outref,
          outputIndex:
            approach.RemoveLastUnavailableBlock.predecessor_output_index,
        };
  }
  return null;
};

export const outputReferenceLabel = (reference: {
  readonly transactionId: string;
  readonly outputIndex: bigint;
}): string => `${reference.transactionId}#${reference.outputIndex.toString()}`;
