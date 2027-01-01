import {
  MIDGARD_CEK_BLS_G1_MEMORY,
  MIDGARD_CEK_BLS_G2_MEMORY,
  MIDGARD_CEK_BLS_ML_RESULT_MEMORY,
  midgardCekBytesMemoryWords,
  midgardCekIntegerMemoryWords,
  midgardCekStringMemoryWords,
} from "./cek-memory-size.js";
import { commitSemanticData } from "./cek-proof.commit-semantic-data.js";
import {
  isSemanticCommittedLeaf,
  isSemanticConstr,
  isSemanticList,
  isSemanticMap,
  type SemanticConstantType,
  type SemanticDataValue,
} from "./cek-proof.program-material-task.js";

const MAX_VALUE_KEY_BYTES = 32;
const MIN_VALUE_QUANTITY = -(1n << 127n);
const MAX_VALUE_QUANTITY = (1n << 127n) - 1n;

const valueKeyFollows = (
  key: SemanticDataValue,
  previous: Buffer | undefined,
): Buffer | null => {
  if (typeof key !== "string") return null;
  const bytes = Buffer.from(key, "hex");
  if (bytes.length > MAX_VALUE_KEY_BYTES) return null;
  if (previous !== undefined && Buffer.compare(previous, bytes) >= 0) {
    return null;
  }
  return bytes;
};

const isCanonicalSemanticValue = (value: SemanticDataValue): boolean => {
  if (!isSemanticMap(value)) return false;
  let previousPolicy: Buffer | undefined;
  for (const [policy, tokens] of value.entries) {
    const policyBytes = valueKeyFollows(policy, previousPolicy);
    if (
      policyBytes === null ||
      !isSemanticMap(tokens) ||
      tokens.entries.length === 0
    ) {
      return false;
    }
    let previousToken: Buffer | undefined;
    for (const [token, quantity] of tokens.entries) {
      const tokenBytes = valueKeyFollows(token, previousToken);
      if (
        tokenBytes === null ||
        typeof quantity !== "bigint" ||
        quantity === 0n ||
        quantity < MIN_VALUE_QUANTITY ||
        quantity > MAX_VALUE_QUANTITY
      ) {
        return false;
      }
      previousToken = tokenBytes;
    }
    previousPolicy = policyBytes;
  }
  return true;
};

/** The node of a committed bytes leaf, past the direct payload bound. */
const committedBytesLeaf = (value: SemanticDataValue) =>
  isSemanticCommittedLeaf(value) && value.node.kind === "bytes"
    ? value.node
    : undefined;

/** The node of a committed integer leaf, past the direct payload bound. */
const committedIntegerLeaf = (value: SemanticDataValue) =>
  isSemanticCommittedLeaf(value) && value.node.kind === "integer"
    ? value.node
    : undefined;

export const semanticConstantPayloadMatchesType = (
  type: SemanticConstantType,
  value: SemanticDataValue,
): boolean => {
  if (type.kind === "integer") {
    return (
      typeof value === "bigint" || committedIntegerLeaf(value) !== undefined
    );
  }
  if (type.kind === "bytes") {
    return typeof value === "string" || committedBytesLeaf(value) !== undefined;
  }
  if (type.kind === "string") {
    // A committed leaf's text is the decoded script's, which is UTF-8.
    if (committedBytesLeaf(value) !== undefined) return true;
    if (typeof value !== "string") return false;
    try {
      const bytes = Buffer.from(value, "hex");
      const decoded = new TextDecoder("utf-8", {
        fatal: true,
        ignoreBOM: true,
      }).decode(bytes);
      return Buffer.from(decoded, "utf8").equals(bytes);
    } catch {
      return false;
    }
  }
  if (type.kind === "unit") {
    return (
      isSemanticConstr(value) &&
      value.constructor === 0n &&
      value.fields.length === 0
    );
  }
  if (type.kind === "boolean") {
    return (
      isSemanticConstr(value) &&
      (value.constructor === 0n || value.constructor === 1n) &&
      value.fields.length === 0
    );
  }
  if (type.kind === "list" || type.kind === "array") {
    return (
      isSemanticList(value) &&
      value.every((item) =>
        semanticConstantPayloadMatchesType(type.element, item),
      )
    );
  }
  if (type.kind === "pair") {
    return (
      isSemanticConstr(value) &&
      value.constructor === 0n &&
      value.fields.length === 2 &&
      semanticConstantPayloadMatchesType(type.first, value.fields[0]!) &&
      semanticConstantPayloadMatchesType(type.second, value.fields[1]!)
    );
  }
  if (type.kind === "data") return true;
  if (type.kind === "blsG1") {
    return typeof value === "string" && Buffer.from(value, "hex").length === 48;
  }
  if (type.kind === "blsG2") {
    return typeof value === "string" && Buffer.from(value, "hex").length === 96;
  }
  if (type.kind === "value") {
    return isCanonicalSemanticValue(value);
  }
  return false;
};

export const semanticConstantMemory = (
  type: SemanticConstantType,
  value: SemanticDataValue,
): bigint => {
  if (type.kind === "integer") {
    const leaf = committedIntegerLeaf(value);
    // An integer leaf's memory is four words over the integer's own.
    if (leaf !== undefined) return leaf.memory - 4n;
    if (typeof value !== "bigint") {
      throw new Error("CEK integer payload is not an integer");
    }
    return midgardCekIntegerMemoryWords(value);
  }
  if (type.kind === "bytes" || type.kind === "string") {
    const leaf = committedBytesLeaf(value);
    let length: number;
    if (leaf !== undefined) length = Number(leaf.bytesLength);
    else if (typeof value === "string") {
      length = Buffer.from(value, "hex").length;
    } else throw new Error("CEK bytes payload is not bytes");
    return type.kind === "string"
      ? midgardCekStringMemoryWords(length)
      : midgardCekBytesMemoryWords(length);
  }
  if (type.kind === "unit" || type.kind === "boolean") return 1n;
  if (type.kind === "list") {
    if (!isSemanticList(value)) {
      throw new Error("CEK list payload is not a list");
    }
    return value.reduce<bigint>(
      (total, item) => total + semanticConstantMemory(type.element, item),
      0n,
    );
  }
  if (type.kind === "pair") {
    if (
      !isSemanticConstr(value) ||
      value.constructor !== 0n ||
      value.fields.length !== 2
    ) {
      throw new Error("CEK pair payload is not a pair");
    }
    return (
      semanticConstantMemory(type.first, value.fields[0]!) +
      semanticConstantMemory(type.second, value.fields[1]!)
    );
  }
  if (type.kind === "array") {
    if (!isSemanticList(value)) {
      throw new Error("CEK array payload is not a list");
    }
    return BigInt(value.length);
  }
  if (type.kind === "value") {
    if (!isSemanticMap(value)) {
      throw new Error("CEK value payload is not a map");
    }
    let total = 0n;
    for (const [, tokens] of value.entries) {
      if (!isSemanticMap(tokens)) {
        throw new Error("CEK value token map is not a map");
      }
      total += BigInt(tokens.entries.length);
    }
    return total;
  }
  if (type.kind === "data") return commitSemanticData(value).memory;
  if (type.kind === "blsG1") return MIDGARD_CEK_BLS_G1_MEMORY;
  if (type.kind === "blsG2") return MIDGARD_CEK_BLS_G2_MEMORY;
  return MIDGARD_CEK_BLS_ML_RESULT_MEMORY;
};
