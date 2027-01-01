import type { EventBlockProof } from "./mmr.js";
import { HEX_32_BYTES_REGEX } from "./mmr-primitives.js";

const NON_NEGATIVE_INT_REGEX = /^(?:0|[1-9][0-9]*)$/u;

export type EventBlockProofJson = Readonly<{
  withdrawalsRoot: string;
  forcedTransactionsRoot: string;
  pathBits: string;
  siblings: readonly string[];
  prefixPeaks: readonly string[];
  tailBag: string;
}>;

export const eventBlockProofToJson = (
  proof: EventBlockProof,
): EventBlockProofJson => ({
  withdrawalsRoot: proof.withdrawalsRoot,
  forcedTransactionsRoot: proof.forcedTransactionsRoot,
  pathBits: proof.pathBits.toString(),
  siblings: [...proof.siblings],
  prefixPeaks: [...proof.prefixPeaks],
  tailBag: proof.tailBag,
});

const parseHex32JsonField = (
  value: unknown,
  field: string,
  label: string,
): string => {
  if (typeof value !== "string") {
    throw new Error(`${label} ${field} must be a 32-byte hex string`);
  }
  const normalized = value.toLowerCase();
  if (!HEX_32_BYTES_REGEX.test(normalized)) {
    throw new Error(`${label} ${field} must be 32 hex bytes`);
  }
  return normalized;
};

const parseHex32JsonArray = (
  value: unknown,
  field: string,
  label: string,
): readonly string[] => {
  if (!Array.isArray(value)) {
    throw new Error(
      `${label} ${field} must be an array of 32-byte hex strings`,
    );
  }
  return value.map((item, idx) =>
    parseHex32JsonField(item, `${field}[${idx}]`, label),
  );
};

export const parseEventBlockProofJson = (
  raw: unknown,
  label = "EventBlockProof",
): EventBlockProof => {
  if (typeof raw !== "object" || raw === null || Array.isArray(raw)) {
    throw new Error(`${label} must be an object`);
  }
  const record = raw as Record<string, unknown>;
  const pathBitsRaw = record.pathBits;
  let pathBits: bigint;
  if (typeof pathBitsRaw === "bigint") {
    if (pathBitsRaw < 0n) {
      throw new Error(`${label} pathBits must be non-negative`);
    }
    pathBits = pathBitsRaw;
  } else if (
    typeof pathBitsRaw === "number" &&
    Number.isInteger(pathBitsRaw) &&
    pathBitsRaw >= 0
  ) {
    pathBits = BigInt(pathBitsRaw);
  } else if (
    typeof pathBitsRaw === "string" &&
    NON_NEGATIVE_INT_REGEX.test(pathBitsRaw)
  ) {
    pathBits = BigInt(pathBitsRaw);
  } else {
    throw new Error(`${label} pathBits must be a non-negative integer`);
  }
  return {
    withdrawalsRoot: parseHex32JsonField(
      record.withdrawalsRoot,
      "withdrawalsRoot",
      label,
    ),
    forcedTransactionsRoot: parseHex32JsonField(
      record.forcedTransactionsRoot,
      "forcedTransactionsRoot",
      label,
    ),
    pathBits,
    siblings: parseHex32JsonArray(record.siblings, "siblings", label),
    prefixPeaks: parseHex32JsonArray(record.prefixPeaks, "prefixPeaks", label),
    tailBag: parseHex32JsonField(record.tailBag, "tailBag", label),
  };
};
