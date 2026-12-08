/**
 * File loaders and strict parsers for `--proof-file` and `--da-payload-file`
 * used by permissionless `midgard-user claim-payout`.
 */
import { readFile } from "node:fs/promises";

import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { refuse } from "./options.js";

export type InvalidWithdrawalValidity = Exclude<
  SDKCore.WithdrawalValidity,
  "WithdrawalIsValid"
>;

export type ResolvedEventProof = Readonly<{
  headerHash: string;
  phasRoot: string;
  count: bigint;
  proof: SDKCore.Proof;
  validity?: SDKCore.WithdrawalValidity;
}>;

export type ParsedProofFile = Readonly<{
  withdrawal: ResolvedEventProof;
  mmrProof: SDKCore.EventBlockProof;
}>;

export type LoadedDaPayload = Readonly<{
  headerHash: string;
  withdrawalsRoot: string;
  forcedTransactionsRoot: string;
  withdrawals: readonly (readonly [string, string])[];
  withdrawalByEventId: ReadonlyMap<string, string>;
}>;

const isFixedLowerHex = (v: unknown, bytes: number): v is string =>
  typeof v === "string" && v.length === bytes * 2 && /^[0-9a-f]+$/u.test(v);

const isEvenLowerHex = (v: unknown): v is string =>
  typeof v === "string" &&
  v.length > 0 &&
  v.length % 2 === 0 &&
  /^[0-9a-f]+$/u.test(v);

export const formatWithdrawalValidity = (
  v: SDKCore.WithdrawalValidity,
): string =>
  typeof v === "string"
    ? v
    : `SpentWithdrawalUtxo(${v.SpentWithdrawalUtxo.l2_tx_id})`;

const parsePositiveCount = (raw: unknown, label: string): bigint => {
  if (typeof raw === "number" && Number.isSafeInteger(raw) && raw > 0) {
    return BigInt(raw);
  }
  if (typeof raw === "string" && /^[1-9][0-9]*$/u.test(raw)) return BigInt(raw);
  return refuse(`${label} must be a positive integer.`);
};

export const parseValidity = (
  raw: unknown,
  rawCbor: unknown,
  label: string,
): SDKCore.WithdrawalValidity | undefined => {
  if (typeof rawCbor === "string" && rawCbor.trim().length > 0) {
    const hex = rawCbor.trim().toLowerCase();
    if (!isEvenLowerHex(hex)) return refuse(`${label}Cbor must be hex.`);
    try {
      return Data.from(hex, SDKCore.WithdrawalValidity);
    } catch {
      return refuse(`Invalid ${label}Cbor: ${hex}.`);
    }
  }
  if (raw === undefined || raw === null) return undefined;
  try {
    const encoded = Data.to(
      raw as SDKCore.WithdrawalValidity,
      SDKCore.WithdrawalValidity,
    );
    return Data.from(encoded, SDKCore.WithdrawalValidity);
  } catch {
    return refuse(`Unknown ${label}: ${JSON.stringify(raw)}.`);
  }
};

export const decodeProofCbor = (
  cborHex: unknown,
  label: string,
): SDKCore.Proof => {
  if (!isEvenLowerHex(cborHex)) {
    return refuse(`${label} must be non-empty even-length lowercase hex CBOR.`);
  }
  try {
    return Data.from(cborHex, SDKCore.Proof);
  } catch (cause) {
    return refuse(
      `Failed to decode ${label} as MPF Proof: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
};

const parseProofRecord = (raw: unknown, label: string): ResolvedEventProof => {
  if (typeof raw !== "object" || raw === null) {
    return refuse(`${label} must be a JSON object.`);
  }
  const obj = raw as Record<string, unknown>;
  const headerHash =
    typeof obj.headerHash === "string"
      ? obj.headerHash.trim().toLowerCase()
      : "";
  const phasRoot =
    typeof obj.phasRoot === "string" ? obj.phasRoot.trim().toLowerCase() : "";
  if (!isFixedLowerHex(headerHash, 28)) {
    return refuse(`${label}.headerHash must be 28-byte lowercase hex.`);
  }
  if (!isFixedLowerHex(phasRoot, 32)) {
    return refuse(`${label}.phasRoot must be 32-byte lowercase hex.`);
  }
  const count = parsePositiveCount(obj.count, `${label}.count`);
  const proofCbor =
    typeof obj.proofCbor === "string" ? obj.proofCbor.trim().toLowerCase() : "";
  const proof = decodeProofCbor(proofCbor, `${label}.proofCbor`);
  const validity = parseValidity(
    obj.validity,
    obj.validityCbor,
    `${label}.validity`,
  );
  return {
    headerHash,
    phasRoot,
    count,
    proof,
    ...(validity === undefined ? {} : { validity }),
  };
};

const parseEventBlockProofRecord = (
  raw: unknown,
  label: string,
): SDKCore.EventBlockProof => {
  try {
    return SDKCore.parseEventBlockProofJson(raw, label);
  } catch (cause) {
    return refuse(cause instanceof Error ? cause.message : String(cause));
  }
};

export const loadProofFile = async (path: string): Promise<ParsedProofFile> => {
  let raw: unknown;
  try {
    raw = JSON.parse(await readFile(path, "utf8"));
  } catch (cause) {
    return refuse(
      `Cannot read --proof-file ${path}: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  const withdrawal = parseProofRecord(raw, "--proof-file");
  const mmrProof = parseEventBlockProofRecord(
    (raw as Record<string, unknown>).mmrProof,
    "--proof-file.mmrProof",
  );
  return { withdrawal, mmrProof };
};

export const loadDaPayloadFile = async (
  path: string,
): Promise<LoadedDaPayload> => {
  let bytes: Buffer;
  try {
    bytes = await readFile(path);
  } catch (cause) {
    return refuse(
      `Cannot read --da-payload-file ${path}: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  let payload: SDKDa.DaPayload;
  try {
    payload = SDKDa.decodeDaPayload(bytes);
  } catch (cause) {
    return refuse(
      `Cannot decode --da-payload-file ${path} as a Midgard DA payload: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  const headerHash = await Effect.runPromise(
    SDKCore.hashBlockHeader(payload.block_body.header),
  );
  const withdrawals = payload.block_body.withdrawals.map(
    ([id, info]) => [id.toLowerCase(), info.toLowerCase()] as const,
  );
  return {
    headerHash,
    withdrawalsRoot: payload.block_body.header.withdrawalsRoot.toLowerCase(),
    forcedTransactionsRoot:
      payload.block_body.header.forcedTransactionsRoot.toLowerCase(),
    withdrawals,
    withdrawalByEventId: new Map(withdrawals),
  };
};
