/**
 * File loaders and strict parsers for `--proof-file` and `--da-payload-file`
 * (with its `--committed-header` and `--header-hash`) used by permissionless
 * `midgard-user claim-payout`.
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

const readInput = async (path: string, option: string): Promise<Buffer> => {
  try {
    return await readFile(path);
  } catch (cause) {
    return refuse(
      `Cannot read ${option} ${path}: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
};

/**
 * A block's withdrawals from its DA block bytes, with the MMR leaf roots from
 * its header, which must hash to `headerHash`. The claim compares the
 * withdrawals root the file's withdrawals build with the header's when it
 * verifies the membership proof against that leaf.
 */
export const loadDaPayloadFile = async ({
  daPayloadPath,
  committedHeaderPath,
  headerHash,
}: {
  readonly daPayloadPath: string;
  readonly committedHeaderPath: string;
  readonly headerHash: string;
}): Promise<LoadedDaPayload> => {
  const [blockBytes, headerCbor] = await Promise.all([
    readInput(daPayloadPath, "--da-payload-file"),
    readInput(committedHeaderPath, "--committed-header"),
  ]);
  let view: SDKDa.DaBlockView;
  try {
    view = await SDKDa.decodeDaBlockView(blockBytes);
  } catch (cause) {
    return refuse(
      `Cannot decode --da-payload-file ${daPayloadPath} as Midgard DA block bytes: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  let header: SDKCore.Header;
  try {
    header = SDKCore.decodeHeaderCbor(headerCbor);
  } catch (cause) {
    return refuse(
      `Cannot decode --committed-header ${committedHeaderPath} as a Midgard block header: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  const committedHash = await Effect.runPromise(
    SDKCore.hashBlockHeader(header),
  );
  if (committedHash !== headerHash.trim().toLowerCase()) {
    return refuse(
      `--committed-header hashes to ${committedHash}, not --header-hash ${headerHash}.`,
    );
  }
  const withdrawals = view.withdrawals.map(
    ([id, info]) => [id.toLowerCase(), info.toLowerCase()] as const,
  );
  return {
    headerHash: committedHash,
    withdrawalsRoot: header.withdrawalsRoot.toLowerCase(),
    forcedTransactionsRoot: header.forcedTransactionsRoot.toLowerCase(),
    withdrawals,
    withdrawalByEventId: new Map(withdrawals),
  };
};
