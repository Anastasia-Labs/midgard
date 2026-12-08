import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  buildCountedRoot,
  keyValuePhasProof,
} from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { ProjectionReadStmts } from "./read-stmts.js";
import { isReplicaHeadLevel } from "./schema.js";
import {
  type BlockEventEntryRow,
  type ProjectedDepositRow,
  type ProjectedWithdrawalRow,
  toBuffer,
} from "./types.js";

export type EventMembershipProofPayload = Readonly<{
  phasRoot: string;
  count: string;
  proofCbor: string;
}>;

const queryBlockEvents = (
  stmt: ProjectionReadStmts["selectDepositsByHeader"],
  headerHash: Buffer,
  infoCol: "deposit_info_cbor" | "withdrawal_info_cbor",
): readonly BlockEventEntryRow[] => {
  const rows = stmt.all(headerHash) as Record<string, unknown>[];
  return rows.map((row) => ({
    eventId: toBuffer(row.event_id),
    infoCbor: toBuffer(row[infoCol]),
  }));
};

export const queryDepositProjectionRow = (
  stmts: ProjectionReadStmts,
  eventId: Buffer,
): ProjectedDepositRow | undefined => {
  const row = stmts.selectDepositByEventId.get(eventId) as
    | {
        header_hash: Uint8Array;
        deposit_info_cbor: Uint8Array;
        head_level: string;
        deposits_root: Uint8Array;
      }
    | undefined;
  return row === undefined
    ? undefined
    : {
        headerHashHex: toBuffer(row.header_hash).toString("hex"),
        headLevel: isReplicaHeadLevel(row.head_level)
          ? row.head_level
          : "landed",
        depositsRootHex: toBuffer(row.deposits_root).toString("hex"),
        depositInfoCborHex: toBuffer(row.deposit_info_cbor).toString("hex"),
      };
};

export const queryBlockDepositEntryRows = (
  stmts: ProjectionReadStmts,
  headerHash: Buffer,
): readonly BlockEventEntryRow[] =>
  queryBlockEvents(
    stmts.selectDepositsByHeader,
    headerHash,
    "deposit_info_cbor",
  );

export const queryWithdrawalProjectionRow = (
  stmts: ProjectionReadStmts,
  eventId: Buffer,
): ProjectedWithdrawalRow | undefined => {
  const row = stmts.selectWithdrawalByEventId.get(eventId) as
    | {
        header_hash: Uint8Array;
        withdrawal_info_cbor: Uint8Array;
        head_level: string;
        withdrawals_root: Uint8Array;
      }
    | undefined;
  return row === undefined
    ? undefined
    : {
        headerHashHex: toBuffer(row.header_hash).toString("hex"),
        headLevel: isReplicaHeadLevel(row.head_level)
          ? row.head_level
          : "landed",
        withdrawalsRootHex: toBuffer(row.withdrawals_root).toString("hex"),
        withdrawalInfoCborHex: toBuffer(row.withdrawal_info_cbor).toString(
          "hex",
        ),
      };
};

export const queryBlockWithdrawalEntryRows = (
  stmts: ProjectionReadStmts,
  headerHash: Buffer,
): readonly BlockEventEntryRow[] =>
  queryBlockEvents(
    stmts.selectWithdrawalsByHeader,
    headerHash,
    "withdrawal_info_cbor",
  );

/**
 * Computes an on-demand counted-MPF membership proof for a deposit or
 * withdrawal leaf inside a projected block, verifying the computed counted
 * root matches the block header's committed root before returning.
 */
export const computeEventMembershipProof = async (input: {
  readonly domain: SDK.RootDomain;
  readonly expectedRootHex: string;
  readonly entries: readonly BlockEventEntryRow[];
  readonly eventId: Buffer;
  readonly infoCbor: Buffer;
}): Promise<EventMembershipProofPayload | null> => {
  const { domain, expectedRootHex, entries, eventId, infoCbor } = input;
  if (
    entries.length === 0 ||
    infoCbor.length === 0 ||
    expectedRootHex.length !== 64 ||
    entries.some((entry) => entry.infoCbor.length === 0)
  ) {
    return null;
  }
  const tree = await buildCountedRoot(
    domain,
    entries.map((entry) => ({
      key: entry.eventId,
      value: entry.infoCbor,
    })),
  );
  if (tree.root !== expectedRootHex.toLowerCase()) {
    return null;
  }
  const proof = await keyValuePhasProof(
    { ...tree, root: tree.phasRoot },
    eventId,
    infoCbor,
  );
  return {
    phasRoot: tree.phasRoot,
    count: tree.count.toString(),
    proofCbor: Data.to(proof, SDK.Proof),
  };
};

/**
 * Extracts the exact validity CBOR (field 2 of `WithdrawalInfo`) and decoded
 * validity tag name without re-serializing maps.
 */
export const decodeWithdrawalValidityFields = (
  withdrawalInfoCborHex: string,
): Readonly<{ validity: string | null; validityCbor: string | null }> => {
  if (withdrawalInfoCborHex.length === 0) {
    return { validity: null, validityCbor: null };
  }
  try {
    const validityCbor = plutusConstrFieldCbor(withdrawalInfoCborHex, [2]);
    const decoded = Data.from(validityCbor, SDK.WithdrawalValidity);
    const validity =
      typeof decoded === "string"
        ? decoded
        : typeof decoded === "object" && decoded !== null
          ? (Object.keys(decoded)[0] ?? null)
          : null;
    return { validity, validityCbor };
  } catch {
    return { validity: null, validityCbor: null };
  }
};
