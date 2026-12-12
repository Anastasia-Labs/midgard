import {
  buildEventBlockProof,
  EMPTY_MERKLE_TREE_ROOT,
  type EventBlockProofJson,
  eventBlockProofToJson,
  headerNeedsMmrEntry,
  type MmrLeafInput,
} from "@al-ft/midgard-core/mmr";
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
): readonly BlockEventEntryRow[] => {
  const rows = stmts.selectWithdrawalsByHeader.all(headerHash) as {
    event_id: Uint8Array;
    withdrawal_info_cbor: Uint8Array;
  }[];
  return rows.map((row) => ({
    eventId: toBuffer(row.event_id),
    infoCbor: toBuffer(row.withdrawal_info_cbor),
  }));
};

type CachedMergedMmr =
  | { readonly complete: false }
  | {
      readonly complete: true;
      readonly leaves: readonly MmrLeafInput[];
      readonly leafIndexByHeader: ReadonlyMap<string, number>;
      readonly proofByHeader: Map<string, EventBlockProofJson>;
    };

/**
 * Lazily loads merged (`head_rank >= 2`) MMR leaves once per merged-tip epoch
 * and caches per-block `EventBlockProofJson` payloads until invalidated by a
 * merge, rollback, or snapshot bootstrap.
 */
export class MergedMmrProofCache {
  private state: CachedMergedMmr | undefined;

  invalidate(): void {
    this.state = undefined;
  }

  queryProof(
    stmts: ProjectionReadStmts,
    anchorHeaderHash: string | undefined,
    targetHeaderHashHex: string,
  ): EventBlockProofJson | null {
    if (anchorHeaderHash !== SDK.GENESIS_HEADER_HASH) return null;
    if (this.state === undefined) {
      this.state = this.load(stmts);
    }
    if (!this.state.complete) return null;
    const normalizedTarget = targetHeaderHashHex.toLowerCase();
    const cached = this.state.proofByHeader.get(normalizedTarget);
    if (cached !== undefined) return cached;
    const leafIndex = this.state.leafIndexByHeader.get(normalizedTarget);
    if (leafIndex === undefined) return null;
    const json = eventBlockProofToJson(
      buildEventBlockProof(this.state.leaves, leafIndex),
    );
    this.state.proofByHeader.set(normalizedTarget, json);
    return json;
  }

  private load(stmts: ProjectionReadStmts): CachedMergedMmr {
    const rows = stmts.selectMergedMmrCandidateBlocksAsc.all() as {
      header_hash: Uint8Array;
      withdrawals_root: Uint8Array;
      forced_transactions_root: Uint8Array;
      forced_transaction_count: number;
    }[];
    const leaves: MmrLeafInput[] = [];
    const leafIndexByHeader = new Map<string, number>();
    for (const row of rows) {
      const withdrawalsRootBuf = toBuffer(row.withdrawals_root);
      const forcedRootBuf = toBuffer(row.forced_transactions_root);
      if (withdrawalsRootBuf.length !== 32) return { complete: false };
      let forcedTransactionsRoot: string;
      if (forcedRootBuf.length === 32) {
        forcedTransactionsRoot = forcedRootBuf.toString("hex");
      } else if (
        forcedRootBuf.length === 0 &&
        Number(row.forced_transaction_count) === 0
      ) {
        forcedTransactionsRoot = EMPTY_MERKLE_TREE_ROOT;
      } else {
        return { complete: false };
      }
      const withdrawalsRoot = withdrawalsRootBuf.toString("hex");
      if (!headerNeedsMmrEntry(withdrawalsRoot, forcedTransactionsRoot)) {
        continue;
      }
      const headerHashHex = toBuffer(row.header_hash).toString("hex");
      leafIndexByHeader.set(headerHashHex, leaves.length);
      leaves.push({ withdrawalsRoot, forcedTransactionsRoot });
    }
    return {
      complete: true,
      leaves,
      leafIndexByHeader,
      proofByHeader: new Map(),
    };
  }
}

/**
 * Computes an on-demand counted-MPF membership proof for a withdrawal leaf
 * inside a projected block, verifying the computed counted root matches the
 * block header's committed root before returning.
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
    expectedRootHex.length !== 64 ||
    entries.length === 0 ||
    infoCbor.length === 0
  ) {
    return null;
  }
  const hasEntry = entries.some(
    (entry) => entry.eventId.equals(eventId) && entry.infoCbor.equals(infoCbor),
  );
  if (!hasEntry) return null;
  const tree = await buildCountedRoot(
    domain,
    entries.map((entry) => ({ key: entry.eventId, value: entry.infoCbor })),
  );
  if (tree.root !== expectedRootHex.toLowerCase() || tree.count <= 0n) {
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

export const decodeWithdrawalValidityFields = (
  withdrawalInfoCborHex: string | null,
): Readonly<{ validity: string | null; validityCbor: string | null }> => {
  if (withdrawalInfoCborHex === null || withdrawalInfoCborHex.length === 0) {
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
