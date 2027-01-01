import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { DatabaseError } from "../database/utils/common.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { keyValuePhasRootAndProofs, MpfError } from "../mpf/index.js";
import { Database } from "../services/index.js";
import { readConfirmedMmrLeaves } from "../services/landed-state-queue.js";
import type { WithdrawalSettlementProofResolution } from "./event-settlement-proof.js";

/**
 * Batch-resolves withdrawal settlement proofs against an already-fetched live
 * `ConfirmedState` UTxO: reads `node_l1_confirmed_mmr_leaves` once, builds all
 * distinct `EventBlockProof`s in a single O(N) MMR pass, and builds one PHAS
 * scratch trie per distinct merged block instead of per withdrawal.
 *
 * Returns `null` for any withdrawal that is not yet projected, not yet merged
 * into the local MMR snapshot, or whose local MMR snapshot diverges from
 * `confirmed.state.mmrRoot`.
 */
export const resolveWithdrawalProofsBatchProgram = (
  eventIds: readonly Buffer[],
  confirmed: Readonly<{ utxo: UTxO; state: SDK.ConfirmedState }>,
): Effect.Effect<
  ReadonlyMap<string, WithdrawalSettlementProofResolution | null>,
  DatabaseError | MpfError,
  Database
> =>
  Effect.gen(function* () {
    const results = new Map<string, WithdrawalSettlementProofResolution | null>(
      eventIds.map((id) => [id.toString("hex"), null]),
    );
    if (eventIds.length === 0) return results;

    const entries = yield* WithdrawalsDB.retrieveByEventIds(eventIds);
    const byHeader = new Map<
      string,
      { headerHashBuf: Buffer; items: WithdrawalsDB.Entry[] }
    >();
    for (const entry of entries) {
      const headerHashBuf = entry[WithdrawalsDB.Columns.PROJECTED_HEADER_HASH];
      if (headerHashBuf === null) continue;
      const headerHex = headerHashBuf.toString("hex");
      let group = byHeader.get(headerHex);
      if (group === undefined) {
        group = { headerHashBuf, items: [] };
        byHeader.set(headerHex, group);
      }
      group.items.push(entry);
    }
    if (byHeader.size === 0) return results;

    const leaves = yield* readConfirmedMmrLeaves().pipe(
      Effect.catchAll(() => Effect.succeed([] as const)),
    );
    if (leaves.length === 0) return results;

    const leafIndexByHeader = new Map<string, number>();
    for (let i = 0; i < leaves.length; i += 1) {
      leafIndexByHeader.set(leaves[i]!.headerHash, i);
    }
    const matchedGroups: {
      headerHex: string;
      headerHashBuf: Buffer;
      leafIndex: number;
      items: WithdrawalsDB.Entry[];
    }[] = [];
    for (const [headerHex, group] of byHeader) {
      const leafIndex = leafIndexByHeader.get(headerHex);
      if (leafIndex !== undefined) {
        matchedGroups.push({
          headerHex,
          headerHashBuf: group.headerHashBuf,
          leafIndex,
          items: group.items,
        });
      }
    }
    if (matchedGroups.length === 0) return results;

    const mmrBatch = SDK.buildEventBlockProofs(
      leaves,
      matchedGroups.map((group) => group.leafIndex),
    );
    if (mmrBatch.mmrRoot !== confirmed.state.mmrRoot.toLowerCase()) {
      return results;
    }

    for (const group of matchedGroups) {
      const blockProof = mmrBatch.proofs.get(group.leafIndex)!;
      const blockEntries = yield* WithdrawalsDB.retrieveByProjectedHeaderHash(
        group.headerHashBuf,
      );
      const keyValues = yield* Effect.forEach(
        blockEntries,
        WithdrawalsDB.toRootKeyValue,
      );
      const kvByHex = new Map<string, { key: Buffer; value: Buffer }>(
        keyValues.map((kv) => [kv.key.toString("hex"), kv]),
      );
      const targetItems = group.items.filter((entry) =>
        kvByHex.has(entry[WithdrawalsDB.Columns.ID].toString("hex")),
      );
      if (targetItems.length === 0) continue;

      const { phasRoot, count, proofsByKeyHex } =
        yield* keyValuePhasRootAndProofs(
          keyValues.map((kv) => kv.key),
          keyValues.map((kv) => kv.value),
          targetItems.map((entry) => entry[WithdrawalsDB.Columns.ID]),
        );
      const root = yield* SDK.commitCountedRootProgram({
        domain: SDK.ROOT_DOMAINS.withdrawals,
        phasRoot,
        count,
      }).pipe(
        Effect.mapError((cause) =>
          MpfError.phasRoot(
            new Error("Failed to commit authenticated root count", { cause }),
          ),
        ),
      );
      if (root !== blockProof.withdrawalsRoot) continue;

      for (const entry of targetItems) {
        const eventIdHex = entry[WithdrawalsDB.Columns.ID].toString("hex");
        const kv = kvByHex.get(eventIdHex)!;
        const proof: SDK.RawRootMembershipProof = {
          domain: SDK.ROOT_DOMAINS.withdrawals,
          root,
          phas_root: phasRoot,
          count,
          key: kv.key.toString("hex"),
          value: kv.value.toString("hex"),
          proof: proofsByKeyHex.get(eventIdHex)!,
        };
        results.set(eventIdHex, {
          kind: "withdrawal",
          eventId: eventIdHex,
          headerHash: group.headerHex,
          confirmedStateRefInput: confirmed.utxo,
          blockProof,
          root,
          proof,
          proofCbor: LucidData.to(proof, SDK.RawRootMembershipProof),
          status: entry[WithdrawalsDB.Columns.STATUS],
          validity: entry[WithdrawalsDB.Columns.VALIDITY],
          entry,
        });
      }
    }
    return results;
  });
