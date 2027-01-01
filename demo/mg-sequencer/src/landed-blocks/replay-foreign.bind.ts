/** Refill missing or corrupt local bytes of processed queue nodes,
 * including own blocks lost across restart. Every replacement must
 * match the on-chain commitment before it can be served. */
import type { OutRef } from "@al-ft/midgard-l1-follower";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Option } from "effect";

import {
  type ForeignDaBinding,
  type ForeignDaCommitmentAuthority,
  verifyForeignDaCommitmentBinding,
} from "../da/foreign-retained-da.js";
import {
  fetchedBlock,
  readManifestBytes,
  storeFetchedBlock,
} from "../da/retained-block.js";
import { BlockManifestsDB, BlockRetentionDB } from "../database/index.js";
import type {
  LandedStateQueue,
  LandedStateQueueOutline,
} from "../l1-state-queue/index.js";
import { withFollowerWrite } from "../services/follower-write-gate.js";
import type { FetchDa } from "./replay-foreign.payload.js";
import { processedHeaderHashes } from "./store.js";

export type ReadNodeDatum = (
  outRef: OutRef,
) => Effect.Effect<SDK.StateQueueNode | null, unknown>;

/**
 * The pass over the landed queue's nodes. Each node is checked once
 * per availability status per process; a pass that cannot finish a node
 * (no bound body is served yet) logs and leaves it for the next one. It
 * never fails.
 */
export const bindRetainedForeignPayloads = (deps: {
  readonly fetchDa: FetchDa;
  readonly authority: ForeignDaBinding["authority"];
  readonly readNodeDatum?: ReadNodeDatum;
}) => {
  let checked = new Map<string, string | null>();
  const bindOne = (
    headerHash: string,
    node: SDK.StateQueueNode,
    authority: ForeignDaCommitmentAuthority,
  ) =>
    Effect.gen(function* () {
      const daCommitment = node.da_commitment;
      const availabilityChallenge = node.availability_challenge;
      const binds = (payload: Uint8Array) =>
        verifyForeignDaCommitmentBinding({
          daCommitment,
          availabilityChallenge,
          authority,
          headerHash,
          payload,
        });
      const key = Buffer.from(headerHash, "hex");
      const manifest = yield* BlockManifestsDB.get(key);
      if (manifest !== undefined) {
        const stored = yield* readManifestBytes(manifest);
        if (Option.isSome(stored) && binds(stored.value)) return true;
        yield* Effect.logWarning(
          `dropping corrupt DA bytes of ${headerHash} before refetch`,
        );
        yield* withFollowerWrite(BlockRetentionDB.removeByHeaderHash(key));
      }
      const fetched = yield* Effect.either(
        deps.fetchDa(headerHash, node.header, {
          daCommitment,
          availabilityChallenge,
          authority: () => authority,
        }),
      );
      if (fetched._tag === "Left") {
        yield* Effect.logInfo(
          `no bound DA payload of ${headerHash} yet: ${fetched.left.detail}`,
        );
        return false;
      }
      yield* withFollowerWrite(
        storeFetchedBlock(
          fetchedBlock(
            headerHash,
            node.header,
            node.block_time,
            fetched.right.payloadBytes,
          ),
        ),
      );
      return true;
    });
  return (queue: LandedStateQueue | LandedStateQueueOutline) =>
    Effect.gen(function* () {
      const retained = new Map<string, string | null>();
      const pending = [];
      for (const entry of queue.nodes) {
        if (checked.get(entry.headerHash) === entry.daStatus)
          retained.set(entry.headerHash, entry.daStatus);
        else pending.push(entry);
      }
      checked = retained;
      if (pending.length === 0) return;
      const processed = yield* processedHeaderHashes(
        pending.map((entry) => entry.headerHash),
      );
      for (const entry of pending) {
        const { headerHash, daStatus } = entry;
        if (!processed.has(headerHash)) continue;
        const node =
          "element" in entry
            ? yield* Effect.either(
                SDK.getStateQueueNodeFromStateQueueDatum(entry.element.datum),
              )
            : deps.readNodeDatum === undefined
              ? undefined
              : yield* Effect.either(
                  deps.readNodeDatum({
                    txHash: entry.txHash,
                    index: entry.outputIndex,
                  }),
                );
        if (
          node === undefined ||
          node._tag === "Left" ||
          node.right === null ||
          node.right.da_commitment.length === 0
        )
          continue;
        const done = yield* bindOne(
          headerHash,
          node.right,
          deps.authority(),
        ).pipe(
          Effect.catchAllCause((cause) =>
            Effect.as(
              Effect.logWarning(
                `binding the retained DA payload of ${headerHash} failed`,
                cause,
              ),
              false,
            ),
          ),
        );
        if (done) checked.set(headerHash, daStatus);
      }
    }).pipe(
      Effect.catchAllCause((cause) =>
        Effect.logWarning("the retained DA binding pass failed", cause),
      ),
    );
};
